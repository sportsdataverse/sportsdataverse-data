"""Correct the swapped scores in the released NCAA basketball play-by-play and schedule files.

stats.ncaa.org writes the Score cell home first on some pages, nearly all of them neutral-site games, so the
published `home_score` and `away_score` of 1,196 games are the wrong way round. sportsdataverse-py reads such a page
correctly since #2089; this script applies the same function to the files that were published before it.

One season at a time it downloads the six files, corrects them, checks the result against `manifest.json` (the
sha256 of every file before and after, from a build that was compared cell by cell with the released data) and, with
`--publish`, uploads them. A file whose bytes are not the manifest's is never uploaded.

    python fix_scores.py mbb 2015             # build and check, upload nothing
    python fix_scores.py mbb 2015 --publish
    python fix_scores.py mbb --stamp          # after every season: refresh the two releases' timestamps
"""

import argparse
import gzip
import hashlib
import json
import mmap
import shutil
import subprocess
import sys
import tempfile
import time
import urllib.request
from pathlib import Path

import numpy as np
import polars as pl
from sportsdataverse.mbb.mbb_ncaa_game_pbp import _SHOT_VALUES
from sportsdataverse.mbb.mbb_ncaa_pbp_order import _orient_scores, _posted_score, _rebuilt_score

REPO = "sportsdataverse/sportsdataverse-data"
MANIFEST = Path(__file__).with_name("manifest.json")
#: parquet last: the nightly build compares its own parquet with the released one to decide whether to upload.
EXTENSIONS = ("csv.gz", "rds", "parquet")
SCORES = ("home_score", "away_score")
CHANGED = (*SCORES, "home_running_score", "away_running_score", "score_rebuilt_flag")


def sha256(path: Path) -> str:
    with path.open("rb") as fh:
        return hashlib.file_digest(fh, "sha256").hexdigest()


def gzip_file(raw: Path, target: Path) -> None:
    """The bytes `gzip -6 -n` writes, so the checksum does not depend on the time of the run."""
    with target.open("wb") as fh:
        subprocess.run(["gzip", "-6", "-n", "-c", str(raw)], stdout=fh, check=True)


def swapped_games(pbp: pl.DataFrame) -> pl.DataFrame:
    """The games whose posted score fits the plays only with the two sides exchanged.

    Made shots and the other rows are judged apart, as in `_orient_scores`, which is then run on each of these games.
    A made shot is compared only when no other one shares its second, because the page orders those freely.
    """
    made = pl.col("made")
    h, a = pl.col("home_score"), pl.col("away_score")
    hr, ar = pl.col("home_score_rebuilt"), pl.col("away_score_rebuilt")
    keep = pl.col("made_here") == made.cast(pl.UInt32)
    as_posted, exchanged = (h - hr).abs() + (a - ar).abs(), (a - hr).abs() + (h - ar).abs()

    def fits_exchanged(rows: pl.Expr) -> pl.Expr:
        return exchanged.filter(rows & keep).sum() < as_posted.filter(rows & keep).sum()

    return (
        pbp.select(
            "contest_id",
            "period",
            "game_seconds",
            *SCORES,
            "home_score_rebuilt",
            "away_score_rebuilt",
            made=(pl.col("event_result") == "made").fill_null(False),
        )
        .with_columns(made_here=made.sum().over("contest_id", "period", "game_seconds"))
        .filter(h.is_not_null() & a.is_not_null())
        .group_by("contest_id")
        .agg(shots=fits_exchanged(made), others=fits_exchanged(~made))
        .filter(pl.col("shots") | pl.col("others"))
    )


def corrected_pbp(pbp: pl.DataFrame, games: list) -> pl.DataFrame:
    """The play-by-play with the scores of `games` corrected, and the columns that are read off them."""
    need = ["contest_id", "home", "away", "period", "game_seconds", "event_type", "event_result", "event_team",
            "shot_value", "score_source", *CHANGED]  # fmt: skip
    new: dict[str, dict[int, object]] = {c: {} for c in CHANGED}
    sub = pbp.select(need).with_row_index("i").filter(pl.col("contest_id").is_in(games))
    for game in sub.partition_by("contest_id", maintain_order=True):
        rows = game.to_dicts()
        before = [dict(r) for r in rows]
        home, away = rows[0]["home"], rows[0]["away"]
        _orient_scores(rows, home, away, _SHOT_VALUES)
        posted, rebuilt = _posted_score(rows, home, away), _rebuilt_score(rows, home, away)
        running = rebuilt if rows[0]["score_source"] == "rebuilt" else posted
        shots = any(r["shot_value"] is not None for r in rows)
        for row, old, run, x, y in zip(rows, before, running, rebuilt, posted, strict=True):
            row["home_running_score"], row["away_running_score"] = run
            row["score_rebuilt_flag"] = x != y if shots else None
            for c in CHANGED:
                if row[c] != old[c]:
                    new[c][row["i"]] = row[c]
    return pbp.with_columns(
        pl.Series(c, pbp[c]).scatter(list(v), pl.Series(list(v.values()), dtype=pbp[c].dtype))
        for c, v in new.items()
        if v
    )


def corrected_schedule(schedule: pl.DataFrame, pbp: pl.DataFrame, games: list) -> pl.DataFrame:
    """The schedule's final score is each side's highest posted score."""
    top = pbp.filter(pl.col("contest_id").is_in(games)).group_by("contest_id").agg(
        h=pl.col("home_score").max().fill_null(0), a=pl.col("away_score").max().fill_null(0)
    )  # fmt: skip
    return (
        schedule.join(top, on="contest_id", how="left", maintain_order="left")
        .with_columns(home_score=pl.coalesce("h", "home_score"), away_score=pl.coalesce("a", "away_score"))
        .drop("h", "a")
    )


def check_only_scores_changed(old: pl.DataFrame, new: pl.DataFrame, games: list) -> dict[str, int]:
    """How many cells differ in each column. Raises when another column, or another game, differs."""
    assert old.schema == new.schema and old.height == new.height
    counts = {}
    for c in old.columns:
        differs = old[c].ne_missing(new[c])
        if differs.any():
            assert c in CHANGED, f"{c} changed"
            assert set(old["contest_id"].filter(differs)) <= set(games), f"{c} changed in another game"
            counts[c] = int(differs.sum())
    return counts


def write_rds(source: Path, target: Path, old: pl.DataFrame, new: pl.DataFrame, columns: list[str]) -> None:
    """Replace whole columns inside the released .rds; every other byte of it stays as it is."""

    def r_integers(s: pl.Series) -> bytes:
        values = s.cast(pl.Int64).fill_null(-(2**31)).to_numpy()
        return values.astype(np.dtype(">i4")).tobytes()

    raw = target.with_suffix(".raw")
    with gzip.open(source) as src, raw.open("wb") as dst:
        while block := src.read(1 << 24):
            dst.write(block)
    with raw.open("r+b") as fh, mmap.mmap(fh.fileno(), 0) as data:
        for c in columns:
            a, b = r_integers(old[c]), r_integers(new[c])
            at = data.find(a)
            assert at > 0 and data.find(a, at + 1) < 0, f"{c} was not found exactly once in {source.name}"
            data[at : at + len(a)] = b
    gzip_file(raw, target)
    raw.unlink()


def write_files(out: Path, todo: set[str], name: str, old: pl.DataFrame, new: pl.DataFrame, source: Path) -> None:
    if f"{name}.parquet" in todo:
        new.write_parquet(out / f"{name}.parquet")
    if f"{name}.csv.gz" in todo:
        raw = out / f"{name}.csv"
        new.write_csv(raw)
        gzip_file(raw, out / f"{name}.csv.gz")
        raw.unlink()
    if f"{name}.rds" in todo:
        columns = [c for c in CHANGED if c in old.columns and not old[c].equals(new[c])]
        write_rds(source / f"{name}.rds", out / f"{name}.rds", old, new, columns)


def gh(*args: str) -> str:
    return subprocess.run(["gh", *args], check=True, capture_output=True, text=True).stdout


def download(tag: str, name: str, folder: Path) -> None:
    """From the public address, which spends none of the job token's 1,000 API requests an hour."""
    url = f"https://github.com/{REPO}/releases/download/{tag}/{name}"
    for attempt in range(5):
        try:
            with urllib.request.urlopen(url, timeout=120) as src, (folder / name).open("wb") as dst:
                shutil.copyfileobj(src, dst, 1 << 20)
            return
        except OSError as error:
            print(f"{name}: {error}", flush=True)
            time.sleep(10 * (attempt + 1))
    sys.exit(f"could not download {name}")


def tag_of(name: str) -> str:
    return name.split(".")[0].rsplit("_", 1)[0]


def released_digests(tag: str) -> dict[str, str]:
    """GitHub's own sha256 of every file on the release, in one request."""
    release = json.loads(gh("api", f"repos/{REPO}/releases/tags/{tag}"))
    return {a["name"]: (a["digest"] or "").removeprefix("sha256:") for a in release["assets"]}


def wait_for_requests(needed: int = 60) -> None:
    """Replacing a file deletes it first, so never start with too few API requests left to finish."""
    while int(gh("api", "rate_limit", "--jq", ".resources.core.remaining")) < needed:
        print("waiting for GitHub's hourly limit", flush=True)
        time.sleep(120)


def upload(tag: str, path: Path) -> None:
    want = sha256(path)
    for attempt in range(5):
        wait_for_requests()
        subprocess.run(["gh", "release", "upload", tag, str(path), "-R", REPO, "--clobber"], check=False)
        if released_digests(tag).get(path.name) == want:
            print(f"published {path.name}", flush=True)
            return
        time.sleep(10 * (attempt + 1))
    sys.exit(f"{path.name} did not arrive: upload it again")


def run(league: str, season: int, publish: bool) -> None:
    manifest = json.loads(MANIFEST.read_text())
    tags = {kind: f"ncaa_{league}_{kind}" for kind in ("schedule", "pbp")}
    # the parquet files go last, so a run that stopped half way can be started again from them
    names = [f"{tags[k]}_{season}.{e}" for e in EXTENSIONS for k in tags]
    expected = {n: manifest[n] for n in names if n in manifest}
    if not expected:
        sys.exit(f"nothing is listed in the manifest for {league} {season}")
    with tempfile.TemporaryDirectory() as tmp:
        src, out = Path(tmp, "released"), Path(tmp, "corrected")
        src.mkdir()
        out.mkdir()
        for n in names:
            download(tag_of(n), n, src)
        have = {n: sha256(src / n) for n in expected}
        unknown = [n for n, v in expected.items() if have[n] not in (v["before"], v["after"])]
        if unknown:
            sys.exit(f"published since the check, so not touched: {unknown}")
        todo = {n for n, v in expected.items() if have[n] != v["after"]}
        if not todo:
            print("every file is already corrected")
            return
        pbp_name, schedule_name = (f"{tags[k]}_{season}" for k in ("pbp", "schedule"))
        pbp, schedule = (pl.read_parquet(src / f"{n}.parquet") for n in (pbp_name, schedule_name))
        games = swapped_games(pbp)["contest_id"].to_list()
        new = corrected_pbp(pbp, games)
        new_schedule = corrected_schedule(schedule, new, games)
        changed = check_only_scores_changed(pbp, new, games)
        finals = check_only_scores_changed(schedule, new_schedule, games)
        print(f"{league} {season}: {len(games)} games, play-by-play {changed}, schedule {finals}", flush=True)
        write_files(out, todo, pbp_name, pbp, new, src)
        write_files(out, todo, schedule_name, schedule, new_schedule, src)
        wrong = sorted(n for n in todo if sha256(out / n) != expected[n]["after"])
        if wrong:
            sys.exit(f"not the checked bytes: {wrong}")
        print(f"{len(todo)} files are the checked bytes", flush=True)
        if publish:
            wait_for_requests()
            now = {n: d for tag in tags.values() for n, d in released_digests(tag).items()}
            moved = [n for n in todo if now.get(n) != expected[n]["before"]]
            if moved:
                sys.exit(f"published while this ran, so not touched: {moved}")
            for n in names:
                if n in todo:
                    upload(tag_of(n), out / n)


def stamp(league: str) -> None:
    from sportsdataverse.release import upload_release_sidecars

    for kind in ("schedule", "pbp"):
        loader = f"load_ncaa_{league}_{kind}()"
        upload_release_sidecars(
            f"ncaa_{league}_{kind}",
            runner=lambda args: subprocess.run(["gh", *args], check=True),
            pkg_function=f"sportsdataverse.{league}.{loader}",
            repo=REPO,
        )


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("league", choices=("mbb", "wbb"))
    parser.add_argument("season", type=int, nargs="?")
    parser.add_argument("--publish", action="store_true")
    parser.add_argument("--stamp", action="store_true")
    args = parser.parse_args()
    if args.stamp:
        stamp(args.league)
    elif args.season:
        run(args.league, args.season, args.publish)
    else:
        parser.error("give a season, or --stamp")
