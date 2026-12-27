"""Correct the swapped scores in the released NCAA basketball play-by-play, schedule and possessions files.

stats.ncaa.org writes the Score cell home first on some pages, nearly all of them neutral-site games, so the
published `home_score` and `away_score` of 1,196 games are the wrong way round. sportsdataverse-py reads such a page
correctly since #2089; this script applies the same function to the files that were published before it.

One season at a time, `--build` downloads the nine files, corrects them and checks the result against `manifest.json`
(the sha256 of every file before and after, from a build that was compared cell by cell with the released data).
`--publish` uploads them. A file whose bytes are not the manifest's is never uploaded.

    python fix_scores.py mbb 2015 --build corrected      # uploads nothing
    python fix_scores.py mbb 2015 --publish corrected
    python fix_scores.py mbb --stamp                     # after the last season: refresh the releases' timestamps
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
from collections.abc import Callable
from pathlib import Path

import numpy as np
import polars as pl
from sportsdataverse.mbb.mbb_ncaa_game_pbp import _SHOT_VALUES
from sportsdataverse.mbb.mbb_ncaa_pbp_order import _orient_scores, _posted_score

REPO = "sportsdataverse/sportsdataverse-data"
MANIFEST = Path(__file__).with_name("manifest.json")
#: parquet last: the nightly build compares its own parquet with the released one to decide whether to upload.
EXTENSIONS = ("csv.gz", "rds", "parquet")
#: play-by-play last, because the other two are rebuilt from it
KINDS = ("schedule", "possessions", "pbp")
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
            "shot_value", "score_source", "home_score_rebuilt", "away_score_rebuilt", *CHANGED]  # fmt: skip
    new: dict[str, dict[int, object]] = {c: {} for c in CHANGED}
    sub = pbp.select(need).with_row_index("i").filter(pl.col("contest_id").is_in(games))
    for game in sub.partition_by("contest_id", maintain_order=True):
        rows = game.to_dicts()
        before = [dict(r) for r in rows]
        home, away = rows[0]["home"], rows[0]["away"]
        _orient_scores(rows, home, away, _SHOT_VALUES)
        posted = _posted_score(rows, home, away)
        # the released columns, not today's `_rebuilt_score`: that counts own goals, which two of these games had without
        rebuilt = [(r["home_score_rebuilt"], r["away_score_rebuilt"]) for r in rows]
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
        .rechunk()
    )


def corrected_possessions(possessions: pl.DataFrame, pbp: pl.DataFrame) -> pl.DataFrame:
    """A possession's score is the one on its first play-by-play row, in every game."""
    keys = ["contest_id", "poss_num"]
    first = (
        pbp.filter(pl.col("poss_num").is_not_null())
        .group_by(keys)
        .agg(found=pl.lit(True), h=pl.col("home_score").first(), a=pl.col("away_score").first())
        .with_columns(pl.col("poss_num").cast(possessions.schema["poss_num"]))
    )
    joined = possessions.join(first, on=keys, how="left", maintain_order="left")
    assert joined["found"].null_count() == 0, "a possession has no play-by-play row"
    # one chunk: a join leaves as many as the machine has threads for, and the parquet bytes follow the chunks
    return joined.with_columns(home_score="h", away_score="a").drop("found", "h", "a").rechunk()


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


def write_files(
    out: Path, todo: set[str], name: str, old: pl.DataFrame, new: pl.DataFrame, source: Path, changed: tuple = CHANGED
) -> None:
    if f"{name}.parquet" in todo:
        new.write_parquet(out / f"{name}.parquet")
    if f"{name}.csv.gz" in todo:
        raw = out / f"{name}.csv"
        new.write_csv(raw)
        gzip_file(raw, out / f"{name}.csv.gz")
        raw.unlink()
    if f"{name}.rds" in todo:
        columns = [c for c in changed if c in old.columns and not old[c].equals(new[c])]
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


def upload(path: Path, before: str, tag: str | None = None) -> None:
    """Replace a released file, only while the release holds the checked one, or none after an upload that broke off."""
    tag, want = tag or tag_of(path.name), sha256(path)
    for attempt in range(5):
        wait_for_requests()
        released = released_digests(tag).get(path.name)
        if released == want:
            return print(f"published {path.name}", flush=True)
        if released not in (before, None):
            sys.exit(f"published since the check, so not touched: {path.name}")
        time.sleep(10 * attempt)
        subprocess.run(["gh", "release", "upload", tag, str(path), "-R", REPO, "--clobber"], check=False)
    if released_digests(tag).get(path.name) != want:
        sys.exit(f"{path.name} did not arrive: run this job again")
    print(f"published {path.name}", flush=True)


def expected_files(league: str, season: int, kinds: tuple[str, ...] = KINDS) -> dict[str, dict[str, str]]:
    manifest = json.loads(MANIFEST.read_text())
    names = [f"ncaa_{league}_{k}_{season}.{e}" for e in EXTENSIONS for k in kinds]
    missing = [n for n in names if n not in manifest]
    if missing:
        sys.exit(f"not listed in the manifest: {missing}")
    return {n: manifest[n] for n in names}


def build(league: str, season: int, out: Path) -> None:
    """Leave the corrected files in ``out``, each with the sha256 the manifest gives. Files already corrected are left out."""
    expected = expected_files(league, season)
    out.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory() as tmp:
        src = Path(tmp)
        for n in expected:
            download(tag_of(n), n, src)
        have = {n: sha256(src / n) for n in expected}
        unknown = [n for n, v in expected.items() if have[n] not in (v["before"], v["after"])]
        if unknown:
            sys.exit(f"published since the check, so not touched: {unknown}")
        todo = {n for n, v in expected.items() if have[n] != v["after"]}
        if not todo:
            return print("every file is already corrected")
        old = {k: pl.read_parquet(src / f"ncaa_{league}_{k}_{season}.parquet") for k in KINDS}
        games = swapped_games(old["pbp"])["contest_id"].to_list()
        plays = corrected_pbp(old["pbp"], games)
        new = {
            "schedule": corrected_schedule(old["schedule"], plays, games),
            "possessions": corrected_possessions(old["possessions"], plays),
            "pbp": plays,
        }
        if not games:  # the play-by-play was corrected earlier: the possessions that still differ from it are left
            stale = pl.any_horizontal(old["possessions"][c].ne_missing(new["possessions"][c]).alias(c) for c in SCORES)
            games = old["possessions"].filter(stale)["contest_id"].unique().to_list()
        changed = {k: check_only_scores_changed(old[k], new[k], games) for k in KINDS}
        print(f"{league} {season}: {len(games)} games, {changed}", flush=True)
        for k in KINDS:
            write_files(out, todo, f"ncaa_{league}_{k}_{season}", old[k], new[k], src)
        wrong = sorted(n for n in todo if sha256(out / n) != expected[n]["after"])
        if wrong:
            sys.exit(f"not the checked bytes: {wrong}")
        print(f"{len(todo)} files are the checked bytes", flush=True)


def publish(league: str, season: int, folder: Path, kinds: tuple[str, ...]) -> None:
    expected = expected_files(league, season, kinds)
    files = [folder / n for n in expected if (folder / n).exists()]
    wrong = [f.name for f in files if sha256(f) != expected[f.name]["after"]]
    if wrong:
        sys.exit(f"not the checked bytes: {wrong}")
    for f in files:
        upload(f, expected[f.name]["before"])
    print(f"{len(files)} files published", flush=True)


def stamp(league: str, kinds: tuple[str, ...]) -> None:
    from sportsdataverse.release import upload_release_sidecars

    for kind in kinds:
        loader = f"load_ncaa_{league}_{kind}()"
        upload_release_sidecars(
            f"ncaa_{league}_{kind}",
            runner=lambda args: subprocess.run(["gh", *args], check=True),
            pkg_function=f"sportsdataverse.{league}.{loader}",
            repo=REPO,
        )


def main(doc: str, kinds: tuple[str, ...], build: Callable[[str, int, Path], None]) -> None:
    """The command line of this script and of `fix_stints.py`."""
    parser = argparse.ArgumentParser(description=doc, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("league", choices=("mbb", "wbb"))
    parser.add_argument("season", type=int, nargs="?")
    parser.add_argument("--build", type=Path, metavar="FOLDER", help="correct a season's files into FOLDER")
    parser.add_argument("--publish", type=Path, metavar="FOLDER", help="upload the season's files from FOLDER")
    parser.add_argument("--stamp", action="store_true", help="refresh the releases' timestamps")
    args = parser.parse_args()
    if args.stamp:
        stamp(args.league, kinds)
    elif args.season and args.build:
        build(args.league, args.season, args.build)
    elif args.season and args.publish:
        publish(args.league, args.season, args.publish, kinds)
    else:
        parser.error("give a season with --build or --publish, or --stamp")


if __name__ == "__main__":
    main(__doc__, KINDS, build)
