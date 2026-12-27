"""Give `game_spread` its sign in the released ESPN basketball play-by-play.

`game_spread` is the home team's line, negative when the home team is favored, and equals `-home_team_spread`. Files
built before December 15, 2026 had it without the sign, so it was positive for both teams. sportsdataverse-py writes it
signed since #1675; this script corrects the seasons that were published before it, and changes nothing else.

One season at a time. `--build` downloads the season's files, corrects them and checks that no other column moved.
`--publish` uploads them, each only while the release still holds the file it was built from.

    python fix_sign.py nba 2015 --build corrected      # uploads nothing
    python fix_sign.py nba 2015 --publish corrected
    python fix_sign.py nba --stamp                     # after the last season: refresh the release's timestamps
"""

import argparse
import gzip
import json
import mmap
import shutil
import subprocess
import sys
import tempfile
from pathlib import Path

import polars as pl

sys.path.insert(0, str(Path(__file__).parents[1] / "ncaa_swapped_scores"))
from fix_scores import REPO, download, gzip_file, released_digests, sha256, upload
from seasons import SEASONS

TAGS = {
    "nba": "espn_nba_pbp",
    "wnba": "espn_wnba_pbp",
    "mbb": "espn_mens_college_basketball_pbp",
    "wbb": "espn_womens_college_basketball_pbp",
}
#: what each release's package_function file names, as published
LOADERS = {
    "nba": "hoopR::load_nba_pbp()",
    "wnba": "wehoop::load_wnba_pbp()",
    "mbb": "hoopR::load_mbb_pbp()",
    "wbb": "wehoop::load_wbb_pbp()",
}
#: parquet last: the daily build compares its own parquet with the released one to decide whether to upload.
EXTENSIONS = ("csv", "csv.gz", "rds", "parquet")
#: what each file was built from, kept beside the corrected files
SOURCES = "sources.json"
#: R's missing double
R_NA = 0x7FF00000000007A2


def signed(pbp: pl.DataFrame) -> pl.DataFrame:
    """The plays with `game_spread` as ESPN's home line. A pick'em is 0.0, never -0.0."""
    margin = pl.col("home_team_spread")
    return pbp.with_columns(game_spread=pl.when(margin == 0).then(0.0).otherwise(-margin))


def check(old: pl.DataFrame, new: pl.DataFrame) -> int:
    """Raise unless `game_spread` is the only change, and a change of sign alone. Returns the games it touches."""
    assert old.schema == new.schema and old.height == new.height
    for c in old.columns:
        assert c == "game_spread" or old[c].equals(new[c], null_equal=True), f"{c} changed"
    a, b = old["game_spread"], new["game_spread"]
    assert a.is_null().equals(b.is_null()), "a line appeared or was lost"
    assert a.abs().equals(b.abs(), null_equal=True), "a line has another size"
    favored = old.filter(pl.col("game_spread") != 0)
    assert favored["home_favorite"].equals(favored["home_team_spread"] > 0), "home_favorite disagrees with the margin"
    return old.filter(a.ne_missing(b))["game_id"].n_unique()


def write_rds(source: Path, target: Path, old: pl.Series, new: pl.Series) -> None:
    """Replace the one column inside the released .rds; every other byte of it stays as it is."""

    def r_doubles(s: pl.Series) -> bytes:
        bits = s.fill_null(0.0).to_numpy().astype(">f8").view(">u8").copy()
        bits[s.is_null().to_numpy()] = R_NA
        return bits.tobytes()

    raw = target.with_suffix(".raw")
    with gzip.open(source) as src, raw.open("wb") as dst:
        shutil.copyfileobj(src, dst, 1 << 24)
    with raw.open("r+b") as fh, mmap.mmap(fh.fileno(), 0) as data:
        a = r_doubles(old)
        at = data.find(a)
        assert at > 0 and data.find(a, at + 1) < 0, f"game_spread was not found exactly once in {source.name}"
        data[at : at + len(a)] = r_doubles(new)
    gzip_file(raw, target)
    raw.unlink()


def write_csv(source: Path, target: Path, old: pl.DataFrame, new: pl.DataFrame) -> None:
    """Write the .csv or .csv.gz, once this writer has reproduced the released one byte for byte."""
    raw = target.with_suffix(".raw")
    old.write_csv(raw)
    released = source
    if source.suffix == ".gz":
        released = source.with_suffix(".unzipped")
        with gzip.open(source) as src, released.open("wb") as dst:
            shutil.copyfileobj(src, dst, 1 << 24)
    assert sha256(raw) == sha256(released), f"{source.name} does not hold the same plays as the parquet"
    new.write_csv(raw)
    if source.suffix == ".gz":
        gzip_file(raw, target)
        raw.unlink()
        released.unlink()
    else:
        raw.rename(target)


def build(league: str, season: int, out: Path) -> None:
    """Leave the corrected files in ``out`` with `sources.json`, which lists none for a season that has its sign."""
    tag, stem = TAGS[league], f"play_by_play_{season}"
    digests = {n: d for n, d in released_digests(tag).items() if n.split(".")[0] == stem}
    names = [f"{stem}.{e}" for e in EXTENSIONS if f"{stem}.{e}" in digests]
    if set(names) != set(digests) or {f"{stem}.rds", f"{stem}.parquet"} - set(names):
        sys.exit(f"not the files expected: {sorted(digests)}")
    out.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory() as tmp:
        src = Path(tmp)
        for n in names:
            download(tag, n, src)
            if sha256(src / n) != digests[n]:
                sys.exit(f"{n} was replaced while this ran: try again")
        old = pl.read_parquet(src / f"{stem}.parquet")
        new = signed(old)
        games = check(old, new)
        if not games:
            names = []
        elif (old["game_spread"] < 0).any():
            sys.exit(f"{league} {season} has the sign on some games only: look at it by hand")
        for n in names:
            if n.endswith(".parquet"):
                new.write_parquet(out / n)
                check(old, pl.read_parquet(out / n))
            elif n.endswith(".rds"):
                write_rds(src / n, out / n, old["game_spread"], new["game_spread"])
            else:
                write_csv(src / n, out / n, old, new)
        files = {n: {"before": digests[n], "after": sha256(out / n)} for n in names}
        (out / SOURCES).write_text(json.dumps({"league": league, "season": season, "games": games, "files": files}))
    print(
        f"{league} {season}: {games} games, {len(names)} files" if games else f"{league} {season} has its sign already"
    )


def publish(league: str, season: int, folder: Path) -> None:
    if not (folder / SOURCES).exists():
        sys.exit(f"no {SOURCES} in {folder}: build the season again")
    built = json.loads((folder / SOURCES).read_text())
    if (built["league"], built["season"]) != (league, season):
        sys.exit(f"these files are {built['league']} {built['season']}")
    wrong = [n for n, v in built["files"].items() if sha256(folder / n) != v["after"]]
    if wrong:
        sys.exit(f"not the checked bytes: {wrong}")
    # all of the season or none of it: one file replaced since the build means the others are out of date too
    released = released_digests(TAGS[league])
    moved = [n for n, v in built["files"].items() if released.get(n) not in (v["before"], v["after"], None)]
    if moved:
        sys.exit(f"published since the build, so not touched: {moved}")
    for n, v in built["files"].items():
        upload(folder / n, v["before"], TAGS[league])
    print(f"{league} {season}: {len(built['files'])} files published")


def stamp(league: str) -> None:
    from sportsdataverse.release import upload_release_sidecars

    upload_release_sidecars(
        TAGS[league],
        runner=lambda args: subprocess.run(["gh", *args], check=True),
        pkg_function=LOADERS[league],
        repo=REPO,
    )


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("league", choices=TAGS)
    parser.add_argument("season", type=int, nargs="?")
    parser.add_argument("--build", type=Path, metavar="FOLDER", help="correct a season's files into FOLDER")
    parser.add_argument("--publish", type=Path, metavar="FOLDER", help="upload the season's files from FOLDER")
    parser.add_argument("--stamp", action="store_true", help="refresh the release's timestamps")
    args = parser.parse_args()
    if args.season and args.season not in SEASONS[args.league]:
        sys.exit(f"{args.league} {args.season} is not one of the unsigned seasons")
    if args.stamp:
        stamp(args.league)
    elif args.season and args.build:
        build(args.league, args.season, args.build)
    elif args.season and args.publish:
        publish(args.league, args.season, args.publish)
    else:
        parser.error("give a season with --build or --publish, or --stamp")


if __name__ == "__main__":
    main()
