"""Blank `season_type` in the released NBA and WNBA Stats coaches and rosters files of past seasons.

Those files hold the team's id in `season_type`. The two builders have left the column empty since
hoopR-nba-stats-data #99 and wehoop-wnba-stats-data #56; this script does the same to the seasons that were published
before that, and changes nothing else.

One release at a time, all its seasons. `--build` downloads the files, corrects them and checks that no other column
moved. `--publish` uploads them, each season only while the release still holds the files it was built from.

    python fix_season_type.py nba_stats_coaches --build corrected      # uploads nothing
    python fix_season_type.py nba_stats_coaches --publish corrected
"""

import argparse
import gzip
import json
import re
import subprocess
import sys
import tempfile
import time
from pathlib import Path

import polars as pl

sys.path.insert(0, str(Path(__file__).parents[1] / "ncaa_swapped_scores"))
from fix_scores import REPO, download, gzip_file, released_digests, sha256, wait_for_requests

COLUMN = "season_type"
#: release tag -> (first and last season to correct, the seasons it doesn't have, what its package_function file names, as published)
RELEASES = {
    "nba_stats_coaches": (1997, 2026, (), "sportsdataverse.nba.load_nba_stats_coaches()"),
    "nba_stats_rosters": (1997, 2026, (), "sportsdataverse.nba.load_nba_stats_rosters()"),
    "wnba_stats_coaches": (1997, 2026, (2019,), "wehoop::load_wnba_stats_coaches_manifest()"),
    "wnba_stats_rosters": (1997, 2026, (), "wehoop::load_wnba_stats_rosters_manifest()"),
}
EXTENSIONS = ("csv", "rds", "parquet")
#: what each file was built from, kept beside the corrected files
SOURCES = "sources.json"


def r_strings(values: list[str | None]) -> bytes:
    """A character column as R serializes it: the type, the length, then each string, or R's missing string."""
    cells = (
        b"\x00\x00\x00\x09\xff\xff\xff\xff"
        if v is None
        else b"\x00\x04\x00\x09" + len(v.encode()).to_bytes(4, "big") + v.encode()
        for v in values
    )
    return b"\x00\x00\x00\x10" + len(values).to_bytes(4, "big") + b"".join(cells)


def blanked(old: pl.DataFrame, name: str) -> pl.DataFrame:
    """The table with an empty `season_type`, once the column is shown to be the team's id and nothing else."""
    if not old[COLUMN].equals(old["team_id"].cast(pl.String)):
        sys.exit(f"{name}: {COLUMN} is not the team's id in every row: look at it by hand")
    return old.with_columns(pl.lit(None, old.schema[COLUMN]).alias(COLUMN))


def write_rds(source: Path, target: Path, old: pl.Series, new: pl.Series) -> None:
    """Replace the one column inside the released .rds; every other byte of it stays as it is."""
    data, a = gzip.decompress(source.read_bytes()), r_strings(old.to_list())
    assert data.count(a) == 1, f"{COLUMN} was not found exactly once in {source.name}"
    raw = target.with_suffix(".raw")
    raw.write_bytes(data.replace(a, r_strings(new.to_list())))
    gzip_file(raw, target)
    raw.unlink()


def correct(folder: Path, stem: str, out: Path) -> bool:
    """Write one season's three corrected files. False when the season is blank already."""
    old = pl.read_parquet(folder / f"{stem}.parquet")
    if old[COLUMN].null_count() == old.height:
        return False
    new = blanked(old, stem)
    # the writer must first give the released bytes back, so that the new file differs in this column alone
    released = (folder / f"{stem}.csv").read_text(encoding="utf-8", newline="")
    assert old.write_csv() == released, f"{stem}.csv does not hold the same rows as the parquet"
    (out / f"{stem}.csv").write_text(new.write_csv(), encoding="utf-8", newline="")
    write_rds(folder / f"{stem}.rds", out / f"{stem}.rds", old[COLUMN], new[COLUMN])
    new.write_parquet(out / f"{stem}.parquet")
    back = pl.read_parquet(out / f"{stem}.parquet")
    assert back.schema == old.schema and back.drop(COLUMN).equals(old.drop(COLUMN)), f"{stem}: another column moved"
    assert back[COLUMN].null_count() == old.height, f"{stem}: {COLUMN} is not empty"
    return True


def build(tag: str, out: Path) -> None:
    """Leave the corrected files in ``out`` with `sources.json`, which leaves out the seasons that are blank already."""
    first, last, absent, _ = RELEASES[tag]
    kind = tag.rsplit("_", 1)[1]
    digests = released_digests(tag)
    seasons = sorted({int(m[1]) for n in digests if (m := re.fullmatch(rf"{kind}_(\d{{4}})\.parquet", n))})
    if [s for s in seasons if s <= last] != [s for s in range(first, last + 1) if s not in absent]:
        sys.exit(f"{tag} does not have the seasons expected: {seasons}")
    out.mkdir(parents=True, exist_ok=True)
    files: dict[str, dict[str, str]] = {}
    with tempfile.TemporaryDirectory() as tmp:
        src = Path(tmp)
        for season in (s for s in seasons if s <= last):
            names = [f"{kind}_{season}.{e}" for e in EXTENSIONS]
            for n in names:
                download(tag, n, src)
                if sha256(src / n) != digests[n]:
                    sys.exit(f"{n} was replaced while this ran: try again")
            if correct(src, f"{kind}_{season}", out):
                files |= {n: {"before": digests[n], "after": sha256(out / n)} for n in names}
            else:
                print(f"{tag} {season} is blank already")
    (out / SOURCES).write_text(json.dumps({"tag": tag, "files": files}))
    print(f"{tag}: {len(files) // len(EXTENSIONS)} seasons, {len(files)} files corrected")


def publish(tag: str, folder: Path) -> None:
    """Upload the release's files in one request each. The seasons somebody else replaced since the build are left."""
    built = json.loads((folder / SOURCES).read_text())
    if built["tag"] != tag:
        sys.exit(f"these files are {built['tag']}'s")
    files = built["files"]
    wrong = [n for n, v in files.items() if sha256(folder / n) != v["after"]]
    if wrong:
        sys.exit(f"not the checked bytes: {wrong}")
    released = released_digests(tag)
    # all of a season or none of it: one file replaced since the build means the others are out of date too
    moved = {n.split(".")[0] for n, v in files.items() if released.get(n) not in (v["before"], v["after"], None)}
    files = {n: v for n, v in files.items() if n.split(".")[0] not in moved}
    for attempt in range(5):
        released = released_digests(tag)
        todo = [n for n, v in files.items() if released.get(n) != v["after"]]
        if not todo:
            break
        time.sleep(10 * attempt)
        wait_for_requests(2 * len(todo) + 20)
        paths = [str(folder / n) for n in todo]
        subprocess.run(["gh", "release", "upload", tag, *paths, "-R", REPO, "--clobber"], check=False)
    else:
        released = released_digests(tag)
        todo = [n for n, v in files.items() if released.get(n) != v["after"]]
        if todo:
            sys.exit(f"did not arrive, run this job again: {todo}")
    if files:
        stamp(tag)
    print(f"{tag}: {len(files)} files published")
    if moved:
        sys.exit(f"published since the build, so not touched: {sorted(moved)}")


def stamp(tag: str) -> None:
    from sportsdataverse.release import upload_release_sidecars

    upload_release_sidecars(
        tag,
        runner=lambda args: subprocess.run(["gh", *args], check=True),
        pkg_function=RELEASES[tag][3],
        repo=REPO,
    )


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("tag", choices=RELEASES)
    action = parser.add_mutually_exclusive_group(required=True)
    action.add_argument("--build", type=Path, metavar="FOLDER", help="correct the release's files into FOLDER")
    action.add_argument("--publish", type=Path, metavar="FOLDER", help="upload the files from FOLDER")
    args = parser.parse_args()
    if args.build:
        build(args.tag, args.build)
    else:
        publish(args.tag, args.publish)


if __name__ == "__main__":
    main()
