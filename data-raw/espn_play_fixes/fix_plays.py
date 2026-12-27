"""Correct 27 games in the released ESPN basketball plays, shots, team boxes and player boxes.

sportsdataverse-py reads these games correctly since #2081. `cells.parquet` lists every value that changes: where it is,
what the release holds and what that code gives. This script writes those values into the released files and changes
nothing else. It stops when a file holds neither the old values nor the new ones.

One season at a time, all its tables. `--build` downloads the files, corrects them and checks them. `--publish` uploads
them, each only while the release still holds the file it was built from.

    python fix_plays.py mbb 2013 --build corrected      # uploads nothing
    python fix_plays.py mbb 2013 --publish corrected
    python fix_plays.py mbb --stamp                     # after the last season: refresh the releases' timestamps
"""

import argparse
import gzip
import json
import math
import subprocess
import sys
import tempfile
from pathlib import Path

import polars as pl
from sportsdataverse._rds import _column_writer, _RdsWriter

sys.path[:0] = [str(Path(__file__).parents[1] / d) for d in ("espn_spread_sign", "ncaa_swapped_scores")]
from fix_scores import REPO, download, released_digests, sha256, upload
from fix_sign import write_csv
from games import GAMES, LEAGUES, TABLES, loader_of, tag_of

CELLS = Path(__file__).with_name("cells.parquet")
#: parquet last: the daily build compares its own parquet with the released one to decide whether to upload.
EXTENSIONS = ("csv", "csv.gz", "rds", "parquet")
#: what each file was built from, kept beside the corrected files
SOURCES = "sources.json"


def same(a: object, b: object) -> bool:
    """Equal, or for a number with decimals the same to six places: win probability differs by less between machines."""
    if isinstance(a, float) and isinstance(b, float):
        return math.isclose(a, b, rel_tol=0, abs_tol=1e-6)
    return a == b


def corrected(released: pl.DataFrame, cells: pl.DataFrame, name: str) -> pl.DataFrame:
    """The table with the new values. It must hold the old value in every listed cell, or the new one in every cell."""
    places = released.select("game_id", row=pl.int_range(pl.len(), dtype=pl.Int64).over("game_id")).with_row_index("at")
    cells = cells.join(places, on=["game_id", "row"], how="left", maintain_order="left")
    if cells["at"].null_count():
        sys.exit(f"{name}: a game is missing or has fewer rows")
    new, is_old, is_new = released, True, True
    for (column,), part in cells.group_by("column", maintain_order=True):
        now = released[column].gather(part["at"]).to_list()
        before, after = ([json.loads(v) for v in part[side]] for side in ("before", "after"))
        is_old &= all(map(same, now, before))
        is_new &= all(map(same, now, after))
        # a cell listed with the same value twice only says which row this is
        moved = [i for i, (x, y) in enumerate(zip(before, after, strict=True)) if x != y]
        values = pl.Series([after[i] for i in moved], dtype=released.schema[column])
        new = new.with_columns(released[column].scatter(part["at"].gather(moved), values))
    if is_new:
        return released
    if not is_old:
        sys.exit(f"{name} holds other values than the ones checked: look at it by hand")
    return new


def check(old: pl.DataFrame, new: pl.DataFrame, cells: pl.DataFrame, name: str) -> None:
    """Raise unless exactly the listed cells differ."""
    assert old.schema == new.schema and old.height == new.height, f"{name}: another shape"
    listed = dict(cells.filter(pl.col("before") != pl.col("after")).group_by("column").len().iter_rows())
    games = set(cells["game_id"])
    for c in old.columns:
        differs = old[c].ne_missing(new[c])
        assert int(differs.sum()) == listed.get(c, 0), f"{name}: {c} changed in {differs.sum()} rows"
        assert set(old["game_id"].filter(differs)) <= games, f"{name}: {c} changed in another game"


def write_rds(source: Path, target: Path, old: pl.DataFrame, new: pl.DataFrame) -> None:
    """Replace the changed columns inside the released .rds, once each released column is what the parquet gives."""
    writer = _RdsWriter()

    def serialized(s: pl.Series) -> bytes:
        writer._chunks.clear()
        _column_writer(writer, s)()
        return writer.payload()

    # the bytes `gzip -6 -n` writes don't depend on the time of the run
    with gzip.open(source) as src, target.open("wb") as fh:
        gz = subprocess.Popen(["gzip", "-6", "-n"], stdin=subprocess.PIPE, stdout=fh)
        head = src.read(22)
        # format 2, then a list with attributes that has the table's columns
        assert head[:6] == b"X\n\x00\x00\x00\x02" and head[17] == 19, f"{source.name} is not the kind of file expected"
        assert int.from_bytes(head[18:], "big") == old.width, f"{source.name} has another number of columns"
        gz.stdin.write(head)
        for c in old.columns:
            seen = dict(writer._sym_refs)
            data = serialized(old[c])
            assert src.read(len(data)) == data, f"{source.name}: {c} does not hold the same values as the parquet"
            if not old[c].equals(new[c]):
                writer._sym_refs = seen
                data = serialized(new[c])
            gz.stdin.write(data)
        while rest := src.read(1 << 20):
            gz.stdin.write(rest)
        gz.stdin.close()
        assert gz.wait() == 0, "gzip failed"


def build_table(league: str, season: int, table: str, cells: pl.DataFrame, out: Path) -> dict[str, dict[str, str]]:
    """Correct one table's files into ``out`` and name them, or no file when the release is corrected already."""
    tag, stem = tag_of(league, table), f"{TABLES[table][1]}_{season}"
    digests = {n: d for n, d in released_digests(tag).items() if n.split(".")[0] == stem}
    names = [f"{stem}.{e}" for e in EXTENSIONS if f"{stem}.{e}" in digests]
    if set(names) != set(digests) or {f"{stem}.rds", f"{stem}.parquet"} - set(names):
        sys.exit(f"not the files expected: {sorted(digests)}")
    # everything the release holds today is in its parquet, so that one is kept
    kept = out / "released"
    kept.mkdir(parents=True, exist_ok=True)

    def fetch(name: str, folder: Path) -> Path:
        download(tag, name, folder)
        if sha256(folder / name) != digests[name]:
            sys.exit(f"{name} was replaced while this ran: try again")
        return folder / name

    parquet = fetch(names[-1], kept)
    old = pl.read_parquet(parquet)
    new = corrected(old, cells, f"{league} {stem}")
    if new is old:
        parquet.unlink()
        return {}
    check(old, new, cells, stem)
    new.write_parquet(out / parquet.name)
    assert pl.read_parquet(out / parquet.name).equals(new), f"{parquet.name}: the written file differs"
    for n in names[:-1]:
        with tempfile.TemporaryDirectory() as tmp:
            write = write_rds if n.endswith(".rds") else write_csv
            write(fetch(n, Path(tmp)), out / n, old, new)
    return {n: {"tag": tag, "before": digests[n], "after": sha256(out / n)} for n in names}


def build(league: str, season: int, out: Path) -> None:
    """Leave the season's corrected files in ``out`` with `sources.json`."""
    cells = pl.read_parquet(CELLS).filter(pl.col("league") == league, pl.col("season") == season)
    files: dict[str, dict[str, str]] = {}
    for table in TABLES:
        part = cells.filter(pl.col("table") == table)
        if part.height:
            done = build_table(league, season, table, part, out)
            print(
                f"{league} {season} {table}: {len(done)} files" if done else f"{table} is corrected already", flush=True
            )
            files |= done
    (out / SOURCES).write_text(json.dumps({"league": league, "season": season, "files": files}))


def publish(league: str, season: int, folder: Path) -> None:
    if not (folder / SOURCES).exists():
        sys.exit(f"no {SOURCES} in {folder}: build the season again")
    built = json.loads((folder / SOURCES).read_text())
    if (built["league"], built["season"]) != (league, season):
        sys.exit(f"these files are {built['league']} {built['season']}")
    files = built["files"]
    wrong = [n for n, v in files.items() if sha256(folder / n) != v["after"]]
    if wrong:
        sys.exit(f"not the checked bytes: {wrong}")
    # all of the season or none of it: the boxes and the shots are made from the plays
    released = {tag: released_digests(tag) for tag in {v["tag"] for v in files.values()}}
    moved = [n for n, v in files.items() if released[v["tag"]].get(n) not in (v["before"], v["after"], None)]
    if moved:
        sys.exit(f"published since the build, so not touched: {moved}")
    for n, v in files.items():
        upload(folder / n, v["before"], v["tag"])
    print(f"{league} {season}: {len(files)} files published")


def stamp(league: str) -> None:
    from sportsdataverse.release import upload_release_sidecars

    changed = pl.read_parquet(CELLS).filter(pl.col("league") == league)["table"].unique().to_list()
    for table in changed:
        upload_release_sidecars(
            tag_of(league, table),
            runner=lambda args: subprocess.run(["gh", *args], check=True),
            pkg_function=loader_of(league, table),
            repo=REPO,
        )


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("league", choices=LEAGUES)
    parser.add_argument("season", type=int, nargs="?")
    parser.add_argument("--build", type=Path, metavar="FOLDER", help="correct a season's files into FOLDER")
    parser.add_argument("--publish", type=Path, metavar="FOLDER", help="upload the season's files from FOLDER")
    parser.add_argument("--stamp", action="store_true", help="refresh the releases' timestamps")
    args = parser.parse_args()
    if args.season and (args.league, args.season) not in GAMES:
        sys.exit(f"{args.league} {args.season} has no game to correct")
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
