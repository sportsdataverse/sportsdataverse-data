"""Fill in the ESPN game ids that the released NCAA basketball files lack for games ESPN has.

The five tables that carry `espn_game_id` had no id for 606 games of 2010 to 2026 that are on ESPN's schedule.
sportsdataverse-py finds them since #2149. `games.csv` is what its crosswalk gives for exactly those games, and this
script writes the ids into the released files, one season at a time. No other cell changes.

`--build` downloads a season's files, fills the ids in and checks the result against `manifest.json` (the sha256 of
every file before and after). `--publish` uploads them. A file whose bytes are not the manifest's is never uploaded.

    python fix_ids.py wbb 2025 --build filled --keep released      # uploads nothing
    python fix_ids.py wbb 2025 --publish filled
    python fix_ids.py wbb --stamp                  # after the last season: refresh the releases' timestamps
    python fix_ids.py wbb 2025 --measure filled    # build without a manifest, and write this season's part of one
"""

import argparse
import gzip
import json
import mmap
import shutil
import sys
import tempfile
from pathlib import Path

import polars as pl

HERE = Path(__file__).parent
sys.path.insert(0, str(HERE.parent / "ncaa_swapped_scores"))
from fix_scores import EXTENSIONS, download, gzip_file, sha256, stamp, tag_of, upload  # noqa: E402

MANIFEST = HERE / "manifest.json"
#: play-by-play last, as in `fix_scores.py`
KINDS = ("team_box", "player_box", "shots", "possessions", "pbp")
#: stats.ncaa.org has shot locations from this season on
FIRST_SHOTS = 2019
ID = "espn_game_id"


def names_of(league: str, season: int) -> list[str]:
    kinds = [k for k in KINDS if k != "shots" or season >= FIRST_SHOTS]
    return [f"ncaa_{league}_{k}_{season}.{e}" for e in EXTENSIONS for k in kinds]


def missing_ids(league: str, season: int) -> dict[str, str]:
    """The ESPN id of each game this season that the released files have none for."""
    games = pl.read_csv(HERE / "games.csv", schema_overrides={"contest_id": pl.String, ID: pl.String})
    games = games.filter(league=league, season=season)
    return dict(zip(games["contest_id"], games[ID], strict=True))


def before_and_after(released: pl.DataFrame, ids: dict[str, str], name: str) -> tuple[pl.DataFrame, pl.DataFrame]:
    """The table without and with the ids of `ids`, whichever of the two the release holds."""
    game, known = pl.col("contest_id"), pl.col(ID)
    ours = released.select(game, known).filter(game.is_in(list(ids)) & known.is_not_null())
    wrong = ours.filter(known != game.replace_strict(ids, default=None, return_dtype=pl.String))
    assert wrong.is_empty(), f"{name} has another id for {wrong['contest_id'].unique().to_list()}"
    old = released.with_columns(pl.when(game.is_in(list(ids))).then(None).otherwise(known).alias(ID))
    new = old.with_columns(pl.coalesce(game.replace_strict(ids, default=None, return_dtype=pl.String), known).alias(ID))
    return old, new


def r_strings(column: pl.Series) -> bytes:
    """A character column as R's serialize() writes it."""

    def element(value: str | None) -> bytes:
        if value is None:
            return b"\x00\x00\x00\x09\xff\xff\xff\xff"
        return b"\x00\x04\x00\x09" + len(value).to_bytes(4, "big") + value.encode("ascii")

    written = {v: element(v) for v in column.unique()}
    return b"\x00\x00\x00\x10" + len(column).to_bytes(4, "big") + b"".join(map(written.__getitem__, column.to_list()))


def write_rds(source: Path, target: Path, old: pl.Series, new: pl.Series) -> None:
    """Replace the id column inside the released .rds; every other byte of it stays as it is."""
    before, after = r_strings(old), r_strings(new)
    with tempfile.TemporaryDirectory(dir=target.parent) as tmp:
        released, raw = Path(tmp) / "released", Path(tmp) / "raw"
        with gzip.open(source) as src, released.open("wb") as dst:
            shutil.copyfileobj(src, dst, 1 << 24)
        with released.open("rb") as fh, mmap.mmap(fh.fileno(), 0, access=mmap.ACCESS_READ) as data:
            at = data.find(before)
            if at < 0:  # already filled in
                before = after
                at = data.find(before)
            assert at > 0 and data.find(before, at + 1) < 0, f"{ID} was not found exactly once in {source.name}"
            with raw.open("wb") as out, memoryview(data) as view:
                out.write(view[:at])
                out.write(after)
                out.write(view[at + len(before) :])
        gzip_file(raw, target)


def fill(names: list[str], ids: dict[str, str], src: Path, out: Path) -> None:
    """Write the files `names` with the ids into `out`, from the released ones in `src`."""
    for name in sorted({n.split(".")[0] for n in names}):
        # one chunk: the parquet bytes follow the chunks, and the three tables then share every column but the ids
        released = pl.read_parquet(src / f"{name}.parquet").rechunk()
        old, new = before_and_after(released, ids, name)
        assert old.drop(ID).equals(new.drop(ID)) and released.drop(ID).equals(new.drop(ID)), f"{name}: more than ids"
        filled = new.filter(old[ID].ne_missing(new[ID]))
        blank = new.filter(pl.col(ID).is_null())["contest_id"].n_unique()
        print(f"{name}: {filled['contest_id'].n_unique()} games, {filled.height} rows; {blank} games stay blank")
        if filled.is_empty():  # shot locations are missing for some games: such a file stays the released one
            for n in names:
                if n.split(".")[0] == name:
                    shutil.copy(src / n, out / n)
            continue
        if f"{name}.parquet" in names:
            new.write_parquet(out / f"{name}.parquet")
        if f"{name}.csv.gz" in names:
            raw = out / f"{name}.csv"
            new.write_csv(raw)
            gzip_file(raw, out / f"{name}.csv.gz")
            raw.unlink()
        if f"{name}.rds" in names:
            write_rds(src / f"{name}.rds", out / f"{name}.rds", old[ID], new[ID])


def measure(league: str, season: int, out: Path) -> None:
    """Build every file and record its sha256 before and after in ``out``/manifest_{league}_{season}.json."""
    names, ids = names_of(league, season), missing_ids(league, season)
    out.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory() as tmp:
        for n in names:
            download(tag_of(n), n, Path(tmp))
        fill(names, ids, Path(tmp), out)
        sums = {n: {"before": sha256(Path(tmp) / n), "after": sha256(out / n)} for n in names}
    (out / f"manifest_{league}_{season}.json").write_text(json.dumps(sums, indent=1) + "\n")


def expected_files(league: str, season: int) -> dict[str, dict[str, str]]:
    manifest = json.loads(MANIFEST.read_text())
    names = names_of(league, season)
    absent = [n for n in names if n not in manifest]
    if absent:
        sys.exit(f"not listed in the manifest: {absent}")
    return {n: manifest[n] for n in names}


def build(league: str, season: int, out: Path, keep: Path | None = None) -> None:
    """Leave the filled files in ``out``, each with the sha256 the manifest gives. Files already filled are left out.

    The released files they replace are copied to ``keep``.
    """
    expected, ids = expected_files(league, season), missing_ids(league, season)
    out.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory() as tmp:
        src = Path(tmp)
        for n in expected:
            download(tag_of(n), n, src)
        have = {n: sha256(src / n) for n in expected}
        unknown = [n for n, v in expected.items() if have[n] not in (v["before"], v["after"])]
        if unknown:
            sys.exit(f"published since the check, so not touched: {unknown}")
        todo = [n for n, v in expected.items() if have[n] != v["after"]]
        if not todo:
            return print("every file already has the ids")
        if keep:
            keep.mkdir(parents=True, exist_ok=True)
            for n in todo:
                shutil.copy(src / n, keep / n)
        fill(todo, ids, src, out)
    wrong = [n for n in todo if sha256(out / n) != expected[n]["after"]]
    if wrong:
        sys.exit(f"not the checked bytes: {wrong}")
    print(f"{len(todo)} files are the checked bytes")


def publish(league: str, season: int, folder: Path) -> None:
    expected = expected_files(league, season)
    files = [folder / n for n in expected if (folder / n).exists()]
    wrong = [f.name for f in files if sha256(f) != expected[f.name]["after"]]
    if wrong:
        sys.exit(f"not the checked bytes: {wrong}")
    for f in files:
        upload(f, expected[f.name]["before"])
    print(f"{len(files)} files published")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("league", choices=("mbb", "wbb"))
    parser.add_argument("season", type=int, nargs="?")
    parser.add_argument("--build", type=Path, metavar="FOLDER", help="fill in a season's files into FOLDER")
    parser.add_argument(
        "--keep", type=Path, metavar="FOLDER", help="with --build: copy the files it replaces to FOLDER"
    )
    parser.add_argument("--publish", type=Path, metavar="FOLDER", help="upload the season's files from FOLDER")
    parser.add_argument("--measure", type=Path, metavar="FOLDER", help="build and write the season's manifest")
    parser.add_argument("--stamp", action="store_true", help="refresh the releases' timestamps")
    args = parser.parse_args()
    if args.stamp:
        stamp(args.league, KINDS)
    elif args.season and args.build:
        build(args.league, args.season, args.build, args.keep)
    elif args.season and args.publish:
        publish(args.league, args.season, args.publish)
    elif args.season and args.measure:
        measure(args.league, args.season, args.measure)
    else:
        parser.error("give a season with --build, --publish or --measure, or --stamp")


if __name__ == "__main__":
    main()
