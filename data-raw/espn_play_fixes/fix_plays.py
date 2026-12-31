"""Correct past games in the released ESPN basketball plays, shots, team boxes and player boxes.

sportsdataverse-py reads these games correctly since #2081. There are two plans: `games` (27 games, the default) and
`free_throws` (the other games whose technical free throws, made or missed, counted as second-chance plays). A plan's parquet file
lists every value that changes: where it is, what the release holds and what that code gives. This script writes those
values into the released files and changes nothing else. It stops when a file holds neither the old values nor the new
ones.

One season at a time, all its tables. `--build` downloads the files, corrects them and checks them. `--publish` uploads
them, each only while the release still holds the file it was built from.

    python fix_plays.py mbb --audit                    # read-only, no corrected files
    python fix_plays.py mbb 2013 --build corrected      # uploads nothing
    python fix_plays.py mbb 2013 --publish corrected
    python fix_plays.py mbb --stamp                     # after the last season: refresh the releases' timestamps
    python fix_plays.py nba 2005 --plan free_throws --build corrected
"""

import argparse
import gzip
import json
import re
import subprocess
import sys
import tempfile
import time
from contextlib import redirect_stdout
from pathlib import Path

import polars as pl
from sportsdataverse._rds import _column_writer, _RdsWriter

sys.path.insert(0, str(Path(__file__).parents[1] / "ncaa_swapped_scores"))
sys.path.insert(0, str(Path(__file__).parents[1] / "espn_spread_sign"))
from fix_scores import REPO, download, released_digests, sha256, wait_for_requests
from fix_sign import write_csv
import review
from games import LEAGUES, PLANS, TABLES, loader_of, seasons, tag_of
from review import READY, inspect_table, plan

#: parquet last: the daily build compares its own parquet with the released one to decide whether to upload.
EXTENSIONS = ("csv", "csv.gz", "rds", "parquet")
#: what each file was built from, kept beside the corrected files
SOURCES = "sources.json"
PENDING = "pending-upload.json"


def assets(stem: str, released: dict[str, str]) -> dict[str, str]:
    """All captured tables ship in three formats. Never patch only a subset."""
    found = {n: d for n, d in released.items() if n.split(".")[0] == stem}
    fixed = {f"{stem}.parquet", f"{stem}.rds"}
    if set(found) not in (fixed | {f"{stem}.csv"}, fixed | {f"{stem}.csv.gz"}):
        sys.exit(f"{stem}: insufficient or unexpected files: {sorted(found)}")
    if not all(isinstance(d, str) and re.fullmatch("[0-9a-f]{64}", d) for d in found.values()):
        sys.exit(f"{stem}: missing or malformed asset digest")
    return {f"{stem}.{e}": found[f"{stem}.{e}"] for e in EXTENSIONS if f"{stem}.{e}" in found}


def audit(league: str, season: int | None, local: Path | None) -> None:
    """Check all requested parquets against the public release and print one JSON record per table."""
    cells = plan(league, season)
    failed = False
    for (year, table), part in cells.group_by("season", "table", maintain_order=True):
        tag, stem = tag_of(league, table), f"{TABLES[table][1]}_{year}"
        name = f"{stem}.parquet"
        info = dict(league=league, season=year, table=table, file=name)
        try:
            digest = assets(stem, released_digests(tag))[name]
            info["sha256"] = digest
            with tempfile.TemporaryDirectory() as tmp:
                if local is None:
                    with redirect_stdout(sys.stderr):
                        download(tag, name, Path(tmp))
                    path = Path(tmp) / name
                else:
                    path = local / table / "parquet" / name
                actual = sha256(path)
                if actual != digest:
                    info.update(state="stale", observed_sha256=actual)
                else:
                    columns = sorted({"game_id", "team_id", *part["column"]})
                    parquet = pl.scan_parquet(path)
                    available = parquet.collect_schema().names()
                    data = parquet.select(c for c in columns if c in available).collect()
                    info.update(inspect_table(data, part)[0])
        except (OSError, SystemExit, subprocess.CalledProcessError, json.JSONDecodeError) as exc:
            info.update(state="insufficient", reason=str(exc))
        except (pl.exceptions.PolarsError, TypeError, ValueError, KeyError) as exc:
            info.update(state="malformed", reason=str(exc))
        try:
            line = json.dumps(info, allow_nan=False)
        except (TypeError, ValueError):
            info = dict(league=league, season=year, table=table, file=name, state="malformed")
            line = json.dumps(info)
        print(line, flush=True)
        failed |= info["state"] not in READY
    if failed:
        sys.exit("audit blocked: inspect the reported tables before building")


def corrected(released: pl.DataFrame, cells: pl.DataFrame, name: str) -> pl.DataFrame:
    """Apply only a fully matched preimage. A fully corrected table is a no-op."""
    report, located = inspect_table(released, cells)
    if report["state"] == "after":
        return released
    if report["state"] != "before":
        sys.exit(f"{name}: {json.dumps(report)}")
    new = released.clone()
    for (column,), part in located.filter(pl.col("before") != pl.col("after")).group_by("column"):
        values = pl.Series([json.loads(v) for v in part["after"]], dtype=released.schema[column])
        new = new.with_columns(released[column].scatter(part["at"], values))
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
    """Check one table and record all its digests, including unchanged companions."""
    tag, stem = tag_of(league, table), f"{TABLES[table][1]}_{season}"
    digests = assets(stem, released_digests(tag))
    names = list(digests)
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
    if new is not old:
        check(old, new, cells, stem)
        new.write_parquet(out / parquet.name)
        assert pl.read_parquet(out / parquet.name).equals(new), f"{parquet.name}: the written file differs"
    for n in names[:-1]:
        with tempfile.TemporaryDirectory() as tmp:
            write = write_rds if n.endswith(".rds") else write_csv
            # Even an already-correct parquet may have stale companion files.
            target = out / n if new is not old else Path(tmp) / f"check-{n}"
            write(fetch(n, Path(tmp)), target, old, new)
    if new is old:
        parquet.unlink()
        return {n: {"tag": tag, "before": digests[n], "after": digests[n]} for n in names}
    return {n: {"tag": tag, "before": digests[n], "after": sha256(out / n)} for n in names}


def build(league: str, season: int, out: Path) -> None:
    """Leave the season's corrected files in ``out`` with `sources.json`."""
    if out.exists() and any(out.iterdir()):
        sys.exit("build into a fresh folder to avoid reusing an earlier manifest")
    cells = plan(league, season)
    files: dict[str, dict[str, str]] = {}
    for table in TABLES:
        part = cells.filter(pl.col("table") == table)
        if part.height:
            done = build_table(league, season, table, part, out)
            print(
                f"{league} {season} {table}: {len(done)} files"
                if any(v["before"] != v["after"] for v in done.values())
                else f"{table} is corrected already",
                flush=True,
            )
            files |= done
    built = {"league": league, "season": season, "plan": review.PLAN_SHA256, "files": files}
    (out / SOURCES).write_text(json.dumps(built))


def unique_keys(pairs: list[tuple]) -> dict:
    data = dict(pairs)
    if len(data) != len(pairs):
        sys.exit("duplicate key in sources.json")
    return data


def upload(path: Path, values: dict[str, str], manifest: str, recovering: bool) -> None:
    """Unlike the shared uploader, never create a missing asset on an ordinary first attempt."""
    tag = values["tag"]
    pending = path.parent / PENDING
    for attempt in range(5):
        if attempt:
            time.sleep(10 * attempt)
        wait_for_requests()
        if sha256(path) != values["after"]:
            sys.exit(f"{path.name}: changed locally before upload")
        # Check after waiting and immediately before the destructive operation.
        live = released_digests(tag)
        if live.get(path.name) == values["after"]:
            return
        if live.get(path.name) != values["before"]:
            if path.name in live or not (recovering or attempt):
                sys.exit(f"{path.name}: missing or replaced before upload")
        pending.write_text(json.dumps({"file": path.name, "manifest": manifest}))
        subprocess.run(["gh", "release", "upload", tag, str(path), "-R", REPO, "--clobber"], check=False)
    if released_digests(tag).get(path.name) != values["after"]:
        sys.exit(f"{path.name} did not arrive: run this job again")


def publish(league: str, season: int, folder: Path, resume: bool = False) -> None:
    """Verify the whole season, including unchanged tables, before the first upload."""
    cells = plan(league, season)
    if not (folder / SOURCES).is_file():
        sys.exit(f"no {SOURCES} in {folder}: build the season again")
    built = json.loads((folder / SOURCES).read_text(), object_pairs_hook=unique_keys)
    if (built.get("league"), built.get("season"), built.get("plan")) != (league, season, review.PLAN_SHA256):
        sys.exit("season or patch differs: build the season again")
    pending = folder / PENDING
    manifest = sha256(folder / SOURCES)
    retry = json.loads(pending.read_text(), object_pairs_hook=unique_keys) if resume and pending.is_file() else None
    files = built["files"]
    recovering = None
    changes = {}
    checked = set()
    for table in TABLES:
        if table not in cells["table"]:
            continue
        stem, tag = f"{TABLES[table][1]}_{season}", tag_of(league, table)
        group = {n: v for n, v in files.items() if n.split(".")[0] == stem}
        before = assets(stem, {n: v["before"] for n, v in group.items()})
        after = assets(stem, {n: v["after"] for n, v in group.items()})
        released = {n: d for n, d in released_digests(tag).items() if n.split(".")[0] == stem}
        if set(released) - set(before):
            sys.exit(f"{stem}: new formats since build")
        for name in before:
            checked.add(name)
            if group[name]["tag"] != tag:
                sys.exit(f"{name}: unexpected release tag")
            changed = before[name] != after[name]
            if changed and sha256(folder / name) != after[name]:
                sys.exit(f"{name}: not the checked bytes")
            if released.get(name) == after[name]:
                continue
            if released.get(name) != before[name]:
                # Re-run only the exact replacement interrupted in this season's previous attempt.
                if not (
                    changed and name not in released and not changes and retry == {"file": name, "manifest": manifest}
                ):
                    sys.exit(f"{name}: missing or replaced since the build")
                recovering = name
            changes[name] = group[name]
    if set(files) != checked:
        sys.exit("unexpected files in sources.json")
    for name, values in changes.items():
        upload(folder / name, values, manifest, name == recovering)
        pending.unlink(missing_ok=True)
    pending.unlink(missing_ok=True)
    print(f"{league} {season}: {len(changes)} files published")


def stamp(league: str) -> None:
    from sportsdataverse.release import upload_release_sidecars

    changed = plan(league)["table"].unique().to_list()
    for table in changed:
        upload_release_sidecars(
            tag_of(league, table),
            runner=lambda args: subprocess.run(["gh", *args], check=True),
            pkg_function=loader_of(league, table),
            repo=REPO,
        )


def main() -> None:
    if sys.flags.optimize:
        sys.exit("assertions must be enabled for release checks")
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("league", choices=LEAGUES)
    parser.add_argument("season", type=int, nargs="?")
    parser.add_argument("--plan", choices=PLANS, default="games", help="which corrections (default: %(default)s)")
    parser.add_argument("--local", type=Path, help="audit producer files under TABLE/parquet/ against GitHub digests")
    parser.add_argument("--resume", action="store_true", help="allow a changed asset missing after interrupted upload")
    action = parser.add_mutually_exclusive_group(required=True)
    action.add_argument("--audit", action="store_true", help="inspect released parquets without making corrections")
    action.add_argument("--build", type=Path, metavar="FOLDER", help="correct a season's files into FOLDER")
    action.add_argument("--publish", type=Path, metavar="FOLDER", help="upload the season's files from FOLDER")
    action.add_argument("--stamp", action="store_true", help="refresh the releases' timestamps")
    args = parser.parse_args()
    if args.local and not args.audit:
        parser.error("--local requires --audit")
    if args.resume and not args.publish:
        parser.error("--resume requires --publish")
    if args.stamp and args.season is not None:
        parser.error("--stamp is league-wide")
    review.use(args.plan)
    if args.season is not None and (args.league, args.season) not in seasons(args.plan):
        sys.exit(f"{args.league} {args.season} has no game to correct")
    if args.audit:
        audit(args.league, args.season, args.local)
    elif args.stamp:
        stamp(args.league)
    elif args.season and args.build:
        build(args.league, args.season, args.build)
    elif args.season and args.publish:
        publish(args.league, args.season, args.publish, args.resume)
    else:
        parser.error("give a season with --build or --publish, or --stamp")


if __name__ == "__main__":
    main()
