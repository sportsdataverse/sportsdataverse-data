"""Build one season of unmodified play-by-play from raw game files, and check it against them.

One row per play in the source's order, with the source's column names and values. Nested fields get dotted
names, lists are JSON text, and `source_game_id` (the raw file's name) is the only added column. Football rows
also repeat the source's drive fields as `drive.*`.

The build reads with orjson. The check re-reads the finished parquet and the raw files with the standard json
module and compares every value both ways, so a changed, dropped or invented value counts as a difference.
"""

import gzip
import json
import os

import orjson
import pyarrow as pa
import pyarrow.parquet as pq

GAMES_PER_CHUNK = 150
KIND = {bool: "bool", int: "int", float: "float", str: "str", list: "json", dict: "json"}


def read_raw(path):
    with open(path, "rb") as f:
        body = f.read()
    return gzip.decompress(body) if body[:2] == b"\x1f\x8b" else body


def game_id(path):
    return os.path.basename(path).split(".")[0]


def source_season(source, game):
    """The season the raw file itself states, or None where the source doesn't state one."""
    if source == "nflcom_nfl":
        return game.get("season")
    if source.startswith("espn_"):
        return ((game.get("header") or {}).get("season") or {}).get("year")
    return None


def plays(source, game):
    """Yield (play, drive or None) in source order."""
    if source in ("espn_cfb", "espn_nfl"):
        drives = game.get("drives") or {}
        listed = list(drives.get("previous") or [])
        current = drives.get("current")
        if current and current.get("id") not in {d.get("id") for d in listed}:
            listed.append(current)
        for drive in listed:
            fields = {k: v for k, v in drive.items() if k != "plays"}
            for play in drive.get("plays") or []:
                yield play, fields
    elif source == "nflcom_nfl":
        chart = game.get("driveChart") or {}
        by_sequence = {}
        for drive in chart.get("drives") or []:
            if drive.get("sequence") in by_sequence:
                raise ValueError("duplicate drive sequence")
            by_sequence[drive.get("sequence")] = drive
        for play in chart.get("plays") or []:
            sequence = play.get("driveSequence")
            yield play, by_sequence.get(sequence) if sequence is not None else None
    else:
        if source.startswith("espn_"):
            listed = game.get("plays")
        elif source in ("nhl_nhl", "hockeytech_pwhl"):
            listed = game.get("pbp_raw")
            if source == "nhl_nhl":
                listed = (listed or {}).get("plays")
        elif source in ("nbastats_nba", "wnbastats_wnba"):
            listed = (game.get("game") or {}).get("actions")
        elif source == "mlbstatsapi_mlb":
            listed = ((game.get("liveData") or {}).get("plays") or {}).get("allPlays")
        else:
            raise ValueError(f"unknown source {source}")
        if listed and not isinstance(listed, list):
            raise ValueError("plays are not a list")
        for play in listed or []:
            yield play, None


def flatten(obj, prefix, row):
    for key, value in obj.items():
        if "." in key:
            raise ValueError(f"dotted key {key}")
        if type(value) is dict and value:
            flatten(value, f"{prefix}{key}.", row)
        else:
            if prefix + key in row:
                raise ValueError(f"column clash {prefix}{key}")
            row[prefix + key] = value


def arrow_type(kinds):
    if not kinds:
        return pa.null()
    if kinds == {"bool"}:
        return pa.bool_()
    if kinds == {"int"}:
        return pa.int64()
    if kinds <= {"int", "float"}:
        return pa.float64()
    return pa.string()


def published_type(kinds, known):
    """The column's type, kept in line with `known`, its type in the seasons already published."""
    this = arrow_type(kinds)
    if pa.types.is_null(this):
        return pa.type_for_alias(known) if known else pa.string()
    return pa.float64() if pa.types.is_int64(this) and known == "double" else this


def as_text(value):
    if value is None or type(value) is str:
        return value
    return json.dumps(value, ensure_ascii=False, separators=(",", ":"))


def convert(array, target, n):
    if array is None:
        return pa.nulls(n, target)
    if array.type == target:
        return array
    if pa.types.is_string(target):
        return pa.array([as_text(v) for v in array.to_pylist()], target)
    return array.cast(target)


def build_season(source, season, files, raw_dir, out, known_types):
    """Write the season to `out` and return its report. No file is written when no game has plays."""
    files = sorted(files, key=os.path.basename)
    if len({game_id(f) for f in files}) != len(files):
        raise ValueError("duplicate game file")
    kinds, chunks, no_plays, mismatch, without_drive = {}, [], [], [], 0
    for start in range(0, len(files), GAMES_PER_CHUNK):
        rows, ids = [], []
        for f in files[start : start + GAMES_PER_CHUNK]:
            game, before = orjson.loads(read_raw(f"{raw_dir}/{f}")), len(rows)
            stated = source_season(source, game)
            if stated is not None and stated != season:
                mismatch.append([game_id(f), stated])
            for play, drive in plays(source, game):
                row = {}
                flatten(play, "", row)
                if "source_game_id" in row:
                    raise ValueError("source_game_id exists in the source")
                if drive is not None:
                    flatten(drive, "drive.", row)
                elif source == "nflcom_nfl":
                    without_drive += 1
                rows.append(row)
                ids.append(game_id(f))
            if len(rows) == before:
                no_plays.append(game_id(f))
        columns = {}
        for i, row in enumerate(rows):
            for name, value in row.items():
                if name not in columns:
                    columns[name] = [None] * len(rows)
                columns[name][i] = value
        arrays = {}
        for name, values in columns.items():
            found = {KIND[t] for t in set(map(type, values)) if t is not type(None)}
            kinds.setdefault(name, set()).update(found)
            if found == {"int", "float"} and any(type(v) is int and abs(v) > 2**53 for v in values):
                raise ValueError(f"integer too large for a float column: {name}")
            chunk_type = arrow_type(found)
            text = pa.types.is_string(chunk_type)
            arrays[name] = pa.array([as_text(v) for v in values] if text else values, chunk_type)
        chunks.append((ids, arrays))

    # an object that is null in some plays and filled in others is already spelled out by its dotted columns
    names = [k for k, found in kinds.items() if found or not any(o.startswith(f"{k}.") for o in kinds)]
    types = {k: published_type(kinds[k], known_types.get(k)) for k in names}
    report = {
        "games": len(files),
        "games_without_plays": no_plays,
        "plays": sum(len(ids) for ids, _ in chunks),
        "columns": len(names) + 1,
        "season_mismatch": mismatch,
        "plays_without_drive": without_drive,
        "types": {k: str(t) for k, t in types.items()},
    }
    if not report["plays"]:
        return report
    schema = pa.schema([("source_game_id", pa.string()), *types.items()])
    with pq.ParquetWriter(out, schema, compression="zstd", compression_level=9) as writer:
        for ids, arrays in chunks:
            table = [pa.array(ids, pa.string()), *(convert(arrays.get(k), types[k], len(ids)) for k in names)]
            writer.write_table(pa.table(table, schema=schema), row_group_size=max(len(ids), 1))
    report["differences"], report["values_compared"], report["examples"] = compare(source, files, raw_dir, out)
    return report


def leaves(obj, prefix=""):
    stack = [(prefix, obj)]
    while stack:
        prefix, obj = stack.pop()
        for key, value in obj.items():
            if isinstance(value, dict) and value:
                stack.append((f"{prefix}{key}.", value))
            elif value is not None:
                yield prefix + key, value


def same(stored, value):
    if type(stored) is type(value):
        return stored == value
    if type(stored) is str:
        parsed = json.loads(stored)
        return type(parsed) is type(value) and parsed == value
    return type(stored) is float and type(value) is int and stored == value


def compare(source, files, raw_dir, path):
    """Compare every value of the parquet with the raw files: (differences, values compared, examples)."""
    parquet = pq.ParquetFile(path)
    position = {name: i for i, name in enumerate(parquet.schema_arrow.names)}

    def table_rows():
        for group in range(parquet.num_row_groups):
            yield from zip(*[c.to_pylist() for c in parquet.read_row_group(group).columns], strict=True)

    stored, differences, compared, examples = table_rows(), 0, 0, []
    for f in sorted(files, key=os.path.basename):
        for play, drive in plays(source, json.loads(read_raw(f"{raw_dir}/{f}"))):
            row = next(stored, None)
            if row is None:
                return differences + 1, compared, [*examples, "table too short"]
            if row[0] != game_id(f):
                return differences + 1, compared, [*examples, f"game order at {game_id(f)}"]
            n = 1
            for part in [leaves(play)] + ([leaves(drive, "drive.")] if drive is not None else []):
                for name, value in part:
                    n += 1
                    cell = row[position[name]] if name in position else None
                    if cell is None or not same(cell, value):
                        differences += 1
                        examples.append(f"{game_id(f)} {name}: {value!r:.80} stored as {cell!r:.80}")
            compared += n
            if sum(cell is not None for cell in row) != n:
                differences += 1
                examples.append(f"{game_id(f)}: extra or missing cells")
            examples = examples[:5]
    if next(stored, None) is not None:
        return differences + 1, compared, [*examples, "table too long"]
    return differences, compared, examples
