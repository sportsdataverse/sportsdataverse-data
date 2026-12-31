"""Inspect the captured patch against a release, without changing either."""

import hashlib
import json
import math
import sys
from collections import Counter
from pathlib import Path

import polars as pl

from games import PLANS, TABLES

READY = ("before", "after")


def use(name: str) -> None:
    """Choose the plan. Its values are the two builds described in README.md: never accept a partial plan."""
    global CELLS, COUNTS, PLAN_SHA256
    cells, counts, PLAN_SHA256 = PLANS[name]
    CELLS, COUNTS = (Path(__file__).with_name(f) for f in (cells, counts))


use("games")


def plan(league: str, season: int | None = None) -> pl.DataFrame:
    raw = CELLS.read_bytes()
    if hashlib.sha256(raw).hexdigest() != PLAN_SHA256:
        sys.exit(f"unrecognized {CELLS.name}: verify both captured builds")
    cells = pl.read_parquet(raw).filter(pl.col("league") == league)
    if season is not None:
        cells = cells.filter(pl.col("season") == season)
    if cells.is_empty():
        sys.exit(f"no corrections for {league} {season}")
    return cells


def same(a: object, b: object) -> bool:
    """Allow only the existing margin for floating-point differences between machines."""
    if isinstance(a, float) and isinstance(b, float):
        return math.isclose(a, b, rel_tol=0, abs_tol=1e-6)
    if isinstance(a, bool) != isinstance(b, bool):
        return False
    return a == b


def inspect_table(released: pl.DataFrame, cells: pl.DataFrame) -> tuple[dict, pl.DataFrame]:
    """Return diagnostics and the row map. Count only games touched by this table's patch."""
    groups = cells.select("league", "season", "table").unique()
    if groups.height != 1 or cells.select("game_id", "row", "column").is_duplicated().any():
        return {"state": "malformed", "reason": "expected one table with unique targets"}, cells
    league, season, table = groups.row(0)
    key = f"{league}/{season}/{table}"
    expected = json.loads(COUNTS.read_text())[key]
    games = sorted(set(cells["game_id"]))
    if set(map(str, games)) != set(expected):
        sys.exit(f"{key}: row counts do not cover this plan")
    anchors = TABLES[table][2]
    targets = cells.select("game_id", "row").unique().height
    for column in anchors:
        keys = cells.filter(pl.col("column") == column)
        if keys.height != targets or not keys["before"].equals(keys["after"]) or "null" in keys["before"]:
            return {"state": "malformed", "identity": column}, cells
    missing = {"game_id", "team_id", *cells["column"]} - set(released.columns)
    if missing:
        return {"state": "insufficient", "missing_columns": sorted(missing)}, cells

    # Row numbers in the plan are within each game, not within a season.
    rows = released.select("game_id", *TABLES[table][2]).with_row_index("at").filter(pl.col("game_id").is_in(games))
    actual = Counter(rows["game_id"])
    sizes = [
        {"game_id": g, "expected": expected[str(g)], "observed": actual[g]}
        for g in games
        if actual[g] != expected[str(g)]
    ]
    if sizes:
        return {"state": "insufficient", "row_counts": sizes}, cells
    # Consecutive free throws may have the same player, clock and type.
    if table != "shots":
        duplicate = rows.filter(rows.drop("at").is_duplicated())
        if duplicate.height:
            return {"state": "duplicate", "keys": duplicate.drop("at").head(5).to_dicts()}, cells
    places = rows.select("game_id", "at", row=pl.int_range(pl.len(), dtype=pl.Int64).over("game_id"))
    located = cells.join(places, on=["game_id", "row"], how="left", maintain_order="left")
    if located["at"].null_count():
        return {"state": "insufficient", "missing_rows": located["at"].null_count()}, cells

    totals = Counter()
    examples = {}
    for (column,), part in located.group_by("column", maintain_order=True):
        now = released[column].gather(part["at"]).to_list()
        for (game, row, at, old, new), value in zip(
            part.select("game_id", "row", "at", "before", "after").iter_rows(), now, strict=True
        ):
            if column in anchors and value is None:
                return {"state": "insufficient", "game_id": game, "row": row, "missing_key": column}, cells
            if isinstance(value, float) and not math.isfinite(value):
                return {"state": "malformed", "game_id": game, "row": row, "field": column}, cells
            before, after = json.loads(old), json.loads(new)
            left, right = same(value, before), same(value, after)
            if left and right:
                continue
            state = "before" if left else "after" if right else "conflict"
            totals[state] += 1
            # Bound the diagnostic output even if a whole game changed.
            sample = (state, game, column)
            if sample not in examples:
                examples[sample] = dict(
                    game_id=game,
                    team_id=released["team_id"][at],
                    row=row,
                    field=column,
                    before=before,
                    after=after,
                    observed=value,
                )
    if totals["conflict"]:
        status = "conflict"
    elif totals["before"] and totals["after"]:
        status = "partial"
    else:
        status = "before" if totals["before"] else "after"
    report = {"state": status, "cells": dict(totals)}
    if status not in READY:
        report["examples"] = [v for (s, _, _), v in examples.items() if status == "partial" or s == "conflict"]
    return report, located
