"""What a built table must hold before it may replace, or join, the published ones.

Each limit sits below every season that is published and above the seasons that are left out, both measured on the
real files (see the README's table). A table that fails is not uploaded and the published file stays.
"""

from __future__ import annotations

from collections.abc import Sequence

import polars as pl

from build import KEYS, Built

#: The first season of each table and league whose source is complete enough. Earlier ones fail the checks below.
FIRST_SEASON = {
    "official_seasons": {"nba": 2000, "wnba": 2013, "mbb": 2005, "wbb": 2020},
    "game_splits": {"nba": 2007, "wnba": 2007, "mbb": 2011, "wbb": 2012},
    "shot_lineups": {"nba": 1997, "wnba": 1997},
}
#: Later seasons that fail them too: ESPN names the officials of 8% of the men's games of 2009 and of none in 2010,
#: and its plays lack made baskets in the NBA's 2015-16 (about one per team-game) and the women's 2014-15.
LEFT_OUT = {
    ("official_seasons", "mbb"): {2009, 2010},
    ("game_splits", "nba"): {2016},
    ("game_splits", "wbb"): {2015},
}
#: A season younger than this is left alone: its shares would swing on a single game.
MIN_GAMES = 30
#: A share of the published rows or games that a new file may lose (a game taken down, a player merged).
MAX_LOSS = 0.01


def _least(table: str, facts: dict[str, object], name: str, floor: float) -> list[str]:
    value = facts.get(name)
    if value is None or not float(value) >= floor:  # type: ignore[arg-type]  # `not >=` also refuses NaN
        return [f"{table}: {name} is {value}, below {floor}"]
    return []


def problems(table: str, league: str, season: int, built: Built) -> list[str]:
    """Everything wrong with one built table; an empty list lets it through."""
    df, facts, found = built.frame, built.facts, []
    if df.is_empty():
        return [f"{table}: no rows"]
    if df["season"].unique().to_list() != [season]:
        found.append(f"{table}: rows of other seasons than {season}")
    keys = KEYS[table]
    if keys and df.select(keys).is_duplicated().any():
        found.append(f"{table}: {df.select(keys).is_duplicated().sum()} rows share their {', '.join(keys)}")
    if table == "official_seasons":
        if df["official_name"].null_count():
            found.append(f"{table}: rows without a name")
        if league == "wnba" and df["official_name"].is_duplicated().any():
            found.append(f"{table}: one WNBA official on two rows")
        found += _least(table, facts, "named_share", 0.90)
        found += _least(table, facts, "fouls_share", 0.85)
        found += _least(table, facts, "officials_per_game", 2.5)
        if facts["officials_per_game"] > 3.5:  # type: ignore[operator]
            found.append(f"{table}: {facts['officials_per_game']:.2f} officials a game")
    elif table == "game_team_splits":
        found += _least(table, facts, "final_score_share", 0.95)
        if (df.group_by("game_id").len()["len"] != 2).any():
            found.append(f"{table}: a game without exactly two teams")
    elif table == "game_player_splits":
        found += _least(table, facts, "box_points_share", 0.95)
    elif table == "shot_lineups":
        found += _least(table, facts, "eligible_full_share", 0.99)
    failed, read = facts.get("failed") or {}, facts.get("games_read", 0)
    if len(failed) > 0.005 * read:  # type: ignore[operator,arg-type]
        first = next(iter(failed.items()))  # type: ignore[union-attr]
        found.append(f"{table}: {len(failed)} of {read} games failed, e.g. {first}")  # type: ignore[arg-type]
    return found


def lost(table: str, new: pl.DataFrame, published: pl.DataFrame) -> list[str]:
    """What the published file has and the new one does not."""
    found = []
    counts = {"rows": (published.height, new.height)}
    if "game_id" in published.columns and "game_id" in new.columns:
        counts["games"] = (published["game_id"].n_unique(), new["game_id"].n_unique())
    for what, (before, after) in counts.items():
        if before - after > max(2, MAX_LOSS * before):
            found.append(f"{table}: {after:,} {what}, {before:,} are published")
    gone = [c for c in published.columns if c not in new.columns]
    if gone:
        found.append(f"{table}: published columns are gone: {gone}")
    types = [c for c in published.columns if c in new.columns and new.schema[c] != published.schema[c]]
    if types:
        found.append(f"{table}: columns changed type: {types}")
    empty = [
        c
        for c in published.columns
        if c in new.columns and new[c].null_count() == new.height and published[c].null_count() < published.height
    ]
    if empty:
        found.append(f"{table}: columns are now empty: {empty}")
    return found


def seasons_to_build(table: str, league: str, wanted: Sequence[int]) -> list[int]:
    """``wanted`` without the seasons that are left out, sorted."""
    left_out = LEFT_OUT.get((table, league), set())
    return sorted({s for s in wanted if s >= FIRST_SEASON[table][league] and s not in left_out})
