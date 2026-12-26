"""Build the basketball tables that sportsdataverse-py computes from this repository's own releases.

Four tables, one file per league and season. Every input is a published release, read with sportsdataverse-py's
loaders, and every number comes from a sportsdataverse-py function: this file only loads, runs and checks.

- ``official_seasons``: one row per official, how the games they worked were played.
- ``game_team_splits`` / ``game_player_splits``: one row per team or player and game, from ESPN's play-by-play.
- ``shot_lineups``: one row per NBA or WNBA shot, with the ten players on the court.
"""

from __future__ import annotations

import importlib
import multiprocessing
import os
from collections.abc import Callable
from dataclasses import dataclass, field

import polars as pl

LEAGUES = ("nba", "wnba", "mbb", "wbb")
KEYS = {
    "official_seasons": ["season", "official_id", "official_name"],
    "game_team_splits": ["game_id", "team_id"],
    "game_player_splits": ["game_id", "team_id", "athlete_id"],
    "shot_lineups": None,  # a shot has no id: two tips in the same second are two rows
}


@dataclass
class Built:
    """One table of one league-season, with what the checks read."""

    frame: pl.DataFrame
    facts: dict[str, object] = field(default_factory=dict)


def _load(league: str, name: str, season: int) -> pl.DataFrame:
    module = importlib.import_module(f"sportsdataverse.{league}.{league}_loaders")
    return getattr(module, f"load_{league}_{name}")([season])


# --- officials ---------------------------------------------------------------------------------------------------


def official_seasons(league: str, season: int) -> dict[str, Built]:
    """The regular season's official profiles."""
    module = importlib.import_module(f"sportsdataverse.{league}.{league}_official_seasons")
    df = getattr(module, f"{league}_official_seasons")(season)
    if df.is_empty():
        return {}
    finished = _load(league, "schedule", season).filter(
        (pl.col("status_type_completed") == True) & (pl.col("season_type") == 2)  # noqa: E712
    )
    finished = finished.select(pl.col("game_id").cast(pl.Int64)).unique()
    officials = _load(league, "officials", season).select(pl.col("game_id").cast(pl.Int64)).unique()
    named = finished.join(officials, on="game_id", how="semi").height
    facts = {
        "games": finished.height,
        "named_share": named / max(finished.height, 1),
        "officials_per_game": df["games"].sum() / max(named, 1),
        "fouls_share": df["fouls_per_game_n"].sum() / df["games"].sum(),
    }
    return {"official_seasons": Built(df, facts)}


# --- game splits -------------------------------------------------------------------------------------------------


def _one_game(job: tuple[str, pl.DataFrame, pl.DataFrame, int]) -> tuple[object, pl.DataFrame | None, pl.DataFrame | None, str]:
    """Both splits of one game. A game that can't be split is reported, not raised, so the season's others still build."""
    from sportsdataverse.nba.nba_game_page import shot_coordinates
    from sportsdataverse.nba.nba_game_splits import player_game_splits, team_game_splits

    league, plays, box, regulation = job
    game = plays["game_id"][0]
    try:
        # ESPN's files have a participant column only in seasons where a play fills it
        plays = plays.with_columns(pl.lit(None, dtype=pl.Int32).alias(c) for c in ("athlete_id_1", "athlete_id_2") if c not in plays.columns)
        plays = shot_coordinates(plays)
        teams = team_game_splits(plays, box, league=league, regulation_periods=regulation)
        # without the box score there are no minutes, so no per-100 rates
        players = player_game_splits(plays, box, league=league, regulation_periods=regulation) if box.height else None
    except Exception as exc:  # noqa: BLE001 - whatever stops one game is counted by the season's check
        return game, None, None, f"{type(exc).__name__}: {exc}"
    empty = "no team rows" if teams.is_empty() else "no player rows" if players is not None and players.is_empty() else ""
    return game, teams, players, empty


def _regulation_periods(league: str, season: int, schedule: pl.DataFrame) -> dict[object, int]:
    from sportsdataverse.nba.nba_game_page import game_regulation_periods

    column = "format_regulation_periods"
    if column not in schedule.columns:
        return {}
    rows = schedule.select("game_id", column).unique("game_id", keep="first", maintain_order=True)
    return {game: game_regulation_periods(league, season=season, format_regulation_periods=periods) for game, periods in rows.iter_rows()}


BOX_STATS = ("minutes", "points", "field_goals_attempted", "free_throws_attempted", "rebounds", "assists", "steals", "blocks", "turnovers", "fouls")


def _without_unnamed(boxes: pl.DataFrame) -> pl.DataFrame:
    """Leave out the players ESPN's box scores list without an id who have nothing recorded.

    They sat out, and two on one team can't be told apart. One with a stat stays, for the checks to judge."""
    recorded = pl.any_horizontal(pl.col(BOX_STATS).cast(pl.Float64).fill_null(0) != 0)
    return boxes.filter(pl.col("athlete_id").is_not_null() | recorded)


def _keyed(parts: list[pl.DataFrame], season: int, keys: list[str]) -> pl.DataFrame:
    df = pl.concat(parts, how="vertical").with_columns(pl.lit(season, dtype=pl.Int32).alias("season"))
    rest = [c for c in df.columns if c not in ("game_id", "season")]
    return df.select("game_id", "season", *rest).sort(keys, nulls_last=True)


def game_splits(league: str, season: int, workers: int | None = None) -> dict[str, Built]:
    """The team and the player splits of every game with play-by-play."""
    from sportsdataverse.basketball.espn_order_repairs import _sort_in_play_order
    from sportsdataverse.nba.nba_game_page import game_regulation_periods

    plays = _load(league, "pbp", season)
    boxes = _without_unnamed(_load(league, "player_boxscore", season))
    schedule = _load(league, "schedule", season)
    if plays.is_empty() or schedule.is_empty():
        return {}
    if not plays.schema["game_id"] == boxes.schema["game_id"] == schedule.schema["game_id"]:
        raise TypeError(f"{league} {season}: game_id has different types in the plays, box scores and schedule")
    regulation = _regulation_periods(league, season, schedule)
    default = game_regulation_periods(league, season=season)
    by_game = {k[0]: v for k, v in boxes.partition_by("game_id", as_dict=True).items()}
    jobs = [
        (league, g, by_game.get(g["game_id"][0], boxes.clear()), regulation.get(g["game_id"][0], default))
        for g in _sort_in_play_order(plays.filter(pl.col("game_id").is_not_null())).partition_by("game_id", maintain_order=True)
    ]
    # the games are small: one polars thread each and a process per core is about four times as fast
    os.environ["POLARS_MAX_THREADS"] = "1"
    with multiprocessing.get_context("spawn").Pool(workers or os.cpu_count()) as pool:
        done = pool.map(_one_game, jobs, chunksize=16)
    failed = {str(game): why for game, _, _, why in done if why}
    teams = [t for _, t, _, _ in done if t is not None and t.height]
    players = [p for _, _, p, _ in done if p is not None and p.height]
    out: dict[str, Built] = {}
    if teams:
        df = _keyed(teams, season, KEYS["game_team_splits"])
        out["game_team_splits"] = Built(df, {"games_read": len(jobs), "failed": failed, **_scores(df, schedule)})
    if players:
        df = _keyed(players, season, KEYS["game_player_splits"])
        out["game_player_splits"] = Built(df, {"games_read": len(jobs), "failed": failed, **_box_points(df, boxes)})
    return out


def _scores(teams: pl.DataFrame, schedule: pl.DataFrame) -> dict[str, object]:
    """How often a team's points in the plays equal its final score in the schedule."""
    done = schedule.filter(pl.col("status_type_completed") == True).unique("game_id")  # noqa: E712
    final = pl.concat(
        done.select("game_id", pl.col(f"{s}_id").cast(pl.Int32).alias("team_id"), pl.col(f"{s}_score").cast(pl.Int64).alias("final"))
        for s in ("home", "away")
    )
    both = teams.select("game_id", "team_id", "points").join(final, on=["game_id", "team_id"], how="inner")
    gap = (both["points"] - both["final"]).abs()
    return {"teams_compared": both.height, "final_score_share": (gap == 0).mean(), "final_score_mean_gap": gap.mean()}


def _box_points(players: pl.DataFrame, boxes: pl.DataFrame) -> dict[str, object]:
    """How often a player's points in the plays equal their points in the box score."""
    box = boxes.select("game_id", "athlete_id", pl.col("points").cast(pl.Int64).alias("box")).drop_nulls().unique(["game_id", "athlete_id"])
    both = players.select("game_id", "athlete_id", "points").join(box, on=["game_id", "athlete_id"], how="inner")
    gap = (both["points"] - both["box"]).abs()
    return {"players_compared": both.height, "box_points_share": (gap == 0).mean(), "box_points_mean_gap": gap.mean()}


# --- shot lineups ------------------------------------------------------------------------------------------------


def shot_lineups(league: str, season: int) -> dict[str, Built]:
    """Every shot of an NBA or WNBA season with the ten players on the court."""
    from sportsdataverse._common.shot_lineups import pro_shot_lineups, shot_lineup_coverage

    asset = season - 1 if league == "nba" else season  # the NBA Stats files are named by the year a season starts
    shots, possessions = _load(league, "stats_shots", asset), _load(league, "stats_possessions", asset)
    if shots.is_empty() or possessions.is_empty():
        return {}
    df = pro_shot_lineups(shots, possessions).filter(pl.col("season") == season).drop("espn_game_id")  # always empty here
    coverage = shot_lineup_coverage(df.with_columns(pl.lit(None, dtype=pl.Int64).alias("espn_game_id")))
    return {"shot_lineups": Built(df, coverage.drop("season").to_dicts()[0] if coverage.height else {})}


BUILDERS: dict[str, Callable[[str, int], dict[str, Built]]] = {
    "official_seasons": official_seasons,
    "game_splits": game_splits,
    "shot_lineups": shot_lineups,
}
