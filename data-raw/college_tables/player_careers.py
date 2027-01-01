"""One id per college basketball player across seasons and schools, from the published rosters.

stats.ncaa.org gives a player a new id every season. ``sportsdataverse.mbb.link_player_careers`` joins those ids with
names, schools, ESPN ids, heights, classes and hometowns; this turns its rows into the released table. Needs the newer
sportsdataverse in ``requirements_careers.txt``.
"""

from __future__ import annotations

import importlib

import polars as pl

SEASONS = range(2010, 2028)
COLUMNS = (
    "season", "career_id", "player_id", "player", "team_id", "team", "ncaa_org_id", "class", "height", "games",
    "espn_athlete_id",
)  # fmt: skip


def table(careers: pl.DataFrame) -> pl.DataFrame:
    """The released columns. The id is called ``career_id``: other releases have a ``person_id`` with other values."""
    return (
        careers.rename({"person_id": "career_id", "ht_inches": "height", "gp": "games"})
        .with_columns(pl.col("class").replace("---", None))
        .select(COLUMNS)
        .sort("career_id", "season", "player_id")
    )


def build(league: str) -> pl.DataFrame:
    """Link every published roster of ``league`` (``mbb`` or ``wbb``)."""
    package = importlib.import_module(f"sportsdataverse.{league}")
    mens = importlib.import_module("sportsdataverse.mbb")
    seasons = list(SEASONS)
    return table(
        mens.link_player_careers(
            getattr(package, f"load_ncaa_{league}_team_rosters")(seasons),
            getattr(package, f"load_{league}_player_aliases")(),
            mens.ncaa_espn_school_seasons(league),
            getattr(package, f"load_{league}_player_crosswalk")(seasons),
            league=league,
        )
    )
