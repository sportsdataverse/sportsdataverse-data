"""Write head_coaches.csv.gz: the head coaches of every finished Division I basketball season.

    python head_coaches.py PATH_TO_COACHING_STAFFS_DATA/data

The coaching repository works out who coached each game (it is private, because other files in it are not ours to
share). This keeps one row per coach and spell in a team-season, and leaves out the season in progress.

In twelve team-seasons the games can't be placed one by one: two people shared the job, or nobody says which games a
stand-in took. Those rows are the coaches' official season records from stats.ncaa.org instead, without dates.
"""

from __future__ import annotations

import gzip
import sys
from pathlib import Path

import polars as pl

LAST = 2026
KEEP = ("season", "team_id", "team", "coach_id", "coach_name", "stint_order", "is_interim", "basis", "start_date")
KEEP += ("end_date", "games", "wins", "losses", "first_game_id", "last_game_id")
#: (league, season, ESPN team id) -> why the games can't be placed
BY_RECORD = {
    ("mbb", 2018, 2029): "unresolved",
    ("mbb", 2026, 2627): "unresolved",
    ("wbb", 2025, 2325): "unresolved",
    **{("wbb", season, 2466): "co_head" for season in range(2013, 2017)},
    **{("wbb", season, 2348): "co_head" for season in range(2017, 2022)},
}
#: stats.ncaa.org prints Southern's interim coach of 2017-18 as Scott Morris.
NAMES = {"1953635": "Morris Scott"}


def by_record(data: Path) -> pl.DataFrame:
    """The coaches of the team-seasons in ``BY_RECORD``, each with the official record of that season."""
    cards = pl.read_parquet(data / "college" / "ncaa_coach_cards.parquet")
    rows = []
    for (league, season, team_id), basis in BY_RECORD.items():
        games = pl.read_parquet(data / league / "team_game_head_coach.parquet").filter(season=season, team_id=team_id)
        played = games["game_id"].n_unique()
        known = 0
        for card in (
            cards.filter(league=league, season=season, team_id=team_id).sort("card_order").iter_rows(named=True)
        ):
            wins, losses = card["season_wins"], card["season_losses"]
            if wins is None:
                # La Salle women, 2024-25: Chris Day ran the one game Mountain MacGillivray's record leaves out, a win
                wins, losses = played - known, 0
                assert (team_id, wins) == (2325, 1)
            known += wins + losses
            rows.append(
                {
                    "league": league,
                    "season": season,
                    "team_id": team_id,
                    "team": card["team"],
                    "coach_id": str(card["ncaa_coach_id"]),
                    "coach_name": card["coach_name"],
                    "stint_order": card["card_order"],
                    "basis": basis,
                    "games": wins + losses,
                    "wins": wins,
                    "losses": losses,
                }
            )
    return pl.DataFrame(rows)


if __name__ == "__main__":
    data = Path(sys.argv[1])
    spells = pl.concat(
        pl.read_parquet(data / league / "head_coach_stints.parquet")
        .filter(pl.col("season") <= LAST)
        .select(pl.lit(league).alias("league"), *KEEP)
        for league in ("mbb", "wbb")
    )
    # what is known about who was an interim is kept
    records = by_record(data).join(
        spells.select("league", "season", "team_id", "coach_id", "is_interim").unique(),
        on=["league", "season", "team_id", "coach_id"],
        how="left",
    )
    spells = spells.join(records, on=["league", "season", "team_id"], how="anti")
    names = spells.unique(["league", "team_id"], keep="last").select("league", "team_id", pl.col("team").alias("name"))
    records = records.join(names, on=["league", "team_id"], how="left").with_columns(team="name").drop("name")
    out = (
        pl.concat([spells, records], how="diagonal")
        .with_columns(coach_name=pl.col("coach_id").replace_strict(NAMES, default=pl.col("coach_name")))
        .sort("league", "season", "team_id", "stint_order")
    )
    here = Path(__file__).resolve().parent
    (here / "head_coaches.csv.gz").write_bytes(gzip.compress(out.write_csv().encode(), mtime=0))
    print(out.group_by("league").len().rows(), records.height, "rows by official record")
