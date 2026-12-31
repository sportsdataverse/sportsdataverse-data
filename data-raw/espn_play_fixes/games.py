"""The games to correct and the releases their files are on. See README.md."""

import json
import sys
from pathlib import Path

#: 14 games with plays logged under a team that isn't in the game
WRONG_TEAM = {
    ("wnba", 2003): [230628004],
    ("mbb", 2006): [253510006, 260692440],
    ("mbb", 2012): [313342565, 313562174],
    ("mbb", 2013): [330192309, 330232649, 330262006, 330300189],
    ("wbb", 2013): [323242509, 323290222, 323440077, 330140294, 330650526],
}
#: 13 games in which the free throws of a technical foul, 27 of them made, count as second-chance points
TECHNICAL = {
    ("mbb", 2008): [280040302, 280090163, 280330261, 280412084, 280470204, 280742415],
    ("mbb", 2009): [283240077, 283482132, 290332504, 290590156],
    ("wbb", 2008): [280620258, 280730245],
    ("wbb", 2009): [290170041],
}
GAMES = WRONG_TEAM | TECHNICAL

#: plan -> (its values, its row counts, the sha256 of its values). `games` is the 27 games above. `free_throws` is every
#: other game with a technical foul's free throws among the second-chance points.
PLANS = {
    "games": (
        "cells.parquet",
        "rows.json",
        "a971b6c3338292088deb05efdf38303f5a910b23bffc103e5b0162f30c77ee7d",
    ),
    "free_throws": (
        "free_throws.parquet",
        "free_throw_rows.json",
        "393e4b321a1d6baa59635c56474737296909d7541639f98a1b41fdcd64554331",
    ),
}

#: league -> (the start of its release tags, the R package that loads them)
LEAGUES = {
    "nba": ("espn_nba", "hoopR"),
    "wnba": ("espn_wnba", "wehoop"),
    "mbb": ("espn_mens_college_basketball", "hoopR"),
    "wbb": ("espn_womens_college_basketball", "wehoop"),
}
#: table -> (the end of its release tag, the start of its file names, the columns that say which row it is).
#: The plays come last, because the other tables are made from them.
TABLES = {
    "player_box": ("player_boxscores", "player_box", ("team_id", "athlete_id")),
    "team_box": ("team_boxscores", "team_box", ("team_id",)),
    "shots": ("shots", "shots", ("clock_display_value", "type_id", "athlete_id_1")),
    "pbp": ("pbp", "play_by_play", ("id",)),
}


def seasons(plan: str, league: str = "all") -> list[tuple[str, int]]:
    """The seasons a plan corrects, from its row counts."""
    keys = json.loads(Path(__file__).with_name(PLANS[plan][1]).read_text())
    found = sorted({(k.split("/")[0], int(k.split("/")[1])) for k in keys})
    return [s for s in found if league in ("all", s[0])]


def tag_of(league: str, table: str) -> str:
    return f"{LEAGUES[league][0]}_{TABLES[table][0]}"


def loader_of(league: str, table: str) -> str:
    """What the release's package_function file names, as published."""
    return f"{LEAGUES[league][1]}::load_{league}_{table}()"


if __name__ == "__main__":  # the workflow's plan step: PLAN LEAGUE
    if sys.argv[1:] == ["free_throws", "all"]:
        sys.exit("free_throws takes one league a run: all 75 seasons would pass the 1,000 GitHub requests of one hour")
    found = seasons(*sys.argv[1:])
    if not found:
        sys.exit("this plan has no season of that league")
    print("runs=" + json.dumps([{"league": a, "season": b} for a, b in found]))
    print("leagues=" + json.dumps(sorted({a for a, _ in found})))
