"""The games to correct and the releases their files are on. See README.md."""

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

#: league -> (the start of its release tags, the R package that loads them)
LEAGUES = {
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


def tag_of(league: str, table: str) -> str:
    return f"{LEAGUES[league][0]}_{TABLES[table][0]}"


def loader_of(league: str, table: str) -> str:
    """What the release's package_function file names, as published."""
    return f"{LEAGUES[league][1]}::load_{league}_{table}()"
