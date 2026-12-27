"""The ESPN basketball seasons whose play-by-play was published with an unsigned `game_spread`.

Others have no betting lines, or were built after the fix. Standard library only: `plan.py` runs without an install.
"""

SEASONS = {
    "nba": tuple(range(2013, 2027)),
    "wnba": tuple(range(2020, 2023)),
    "mbb": (*range(2013, 2024), 2026),
    "wbb": (2021, 2022, 2023, 2026),
}
