# Derived basketball tables

Builds four kinds of basketball table that sportsdataverse-py computes from published releases, checks them and
uploads them to 14 releases, one csv, rds and parquet file per season (`<table>_<season>`).

| Table | Releases | One row per | Built from |
|:--|:--|:--|:--|
| `official_seasons` | `espn_{nba,wnba,mens_college_basketball,womens_college_basketball}_official_seasons` | official and season | ESPN officials, schedules, team boxes, play-by-play |
| `game_team_splits` | same prefixes, `_game_team_splits` | team and game | ESPN play-by-play, team boxes |
| `game_player_splits` | same prefixes, `_game_player_splits` | player and game | ESPN play-by-play, player boxes |
| `shot_lineups` | `nba_shot_lineups`, `wnba_shot_lineups` | field-goal attempt | league shot charts and possessions |

Seasons are named by the year they end (the WNBA's by its calendar year). The matching loaders are
`load_{nba,wnba,mbb,wbb}_<table>()` in sportsdataverse-py, hoopR and wehoop.

## Which seasons

The first seasons, and the limits in `checks.py` that hold them there, come from measuring every season's real files (December 2026).

| Table | NBA | WNBA | Men's college | Women's college | The limit |
|:--|:--|:--|:--|:--|:--|
| `official_seasons` | 2000 | 2013 | 2005, without 2009 and 2010 | 2020 | 90% of games name their officials, 85% have fouls |
| `game_*_splits` | 2007, without 2016 | 2007 | 2011 | 2012, without 2015 | 95% of team-games reach the final score, 95% of player-games have the box score's points |
| `shot_lineups` | 1997 | 1997 | | | 99% of the matchable shots have all ten players |

ESPN lists a few bench players without an id. `game_player_splits` leaves out those with nothing recorded.

How often the plays agree with the final score (teams) and the box score's points (players). College is a sample of 500 games a season:

| League | Published seasons, lowest to highest | Left out |
|:--|:--|:--|
| NBA | teams 99.2 to 100%, players 97.5 to 100% | 2002-2006: teams 79 to 89%. 2016: players 90.6%, ESPN's plays lack about one basket per team-game |
| WNBA | teams 97.5 to 100%, players 98.5 to 100% | 2003-2006: teams 78 to 88% |
| Men's college | teams 95.2 to 100%, players 96.9 to 99.6% | 2006, 2009, 2010: teams 88 to 94%. 2007: players 94.7%. 2008 passes but stands alone |
| Women's college | teams 96.4 to 100%, players 97.5 to 99.7% | 2004-2011: teams 72 to 95%, one season at 95.2%. 2015: players 94.4% |

ESPN has plays for part of the college games only: 60 to 67% of the men's from 2011 to 2013 and 85% or more since;
26 to 34% of the women's until 2019 and 91% or more since. A game without plays has no row.

ESPN gives the NBA's and the men's college officials no id, and many WNBA officials two or three, so match an
official's seasons on `official_name`.

## The daily refresh

`.github/workflows/basketball-derived.yml` runs at 16:40 UTC, one job per table and league, current season only.
A season younger than 30 games is left alone. A season's files are replaced only when:

1. the new table passes `checks.py`: the shares above, no repeated key, no more than 0.5% of games that failed;
2. it lost no more than 1% of the published rows or games, no column, and no column's type;
3. something changed.

The daily run never creates a release, so a table's first publish is always started by hand.

## By hand

Dispatch the workflow (a dry run by default), or build locally:

```sh
uv run --no-project --python 3.13 --with-requirements data-raw/basketball_derived/requirements.txt \
  python data-raw/basketball_derived/publish.py game_splits wnba --seasons 2025     # builds and checks, uploads nothing
uv run --no-project --python 3.13 --with-requirements data-raw/basketball_derived/requirements.txt \
  python -m unittest discover -s data-raw/basketball_derived                         # needs network
```

`--seasons` takes years, ranges (`2020-2023`) or `all`. If a published game was really withdrawn, use `allow_drops`.
