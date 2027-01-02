# College tables, and three corrections

Builds, checks and publishes eleven releases, once, by hand (`.github/workflows/college-tables.yml`):

| Release | What it is | Built from |
|---|---|---|
| `mbb_adjusted_breakdowns`, `wbb_adjusted_breakdowns` | opponent-adjusted shooting, rebounding and three-point share by team and season | the published ESPN schedules and team boxes, by `sportsdataverse.mbb.mbb_adjusted_breakdowns` at the commit in `requirements.txt` |
| `mbb_head_coaches`, `wbb_head_coaches` | head coaches by season | `head_coaches.csv.gz` |
| `mbb_assistant_coaches`, `wbb_assistant_coaches` | assistant coaches by season | `assistant_coaches.csv.gz` |
| `ncaa_baseball_player_pitching_from_pbp` | college baseball pitching lines added up from the plays, 2013 and 2015 to 2023 | the published `ncaa_baseball_pbp` and `ncaa_baseball_player_stats`, by `baseball_pitching.py` |
| `ncaa_mbb_player_careers`, `ncaa_wbb_player_careers` | one id per player across seasons and schools | the published rosters, player aliases and player crosswalk, by `player_careers.py` with the newer `sportsdataverse` in `requirements_careers.txt` |
| `mbb_recruits`, `wbb_recruits` | recruiting classes as ESPN lists them, men 2007 to 2026 and women 2008 to 2026 | ESPN's recruit records, one request per player, by `recruits.py` |

The same script makes three corrections to releases that already exist:

- `nhl_player_impact_constants.json` on `nhl_xg_models`. The public file stopped the ratings' penalty at 5,000; at five on five the best value is 40,000. Only this file and the manifest that holds its hash are replaced.
- a credit on `nba_stats_coaches`: its 1999-2000 file comes from Wikipedia. The file itself is built in `hoopR-nba-stats-data`.
- the seasons and file counts in the description of `ncaa_baseball_situational_stats`, which has 2012 to 2026.

## Running it

1. Run the workflow with `publish_run` empty. It builds and checks one set and keeps the files for 14 days. Nothing is uploaded.
2. Look at the files, then run it again with that run's id as `publish_run`. It checks the files again, uploads them to a draft, compares every file with the hash GitHub reports, and only then makes the release public. A run that stopped halfway can be run again. A release that is already public is refused.

## The recruits

A build asks ESPN for about 42,300 records, ten at a time, which takes about 12 minutes, so pull requests only run the tests. `RECRUITS_RAW=<folder>` builds from saved records (`mbb_2026.jsonl.gz`, one record per line) instead.

ESPN's own fields can't be used as they are: a grade of 40 means nobody graded the player, and those players have ranks. `recruits.py` says what is emptied. Classes still in high school, street addresses and ESPN's scouting text are left out on purpose.

## The pitching lines

The NCAA's box pages for 2013 and 2015 to 2023 list the pitchers in order of appearance and nothing else. `baseball_pitching.py` starts with the first man, moves to the next at each pitching change in the play text, and charges every play to the man on the mound. A build stops unless

- in 2014 and 2024 to 2026, which have official lines, outs, hits, walks and strikeouts are all exact on 98.9% of compared lines or more, and at least 99.5% of the official lines have one to compare. The name rules were tuned on these seasons;
- hits allowed equal the NCAA's own situational splits on 99.9% of compared lines or more in every published season, and at least 90% of lines have a split to compare. The splits were not used to write the rules. They come from the same plays, so they check who was pitching, not whether a play is missing.

Runs are left out: charging one to the right pitcher needs the runners he inherited.

## The two coach files

`head_coaches.csv.gz` is written by `head_coaches.py` from per-game coach tables that are not public. `assistant_coaches.csv.gz` is written by `assistants.py` from Wikipedia's public database dump, over one connection, in about 25 minutes. Both hold finished seasons only.

**`assistant_coaches.csv.gz` and `head_coaches.csv.gz` are under [CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/)**, because they hold text and facts read from [Wikipedia](https://en.wikipedia.org/). Credit Wikipedia, and keep the license on anything built from them. Don't merge them into the CC BY 4.0 tables.

## To add a season

- Player careers: raise `SEASONS` in `player_careers.py`. A rebuild can change a `career_id`, so say so wherever it is used.
- Recruits: raise the ends of `SEASONS` in `recruits.py` once the class is in college.
- Rates: raise `LAST` in `publish.py` once the season is over.
- Coaches: raise `LAST` in `publish.py`, `head_coaches.py` and `assistants.py`, and `DUMP` in `assistants.py` to a dump made after the season. Wikipedia keeps about six months of dumps.
- `publish` refuses an existing release on purpose. Replacing one needs the owner's yes, a backup of the old files and a change here.
