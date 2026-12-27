# College basketball tables, and two corrections

Builds, checks and publishes six releases, once, by hand (`.github/workflows/college-tables.yml`):

| Release | What it is | Built from |
|---|---|---|
| `mbb_adjusted_breakdowns`, `wbb_adjusted_breakdowns` | opponent-adjusted shooting, rebounding and three-point share by team and season | the published ESPN schedules and team boxes, by `sportsdataverse.mbb.mbb_adjusted_breakdowns` at the commit in `requirements.txt` |
| `mbb_head_coaches`, `wbb_head_coaches` | head coaches by season | `head_coaches.csv.gz` |
| `mbb_assistant_coaches`, `wbb_assistant_coaches` | assistant coaches by season | `assistant_coaches.csv.gz` |

The same script makes two corrections to releases that already exist:

- `nhl_player_impact_constants.json` on `nhl_xg_models`. The public file stopped the ratings' penalty at 5,000; at five on five the best value is 40,000. Only this file and the manifest that holds its hash are replaced.
- a credit on `nba_stats_coaches`: its 1999-2000 file comes from Wikipedia. The file itself is built in `hoopR-nba-stats-data`.

## Running it

1. Run the workflow with `publish_run` empty. It builds and checks one set and keeps the files for 14 days. Nothing is uploaded.
2. Look at the files, then run it again with that run's id as `publish_run`. It checks the files again, uploads them to a draft, compares every file with the hash GitHub reports, and only then makes the release public. A run that stopped halfway can be run again. A release that is already public is refused.

## The two coach files

`head_coaches.csv.gz` is written by `head_coaches.py` from a private repository that works out who coached every game. `assistant_coaches.csv.gz` is written by `assistants.py` from Wikipedia's public database dump, over one connection, in about 25 minutes. Both hold finished seasons only.

**`assistant_coaches.csv.gz` and `head_coaches.csv.gz` are under [CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/)**, because they hold text and facts read from [Wikipedia](https://en.wikipedia.org/). Credit Wikipedia, and keep the license on anything built from them. Don't merge them into the CC BY 4.0 tables.

## To add a season

- Rates: raise `LAST` in `publish.py` once the season is over.
- Coaches: raise `LAST` in `publish.py`, `head_coaches.py` and `assistants.py`, and `DUMP` in `assistants.py` to a dump made after the season. Wikipedia keeps about six months of dumps.
- `publish` refuses an existing release on purpose. Replacing one needs the owner's yes, a backup of the old files and a change here.
