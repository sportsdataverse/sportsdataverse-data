# The spread's sign in the ESPN basketball play-by-play

`game_spread` is the home team's line: -5.5 when the home team is favored by 5.5, 5.5 when the visitors are. It always
equals `-home_team_spread`. The seasons below were published before sportsdataverse-py wrote it that way
([#1675](https://github.com/sportsdataverse/sportsdataverse-py/pull/1675)), and had a positive number for both teams.

| Release | Seasons without the sign | Games to change, counted December 26, 2026 |
|:--|:--|--:|
| `espn_nba_pbp` | 2013 to 2026 | 11,576 |
| `espn_mens_college_basketball_pbp` | 2013 to 2023, 2026 | 35,936 |
| `espn_womens_college_basketball_pbp` | 2021 to 2023, 2026 | 1,260 |
| `espn_wnba_pbp` | 2020 to 2022 | 338 |

Seasons that are not listed have no betting lines, or have the sign already.

`fix_sign.py` changes that one column, one season at a time, in every format the season is published in:

- **parquet:** every other column is compared with the released file, and the new file is read back.
- **csv, csv.gz:** the script first writes the released plays and must get the released bytes. Then it writes the new ones.
- **rds:** the column is replaced inside the released file. Every other byte stays.

It stops if another column moves, if a line changes size, appears or disappears, or if a season has the sign on some
games only. Rebuilding 3,520 games from ESPN's saved files, 80 from each of 44 seasons, gave the same four line columns.

Run it from [the workflow](../../.github/workflows/espn-spread-sign.yml). It is a dry run unless `dry_run` is unticked.
Nothing is uploaded until every season asked for has been built, and a season is skipped if any of its files was
replaced after the build. The new files are kept with the run for 14 days: if an upload breaks off, re-run the failed
job and it goes on from them, even when the release has lost the file. A season that has the sign is left alone.

To undo it, take the absolute value of `game_spread`: no released value was negative before.
