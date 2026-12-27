# The season type column in the NBA and WNBA Stats coaches and rosters

`season_type` holds the team's id in every season published before the builders left it empty
([hoopR-nba-stats-data #99](https://github.com/sportsdataverse/hoopR-nba-stats-data/pull/99),
[wehoop-wnba-stats-data #56](https://github.com/sportsdataverse/wehoop-wnba-stats-data/pull/56)). A coach or a player on
a roster belongs to the whole season, so there is no value to put there.

| Release | Seasons to blank |
|:--|:--|
| `nba_stats_coaches`, `nba_stats_rosters` | 1997 to 2026 |
| `wnba_stats_coaches` | 1997 to 2018, 2020 to 2026 (the release has no 2019) |
| `wnba_stats_rosters` | 1997 to 2026 |

`fix_season_type.py` empties that one column in the 357 files, 119 seasons in three formats:

- **parquet:** every other column is compared with the released file after the new one is read back.
- **csv:** the script first writes the released rows and must get the released bytes. Then it writes the new ones.
- **rds:** the column is replaced inside the released file. Every other byte stays.

It stops if a row's `season_type` is anything but the team's id. A file that is blank already is left alone, and the
season's others are still corrected.

Run it from [the workflow](../../.github/workflows/stats-season-type.yml). It is a dry run unless `dry_run` is unticked.
Nothing is uploaded until all four releases have been built, and a season is skipped, and named in the log, if one of
its files was replaced after the build. The new files are kept with the run for 14 days: if an upload breaks off, re-run
the failed job and it goes on from them, even when the release has lost a file.

The builders' repositories hold the same parquet files. Put the corrected ones there too, or a rebuild from the saved
files brings the ids back.

To undo it, copy `team_id` into `season_type` as text.
