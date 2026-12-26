# Swapped scores in the NCAA basketball files

stats.ncaa.org writes the Score cell home first on some pages, nearly all of them neutral-site games. Everything
published from those pages before December 26, 2026 had `home_score` and `away_score` the wrong way round: 1,196 of the
199,209 games in `ncaa_{mbb,wbb}_pbp`, `_schedule`, `_possessions` and `_matchup_stints`, 2010 to 2027. In 1,106 of
them every row is swapped, in 74 only the made shots and in 16 only the other rows. The parser reads such pages
correctly since [sportsdataverse-py #2089](https://github.com/sportsdataverse/sportsdataverse-py/pull/2089); this
directory corrects the files that were already out.

`fix_scores.py` runs the parser's own function on the released files, one season at a time. `fix_stints.py` then puts
each stint's scores in the order the corrected play-by-play has at the second the stint ends. They change:

| File | Columns | Rows |
|:--|:--|:--|
| play-by-play | `home_score`, `away_score` | the swapped rows of the 1,196 games |
| play-by-play | `home_running_score`, `away_running_score`, `score_rebuilt_flag` | the rows of those games where they were read off the swapped score |
| schedule | `home_score`, `away_score` | those games, where the final score was affected |
| possessions | `home_score`, `away_score` | those games: a possession has the score of its first play-by-play row |
| matchup stints | `start_`/`end_home_score`, `start_`/`end_away_score`, `home_pts`, `away_pts` | those games |

Nothing else moves, and the scripts stop if it does. The `.rds` keeps every byte except the corrected columns.

`manifest.json` holds the sha256 of each file before and after. The files behind it were compared with the released
ones column by column and row by row, and the `.rds` and `.csv.gz` with the parquet. A file is uploaded only when the
script rebuilds the same bytes and the release still holds the file that was checked.

Run it from [the workflow](../../.github/workflows/ncaa-swapped-scores.yml). It is a dry run unless `dry_run` is
unticked. Nothing is uploaded until every season asked for has been rebuilt to the checked bytes. The corrected files are
kept with the run for 14 days: if an upload breaks off, re-run the failed job and it goes on from them, even when the
release has lost the file. A season that is already corrected is left alone.

Four of the games have no stints. Ratings are not affected, because they count points from the plays.
