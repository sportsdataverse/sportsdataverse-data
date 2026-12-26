# Swapped scores in the NCAA basketball files

stats.ncaa.org writes the Score cell home first on some pages, nearly all of them neutral-site games. Everything
published from those pages before December 26, 2026 had `home_score` and `away_score` the wrong way round: 1,196 of the
199,209 games in `ncaa_{mbb,wbb}_pbp`, `ncaa_{mbb,wbb}_schedule` and `ncaa_{mbb,wbb}_possessions`, 2010 to 2027. In
1,106 of them every row is swapped, in 74 only the made shots and in 16 only the other rows. The parser reads such pages correctly since
[sportsdataverse-py #2089](https://github.com/sportsdataverse/sportsdataverse-py/pull/2089); this directory corrects
the files that were already out.

`fix_scores.py` runs the parser's own function on the released files, one season at a time. It changes:

| File | Columns | Rows |
|:--|:--|:--|
| play-by-play | `home_score`, `away_score` | the swapped rows of the 1,196 games |
| play-by-play | `home_running_score`, `away_running_score`, `score_rebuilt_flag` | the rows of those games where they were read off the swapped score |
| schedule | `home_score`, `away_score` | those games, where the final score was affected |
| possessions | `home_score`, `away_score` | those games: a possession has the score of its first play-by-play row |

Nothing else moves, and the script stops if it does. The `.rds` keeps every byte except the corrected columns.

`manifest.json` holds the sha256 of each file before and after. The files behind it were compared with the released
ones column by column and row by row, and the `.rds` and `.csv.gz` with the parquet. A file is uploaded only when the
script rebuilds the same bytes and the release still holds the file that was checked.

Run it from [the workflow](../../.github/workflows/ncaa-swapped-scores.yml). It is a dry run unless `dry_run` is
unticked. Nothing is uploaded until every season asked for has been rebuilt to the checked bytes. The corrected files are
kept with the run for 14 days: if an upload breaks off, re-run the failed job and it goes on from them, even when the
release has lost the file. A season that is already corrected is left alone.

Not corrected here: `ncaa_{mbb,wbb}_matchup_stints`, which start and end each stint with the same scores.
Ratings are not affected, because they count points from the plays.
