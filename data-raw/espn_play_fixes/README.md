# Two faults in 27 ESPN basketball games

[sportsdataverse-py #2081](https://github.com/sportsdataverse/sportsdataverse-py/pull/2081) reads these games
correctly. The released files were built before it. `games.py` lists the games.

- **Wrong team, 14 games** (men 2006, 2012 and 2013, women 2013, WNBA 2003). ESPN logged a player, or a whole club, under
  a team that isn't in the game. Those plays counted for neither club. Now each goes to the club it belongs to, and
  the score, the possessions and the win probability follow. 11 of the 14 games end on the official score, up from 4.
  253510006 and 260692440 come within four points of it, and ESPN's log of 313342565 is incomplete.
- **Technical fouls, 13 games** (men 2008 and 2009, women 2008 and 2009). 27 made free throws of a technical foul counted as
  second-chance points.

| Files | Columns that change |
|:--|:--|
| plays | the team, the score, the possession and second-chance columns, win probability |
| shots | `team_id`, and the team's name where it was the other club's |
| team boxes, player boxes | the second-chance columns (`sc_*`, `opp_sc_*`) |

`cells.parquet` holds every value: the table, the game, the row's place in the game, the column, and the value before and
after, as JSON. Both sides are builds of the same saved ESPN pages, by sportsdataverse-py 83f1bcbc and by d105cc57
(#2081). A value listed as the same before and after only says which row it is.

`fix_plays.py` writes the new values into the released files:

- It stops if a listed cell holds anything but the value before (numbers with decimals to six places), and leaves a
  table alone that holds every new value.
- **parquet:** exactly the listed cells may differ from the released file.
- **csv:** the released rows, written again, must give the released bytes. Then the new ones are written.
- **rds:** every column in the released file must be what the parquet gives. Changed columns are replaced, and every other
  byte stays.

Run it from [the workflow](../../.github/workflows/espn-play-fixes.yml). It is a dry run unless `dry_run` is unticked. It
works only on files built with 83f1bcbc or a later version without #2081, so on any older file it stops. Nothing is
uploaded until all nine seasons have been built. A season is skipped if one of its files was replaced after the build. The new
files, and the parquet files they replace, are kept with the run for 90 days: if an upload breaks off, re-run the
failed job and it goes on from them.
