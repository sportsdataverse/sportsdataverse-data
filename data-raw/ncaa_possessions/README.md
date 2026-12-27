# Possession counts in the NCAA basketball files

The released possessions of 2010 to 2026 end at every made free throw that no other free throw or defensive rebound
follows directly. A substitution or a timeout between two free throws therefore splits a possession the shooting team
keeps. Since [#1988](https://github.com/sportsdataverse/sportsdataverse-py/pull/1988) sportsdataverse-py ends the
possession at the last throw of the trip. That lowers a season's count by 0.1% to 0.6%, and changes up to 44% of its
games by a possession or two.

`recount.py` applies that rule to the released plays, one season at a time, and no page is read again:

- **`ncaa_{mbb,wbb}_pbp`**: `poss_num`, `poss_team` and its two team ids, `poss_length`, `is_transition`, and the
  columns read off a possession (`possession_start_type`, `is_ato`, `seconds_into_possession`, `is_putback`,
  `is_foul_to_give`, `is_intentional_foul`). `is_putback` also takes in
  [#2034](https://github.com/sportsdataverse/sportsdataverse-py/pull/2034): a player's rebound, with no foul or held
  ball between it and the shot.
- **`ncaa_{mbb,wbb}_possessions`**: the table made again from those plays.
- **`ncaa_{mbb,wbb}_matchup_stints`**: `n_possessions` only. The stints come from an earlier reading of the pages, so
  each one is first found among the released plays by its clock, its number of events and its old count. In a few games
  only the clock fits. A game where that fails too keeps its counts, and the log names it.
- Eight own goals that followed a turnover were read as turnovers. Their description says what they were, so
  `event_type` and the flags read off it are corrected in those eight games.
- The stats.ncaa.org and ESPN team ids of 17 team seasons that
  [#2148](https://github.com/sportsdataverse/sportsdataverse-py/pull/2148) added are filled in, in these files, in
  `_team_box` and `_player_box`, and (`teams` in place of a season) in the released `ncaa_espn_team_crosswalk` list.

Before it writes anything the script counts with the old rule. It stops unless that gives the released numbers for every
play and every possession, so a season can't be recounted twice. It also stops if any other column changes. A game
released without `is_transition` keeps it empty.

Run it from [the workflow](../../.github/workflows/ncaa-possessions.yml). It is a dry run unless `dry_run` is unticked.
Nothing is uploaded until every season asked for has been recounted, and each file only while the release still holds
the one it was built from. The new files are kept with the run for 14 days: if an upload breaks off, re-run the failed
job and it goes on from them, even when the release has lost the file. The parquet files they replaced are kept for 90
days.

Publish only while no other by-hand correction of these releases runs (NCAA swapped scores, NCAA ESPN game ids). A file
that another job replaces halfway through a season is left alone, and the season's other files then have to be put back
from the kept copies before it can be built again.

The 2027 files are rebuilt daily from their pages and are not touched here. The lineups, box score numbers, shots and
schedules don't depend on the count.
