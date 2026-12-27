# Missing ESPN game ids in the NCAA basketball files

`espn_game_id` was empty for 606 games of 2010 to 2026 that ESPN has, 339 of them in the women's 2025 season. The
crosswalk from stats.ncaa.org contests to ESPN games could not match them: many women's 2025 games were added to ESPN's
schedule after that season's crosswalk was last built, and elsewhere the two sites disagree about the date or a team's
id. sportsdataverse-py finds them since
[#2149](https://github.com/sportsdataverse/sportsdataverse-py/pull/2149); this directory fills them into the files that
were already out.

`games.csv` lists the games with the id each one gets and how it was matched. Each has the same final score at ESPN.
`fix_ids.py` writes the ids into the released `ncaa_{mbb,wbb}_pbp`, `_possessions`, `_player_box`, `_team_box` and
`_shots` (2019 on), one season at a time. No other column and no other game changes, and the script stops if one does.
The `.rds` keeps every byte except that column.

`manifest.json` holds the sha256 of each file before and after. The files behind it were compared with the released
ones column by column, and the `.rds` and `.csv.gz` with the parquet. A file is uploaded only when the script rebuilds
the same bytes and the release still holds the file that was checked.

Run it from [the workflow](../../.github/workflows/ncaa-espn-game-ids.yml). It is a dry run unless `dry_run` is
unticked. Nothing is uploaded until every season asked for has been rebuilt to the checked bytes. The filled files are
kept with the run for 14 days: if an upload breaks off, re-run the failed job and it goes on from them, even when the
release has lost the file. The files they replaced are kept for 90 days. A season that already has the ids is left alone.

Still without an id: 131 games of 2010 to 2026, most of which ESPN's schedule files don't list, and the women's 2010
season, which has no crosswalk. The 2027 files are rebuilt daily and take their ids from the crosswalk itself.
