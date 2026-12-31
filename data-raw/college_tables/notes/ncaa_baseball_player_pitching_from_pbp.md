**NCAA college baseball: pitching lines added up from the plays. These are not official statistics.**

The stats.ncaa.org box pages for 2013 and 2015-2023 list each game's pitchers but no numbers. This release rebuilds each pitcher's line from the play-by-play for those ten seasons. 2014 and 2024 on have official lines in [`ncaa_baseball_player_stats`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/ncaa_baseball_player_stats), and the hitters' lines are in [`ncaa_baseball_player_batting_from_pbp`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/ncaa_baseball_player_batting_from_pbp).

**There are no runs or earned runs, so no ERA.** Charging a run to the right pitcher needs the runners he inherited.

One row per pitcher and game with a play against him, about 444,000 rows.

| Column | What it is |
|---|---|
| `contest_id`, `game_date`, `team`, `team_id`, `player_id`, `number`, `name`, `position`, `season` | the game and the player, as in `ncaa_baseball_player_stats` |
| `app_order` | order of appearance for his team; 1 is the starter |
| `ip`, `outs` | innings as box scores write them (5.2 is five and two thirds), and the same in outs |
| `bf`, `h`, `hr_a`, `bb`, `so`, `hb`, `wp` | batters faced, hits, home runs, walks (intentional ones included), strikeouts, hit batters, wild pitches |
| `changes_unmatched` | his team's pitching changes in the game that name nobody on its list. 0 on more than 99% of rows; above 0 the line may be a teammate's |

**How good is it?**

- **Against official lines.** Built the same way for 2014, 2024, 2025 and 2026, outs, hits, walks and strikeouts are all exact on 99.71%, 99.81%, 99.79% and 98.97% of lines. The name matching was tuned on these seasons.
- **In the ten seasons here.** Hits allowed equal the NCAA's own [situational splits](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/ncaa_baseball_situational_stats) on 99.96% to 100% of the lines that could be compared (91% to 99.9% of lines). The splits come from the same plays, so this checks who was pitching, not whether a play is missing.

**Before you use it**

- **Season totals are too low in 2013, 2015 and 2016.** Plays exist for only 30%, 25% and 42% of those games. 2017 has 91%, 2019 has 98%, and the other seasons have all of them.
- `team_id` is empty on a few hundred rows (2019 on), as it is in `ncaa_baseball_player_stats`.

| Format | Name pattern |
|---|---|
| `parquet`, `rds`, `csv.gz` | `ncaa_baseball_player_pitching_from_pbp_{season}` |

Built by [`data-raw/college_tables`](https://github.com/sportsdataverse/sportsdataverse-data/tree/main/data-raw/college_tables) from [`ncaa_baseball_pbp`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/ncaa_baseball_pbp).
