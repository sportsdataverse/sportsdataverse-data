**NCAA women's basketball (stats.ncaa.org)**: one blended player rating per season. It starts from each player's box score numbers, past seasons and team, then updates that with what happened on the scoreboard while the player was on the floor.

**15 seasons** (2013 to 2027), one row per player and season, as `parquet`, `csv.gz` and `rds`.

> **Season key.** season = the ENDING year of the season (2025 = 2024-25).

> **2027 is a snapshot** of games through {through}. Nothing refreshes it by itself yet.

## Reading the numbers

- `rating` is points per 100 possessions against an average Division I player, and is `offense` plus `defense`. Higher is better in all three, defense included.
- Players with fewer than 1,000 possessions (both ends of the floor) are listed with `has_rating = false` and empty ratings. Empty means not rated, not average.
- `low_80` and `high_80` are empty in every file here. The range is about where a rating will stand at the end of the season in progress, and is filled only from February 1 to the end of March.
- Each season is rated on its own games and earlier seasons only.

| Column | Meaning |
|---|---|
| `season` | ending year |
| `person_id` | one id per person across seasons |
| `player_id` | stats.ncaa.org player id, new every season; empty when the player has no roster entry |
| `player`, `class`, `position` | from the roster |
| `team_id`, `team` | stats.ncaa.org team |
| `minutes` | minutes played |
| `off_poss`, `def_poss` | possessions on offense and defense |
| `has_rating` | whether the player has enough possessions |
| `offense`, `defense`, `rating` | the ratings |
| `low_80`, `high_80` | the 80% range described above |
| `team_rating` | the team's own rating, on the same scale |

## How it was tested

The pass rule was written before anything was fitted. The rating was fitted on 2012 to 2022 and scored once on 2023 to 2026. Change in squared error per possession, where lower is better:

- Against a box score rating alone: -3.18 (95% range -3.98 to -2.34), better in all 4 seasons.
- Against an on-court rating alone: -11.09, better in all 4 (-10.41 against a version tuned for the women's game).
- Agreement with the player's rating the next season: 0.715 against 0.702 (box score only) and 0.670 (on-court only).

Limits: the box score rating it was compared with does not know minutes played; the on-court update adds little by itself (about 0.15); its average miss on a game's margin is no better than the box score rating's; and parts of 2023 to 2025 had been seen in an earlier study. Every player on the floor is known for every possession in 75% of 2013 games and 64% to 76% of games from 2014 to 2019, rising to 92% in 2026 (87% in 2027 so far).

## Files

```
https://github.com/sportsdataverse/sportsdataverse-data/releases/download/ncaa_wbb_blended_rating/ncaa_wbb_blended_rating_2026.parquet
```

Built by [`tools/models/cbb_blended_rating`](https://github.com/sportsdataverse/sportsdataverse-py/tree/main/tools/models/cbb_blended_rating) in `sportsdataverse-py`, from the `ncaa_wbb_possessions`, `ncaa_wbb_player_box`, `ncaa_wbb_team_rosters` and `ncaa_wbb_schedule` releases. The settings and the full test result are in that folder.

[`ncaa_wbb_rapm`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/ncaa_wbb_rapm) is a different, on-court only rating. Don't mix the two in one ranking.
