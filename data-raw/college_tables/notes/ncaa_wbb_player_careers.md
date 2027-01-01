**NCAA women's basketball (stats.ncaa.org)**: one id per player across seasons and schools. stats.ncaa.org gives a player a new id every season; `career_id` stays the same, also after a transfer.

**18 seasons** (2010 to 2027), about 88,600 rows and 31,000 players, in one file as `parquet`, `csv.gz` and `rds`. One row per season and roster `player_id`: one per player and season, except the 19 times below.

> **Season key.** season = the ENDING year of the season (2025 = 2024-25). 2027 is a snapshot of the rosters at the turn of the year.

> **`career_id` can change.** It is a letter and the player id of the career's first season. When the links are built again with new seasons or better evidence, two careers can become one, or one can become two. Join with the file you have, and don't store the id as permanent.

> **It is not `person_id`.** `ncaa_wbb_blended_rating` and other releases have a `person_id` with other values. Join through `season` and `player_id` instead.

| Column | Meaning |
|---|---|
| `season` | ending year |
| `career_id` | one id per player across seasons and schools |
| `player_id` | stats.ncaa.org player id, new every season. Together with `season` it joins to the other `ncaa_wbb_*` releases |
| `player` | name on that season's roster |
| `team_id`, `team` | stats.ncaa.org team; the id is new every season |
| `ncaa_org_id` | the school's lasting id |
| `class` | Fr., So., Jr. or Sr.; empty when the roster has none |
| `height` | inches |
| `games` | games played on that roster |
| `espn_athlete_id` | ESPN id; empty for about 13% of rows, mostly before 2014 |

19 times a school lists the same player twice in one season, under two player ids. Both rows are kept, with the same `career_id`.

## How players are linked

By the same ESPN id and name; the same name at the same school; the same ESPN id under a new name; the same name with the same hometown or high school (2022 on); the same name with the same id in the published player crosswalk; a name that only two careers ever have, when height and class fit; and a respelling. A link is refused when the class starts over and the height, hometown or ids differ too.

Checked with hometowns and high schools kept out of the linking: from 2022 on both differ on 0.11% of the links, and most of those are one person who listed another town.

## Limits

- Before 2014 ESPN lists only about half of the players. Those careers rest on names at one school, and players who transferred in 2011 to 2013 are the likeliest to be split in two. A player who changed her surname and has no ESPN id stays two careers.
- Hometowns start in 2022, so earlier links rest on names, schools, ids, height and class.
- Players who appear in box scores without a roster row aren't here. In 2010 that is about 16% of minutes, in later seasons 1% to 4%.
- The pairs that could be one person but lack the evidence stay apart.

```
https://github.com/sportsdataverse/sportsdataverse-data/releases/download/ncaa_wbb_player_careers/ncaa_wbb_player_careers.parquet
```

Built by [`data-raw/college_tables`](https://github.com/sportsdataverse/sportsdataverse-data/tree/main/data-raw/college_tables) with `link_player_careers()` in `sportsdataverse-py`, from the published `ncaa_wbb_team_rosters`, player aliases and player crosswalk.
