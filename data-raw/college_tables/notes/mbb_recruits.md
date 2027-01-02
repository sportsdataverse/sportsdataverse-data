**NCAA men's basketball**: high school and junior college recruits as ESPN lists them, one row per recruit.

**20 classes** (2007 to 2026), about 23,400 recruits, 13,400 of them graded, in one file as `parquet`, `csv.gz` and `rds`.

> **Season key.** season = the year the class starts college (2026 = first season 2026-27). The player's first season in the other releases, which use the ENDING year, is `season + 1`.

| Column | Meaning |
|---|---|
| `season` | class |
| `recruit_id` | ESPN's id for the player as a recruit |
| `espn_athlete_id` | ESPN's id for the player in college, the one in the ESPN box scores and rosters; from the class of 2014 on, when ESPN has it |
| `player`, `first_name`, `last_name` | name |
| `position` | position as a recruit |
| `height`, `weight` | inches and pounds |
| `high_school`, `high_school_city`, `high_school_state` | last school before college |
| `home_city`, `home_state` | hometown. Players from abroad have codes such as `CAN`, `EUR` or `AUS` |
| `junior_college` | `true` when ESPN marks a junior college player |
| `status` | Signed, Verbal or Undecided |
| `team_id` | ESPN id of the school the player signed with or committed to |
| `schools_listed` | schools ESPN lists for the player, the chosen one included. Not a list of offers |
| `grade` | ESPN's grade, up to 100. Empty when nobody graded the player |
| `rank` | ESPN's rank in the class |
| `position_rank`, `state_rank` | rank at the position and in the home state |

## Before you use the ranks

- **Tied players share a rank.** Below the first 100 or so, up to 50 players can have the same one.
- ESPN gives ungraded players a grade of 40 and often a shared rank, such as 1 or 3. Both are empty here. Where a rank is held by players with different grades, only the best grade keeps it.
- Junior college players have no rank.

## Limits

- Most players of the 2025 and 2026 classes have no `espn_athlete_id` yet (210 of 416 and 103 of 442 have one). Join those by name and team.
- 26 rows share their `espn_athlete_id` with another row: the same player listed twice, mostly in two classes.
- Until 2017 ESPN listed most signed players; later classes are mostly the graded ones. The size of a class says nothing about recruiting that year.
- Classes still in high school are left out.
- ESPN changes records for years afterwards. These are from the day of the build.

```
https://github.com/sportsdataverse/sportsdataverse-data/releases/download/mbb_recruits/mbb_recruits.parquet
```

Built by [`data-raw/college_tables`](https://github.com/sportsdataverse/sportsdataverse-data/tree/main/data-raw/college_tables) from ESPN's public recruit records.
