**NCAA women's basketball**: the head coach or coaches of every Division I team, by season.

**16 seasons (2011 to 2026)**, one row per coach and spell in a team's season, in one file as `parquet`, `csv` and `rds`. A team that changed coaches during a season has a row for each.

> **Season key.** season = the ENDING year of the season (2025 = 2024-25). The season in progress is not here.

> **License.** Some change dates, interims and names come from [Wikipedia](https://en.wikipedia.org/)'s season articles, used under [CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/), so this table is shared under the same license. Credit both Wikipedia and SportsDataverse. Changes made: the dates were matched to ESPN's schedules and the coaches' official records to give each coach a run of games.

| Column | Meaning |
|---|---|
| `season` | ending year |
| `team_id`, `team` | ESPN's team id and name |
| `coach_id` | the coach's stats.ncaa.org person id, or the name when stats.ncaa.org has no page for the coach |
| `coach_name` | the name |
| `stint_order` | 1 for the season's first coach, 2 for the next |
| `is_interim` | true where a source calls the coach an interim, false for a coach who also had the job the season before or after, empty when not known |
| `basis` | how the games were assigned (below) |
| `start_date`, `end_date` | the coach's first and last game of the spell |
| `games`, `wins`, `losses` | in the games ESPN lists |
| `first_game_id`, `last_game_id` | ESPN game ids |

| `basis` | Meaning |
|---|---|
| `season_only` | one coach all season |
| `dated_change` | a source gives the date of the change |
| `record_split` | the coaches' own win and loss records fit the results in one way only, or the closest way |
| `co_head`, `unresolved` | two people shared the job, or no source says which games were whose. The row is the coach's official record for the season, without dates |

The last two apply to Northwestern State 2013 to 2016 and Louisiana Tech 2017 to 2021 (Brooke and Scott Stoehr shared the job), and La Salle 2025. In them the coaches' games can add up to more than the team played.

A coach who missed a few games through illness, leave or a suspension keeps them when the official record does. A stand-in is named only where that record leaves the games out.

## Checks

- Compared with the 2,983 season articles on Wikipedia that name a head coach (few teams have one before 2023): 2,916 name the same coach or coaches. The other 67 are earlier and married names of the same person, stand-ins the article leaves out, and a few articles that name a coach who had already left.
- Every spell's wins and losses add up to its games.

```
https://github.com/sportsdataverse/sportsdataverse-data/releases/download/wbb_head_coaches/wbb_head_coaches.parquet
```

Sources: the coach pages on stats.ncaa.org, ESPN's schedules, Wikipedia's season articles and, for a few seasons, the school or press page that dates the change. Built by [`data-raw/college_tables`](https://github.com/sportsdataverse/sportsdataverse-data/tree/main/data-raw/college_tables).
