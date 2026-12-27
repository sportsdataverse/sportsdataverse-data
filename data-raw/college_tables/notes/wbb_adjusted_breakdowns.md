**NCAA women's basketball**: how well each Division I team shot, rebounded and defended the three in a season, adjusted for the opponents it played.

**10 seasons (2017 to 2026)**, one row per team and season, as `parquet`, `csv` and `rds`.

> **Season key.** season = the ENDING year of the season (2025 = 2024-25). The season in progress is not here: a team needs 10 rated games.

## Reading the numbers

Five rates, each named `<rate>_<side>`. `off` is the team's own rate and `def` the rate it allowed. All are percentages.

| Rate | What it is |
|---|---|
| `efg_off`, `efg_def` | effective field goal percentage |
| `orb_off`, `orb_def` | share of missed shots the offense rebounds: the team's own, and allowed |
| `three_share_def` | share of the opponents' shots that were threes |

| Column ending | Meaning |
|---|---|
| `_raw` | the plain average of the team's games |
| `_adj` | the same, adjusted for each opponent and for playing at home |
| `_shrunk` | the adjusted value pulled toward the league average by how few games there are. Use this one to compare teams |
| `_n` | games counted |
| `_rank` | rank on `_shrunk`: highest first for `_off`, lowest first for `_def` |

`team_id` is ESPN's. Teams with fewer than 10 rated games, and the games against them, are left out.

These rates describe a finished season. They are not a forecast.

## How the rates were chosen

A rate is here only if adjusting it made it more repeatable between two halves of a team's games, by a margin set before looking, on 2019 to 2025 and again on 2014 to 2018 and 2026. Of eleven rates on both sides, five passed for women. Turnovers, free throws and three-point percentage did not.

## Checks

- The raw values match stats.ncaa.org's own box scores for the same games: the correlation is 0.99 or higher in every season both sources cover, and the typical difference is 0.11 points or less.
- The adjusted values match a separate least-squares fit within 0.001 points in every season.
- Seasons before 2017 are left out because ESPN has a team box for only a third of the games or fewer.

## Loading it

```python
from sportsdataverse.wbb import wbb_adjusted_breakdowns
wbb_adjusted_breakdowns(2025)          # builds the same table from the published schedule and team boxes
```

```
https://github.com/sportsdataverse/sportsdataverse-data/releases/download/wbb_adjusted_breakdowns/wbb_adjusted_breakdowns_2025.parquet
```

Built by [`data-raw/college_tables`](https://github.com/sportsdataverse/sportsdataverse-data/tree/main/data-raw/college_tables).
