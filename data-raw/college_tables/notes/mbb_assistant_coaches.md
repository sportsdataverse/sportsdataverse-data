**NCAA men's basketball**: assistant coaches of Division I teams by season, as listed on [Wikipedia](https://en.wikipedia.org/).

**14 seasons (2013 to 2026)**, one row per coach, team and season, in one file as `parquet`, `csv` and `rds`.

> **Season key.** season = the ENDING year of the season (2025 = 2024-25). The season in progress is not here.

> **License: [CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/).** The names come from Wikipedia's team season articles, written by its contributors. This table is shared under the same license, so anything you build from it must credit Wikipedia and carry the same license. Every row has the license and a link to the exact revision it was read from. Changes made: the names were read out of the articles' infoboxes, and references and markup were removed.

| Column | Meaning |
|---|---|
| `season` | ending year |
| `team_id`, `team` | ESPN's team id and name |
| `coach_order` | the order the article lists them in |
| `coach_name` | as the article prints it |
| `title` | `associate head coach` or `assistant coach` |
| `note` | what the article says in brackets after the name, such as `5th season` or `Director of Basketball Operations` |
| `coach_article` | the coach's own Wikipedia article, when the name links to one |
| `source_article`, `source_url` | the season article and its revision |
| `license` | `CC BY-SA 4.0` |

## What to expect

- **Coverage.** 342 of 347 teams in 2013, all but one in 2014 and in 2019, all but two of the teams that played in 2021, and every team in the other seasons.
- **It is what editors wrote.** The same person can be spelled two ways in two seasons, and there is no person id. A coach who left during the season may or may not be listed.
- Associate head coaches are marked only when the article marks them, so many are listed as assistants.
- On 459 team seasons, men and women together, where a school's own roster page for the season was also read, 93% of the names are on it. The others are mostly nicknames, different spellings and coaches who had left.

```
https://github.com/sportsdataverse/sportsdataverse-data/releases/download/mbb_assistant_coaches/mbb_assistant_coaches.parquet
```

Read from Wikipedia's database dump of December 1, 2026 by [`data-raw/college_tables`](https://github.com/sportsdataverse/sportsdataverse-data/tree/main/data-raw/college_tables). For head coaches see [`mbb_head_coaches`](https://github.com/sportsdataverse/sportsdataverse-data/releases/tag/mbb_head_coaches).
