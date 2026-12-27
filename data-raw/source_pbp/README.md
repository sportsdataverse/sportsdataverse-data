# Source play-by-play

Builds the `source_*_pbp` releases: play-by-play exactly as each source supplies it, one parquet per season.
One row per play in the source's order, source column names and values, nested fields as dotted names, lists as
JSON text, plus `source_game_id`. Football rows repeat the source's drive fields as `drive.*`. An MLB row is a
plate appearance.

| Source | Release | Raw repo |
|:--|:--|:--|
| `espn_cfb` | `source_espn_cfb_pbp` | `cfbfastR-cfb-raw` |
| `espn_nfl` | `source_espn_nfl_pbp` | `nfl-raw` |
| `nflcom_nfl` | `source_nfl_com_pbp` | `nfl-raw` |
| `espn_nba` | `source_espn_nba_pbp` | `hoopR-nba-raw` |
| `nbastats_nba` | `source_nba_stats_pbp` | `hoopR-nba-stats-raw` |
| `espn_wnba` | `source_espn_wnba_pbp` | `wehoop-wnba-raw` |
| `wnbastats_wnba` | `source_wnba_stats_pbp` | `wehoop-wnba-stats-raw` |
| `espn_mbb` | `source_espn_mbb_pbp` | `hoopR-mbb-raw` |
| `espn_wbb` | `source_espn_wbb_pbp` | `wehoop-wbb-raw` |
| `nhl_nhl` | `source_nhl_pbp` | `fastRhockey-nhl-raw` |
| `hockeytech_pwhl` | `source_pwhl_pbp` | `fastRhockey-pwhl-raw` |
| `mlbstatsapi_mlb` | `source_mlb_stats_api_pbp` | `baseballr-mlb-raw` |

## The daily refresh

`.github/workflows/source-pbp.yml` runs at 14:40 and 22:10 UTC, one job per source. Only the current season (the
newest one with game files) is refreshed. A source whose raw files did not change is skipped, so out of season
nothing happens. Past seasons change only when the workflow is dispatched with a `season`.

A season file is replaced only after:

1. every raw file matches its git hash;
2. every value of the new table matches the raw files, compared both ways, and a second parquet reader agrees;
3. no published game is gone or lost a quarter of its plays. If the source really withdrew a game, dispatch the
   workflow for that source with `allow_drops`.

The new copy is uploaded under a temporary name and verified before it takes the old one's place. `manifest.json`
records, for each refreshed season, the raw commit and a hash of the raw files it was built from (`source_files_sha256`). The manifest's top-level `commit` is the first upload's.

## The NCAA's own site

Four more releases hold play-by-play as stats.ncaa.org prints it. The daily refresh includes them: `ncaa.py refresh`
rebuilds the newest season when its saved games changed, under the same three guards.

| Source | Release | Saved pages | Seasons are named by |
|:--|:--|:--|:--|
| `ncaa_mbb` | `source_ncaa_mbb_pbp` | `ncaa-mbb-hoops-raw`, `mbb/raw/` | the year they end |
| `ncaa_wbb` | `source_ncaa_wbb_pbp` | `ncaa-wbb-hoops-raw`, `wbb/raw/` | the year they end |
| `ncaa_baseball` | `source_ncaa_baseball_pbp` | `baseballr-data`, `ncaa/raw/` | their year |
| `ncaa_mfb` | `source_ncaa_mfb_pbp` | `ncaa-mfb-football-raw`, `mfb/raw/` (folder 2026 is season 2025) | the year they start |

The source is a web page, so a row is a row of the page and every value is its text. Outer spaces are trimmed;
spelling, inner spacing and order stay as printed. A line break inside a cell is `\n`, as in any HTML page, however the
file wrote it. Two columns of the page are named after the teams: `team_1` and
`team_2` hold those names in page order, and `team_1_text` and `team_2_text` the cells. All columns are in
`COLUMNS` in `ncaa_pages.py`.

- Baseball is Division I only, by the season's schedule. The raw folder also holds other divisions.
- A game whose tables hold no plays has no rows and is listed in `manifest.json`. That is most games in baseball
  from 2013 to 2016.
- Football prints every overtime of a game under one heading, `1st OT`, so `period` doesn't tell them apart.
- A game whose page has fewer periods of plays than its score table shows is listed as `games_missing_periods`.
- An unknown page layout stops the build, and so does a page that is cut short. The finished file is compared with the pages as a second, unrelated parser
  reads them (`ncaa_check.py`), then opened with polars.
- Never request stats.ncaa.org from here: only pages already saved in the raw repositories are read.

`.github/workflows/source-pbp-ncaa.yml` made the first upload. It builds every season and uploads nothing. A second run,
given the first one's id, puts the files in a draft release, verifies them there, and only then makes it public. It
refuses a release that is already public. To change one past season, dispatch the daily workflow with `season`.

## By hand

```sh
uv run --no-project --python 3.13 --with-requirements data-raw/source_pbp/requirements.txt \
  python data-raw/source_pbp/refresh.py nhl_nhl          # dry run: builds and checks into build/source_pbp/
uv run --no-project --python 3.13 --with-requirements data-raw/source_pbp/requirements.txt \
  python data-raw/source_pbp/ncaa.py refresh ncaa_mfb            # the same for an NCAA source
uv run --no-project --python 3.13 --with-requirements data-raw/source_pbp/requirements.txt \
  python -m unittest discover -s data-raw/source_pbp     # needs network
```

The files' bytes depend on the pinned pyarrow. After a version bump, an unchanged season is only rebuilt when its raw
files change or with `force`; update `FIRST_PUBLISHED` in the test after checking the content is the same.
