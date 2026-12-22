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
records, for each refreshed season, the raw commit and a hash of the raw files it was built from (`source_files_sha256`).

## By hand

```sh
uv run --no-project --python 3.13 --with-requirements data-raw/source_pbp/requirements.txt \
  python data-raw/source_pbp/refresh.py nhl_nhl          # dry run: builds and checks into build/source_pbp/
uv run --no-project --python 3.13 --with-requirements data-raw/source_pbp/requirements.txt \
  python -m unittest discover -s data-raw/source_pbp     # needs network
```

The files' bytes depend on the pinned pyarrow. After a version bump, an unchanged season is only rebuilt when its raw
files change or with `force`; update `FIRST_PUBLISHED` in the test after checking the content is the same.
