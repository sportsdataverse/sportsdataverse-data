# CLAUDE.md — sportsdataverse-data

Central GitHub-release host for all SportsDataverse datasets: producer
`*-data` repos publish here as **release assets keyed by tag**, and the
R packages' `load_*()` helpers consume from those tags. This repo is ALSO
the small R package `sportsdataversedata` that ships the upload helpers,
plus the automation status hub (the README badges track every pipeline).

When this guide differs from the repo, treat `README.Rmd`, `R/*.R`, and
the live release list as authoritative.

- **License:** CC BY 4.0 (data) / package code per `DESCRIPTION`.
- **Default repo target:** `sportsdataverse/sportsdataverse-data`.

## What's in the git tree vs in releases

**Git tree (this repo) holds NO data.** It is a thin R package + status page:

- `R/upload.R` — `sportsdataverse_upload()`, `sportsdataverse_save()` + helpers.
- `R/gh_cli.R` — `gh`-CLI wrappers (`gh_cli_release_upload/_tags/_assets/_available/_rate_limits`).
- `R/zzz.R` — `.onLoad` retry wrapping (`purrr::insistently`) + `GITHUB_PAT`→`GH_TOKEN` reconciliation.
- `DESCRIPTION` / `NAMESPACE` / `man/` — roxygen-generated package scaffolds.
- `README.Rmd` → `README.md` — **generated**; the "Data releases" section enumerates
  releases live via the GitHub API (re-render needs network). Don't hand-edit `README.md`.
- `.github/workflows/cran-checks.yaml` polls CRAN status of the
  consumer packages (hoopR, wehoop, fastRhockey, baseballr, worldfootballR, sportyR, oddsapiR).
- `.github/workflows/game-locations.yml` builds the `game_locations` release daily with sportsdataverse-py's
  `tools/build_game_locations.py`; dispatch it with `seasons: all` for a full rebuild.
- `.github/workflows/blended-rating.yml` rebuilds the `ncaa_mbb_blended_rating` and `ncaa_wbb_blended_rating` releases,
  checks every season, then uploads (`data-raw/blended_rating/`). All seasons by hand; a timer on the data server runs it weekly from December to
  April with `newest_only`, which refuses when a finished season differs from the release. A pull request that touches it builds without publishing.
- `.github/workflows/basketball-derived.yml` refreshes the current season of the officials, game split and shot lineup
  releases with `data-raw/basketball_derived/`; first publishes and past seasons are dispatched by hand (dry run by default).
- `.github/workflows/ncaa-swapped-scores.yml` corrects the games whose two scores were published swapped in
  `ncaa_{mbb,wbb}_pbp`, `_schedule`, `_possessions` and `_matchup_stints` (`data-raw/ncaa_swapped_scores/`). By hand only, dry run by
  default; it uploads only the files whose bytes are in its manifest.
- `.github/workflows/ncaa-espn-game-ids.yml` fills in `espn_game_id` for games the published `ncaa_{mbb,wbb}_pbp`, `_possessions`, `_shots`,
  `_player_box` and `_team_box` lack it for (`data-raw/ncaa_espn_game_ids/`). By hand only, dry run by default, same manifest rule.
- `.github/workflows/ncaa-possessions.yml` recounts the possessions in the published `ncaa_{mbb,wbb}_pbp`, `_possessions` and `_matchup_stints` of 2010 to 2026
  (`data-raw/ncaa_possessions/`). By hand only, dry run by default; a season can't be recounted twice.
- `.github/workflows/espn-spread-sign.yml` gives `game_spread` its sign in the ESPN basketball play-by-play seasons published without it
  (`data-raw/espn_spread_sign/`). By hand only, dry run by default.
- `.github/workflows/espn-play-fixes.yml` corrects past games in the ESPN basketball plays, shots and boxes, cell by cell (`data-raw/espn_play_fixes/`): the 27
  games of the `games` plan, or the technical free throws of `free_throws`. By hand only, one league a day for the second, dry run by default.
- `.github/workflows/stats-season-type.yml` blanks `season_type`, which held the team's id, in the past seasons of the NBA and WNBA Stats
  coaches and rosters (`data-raw/stats_season_type/`). By hand only, dry run by default.
- `.github/workflows/ncaa-league-ratings.yml` builds `ncaa_{mbb,wbb}_rapm` with the producer repository's code and gates, then publishes the
  files of a build run you name. By hand only; the current season is republished weekly from the producer's server.
- `.github/workflows/source-pbp.yml` refreshes the current season on the 16 `source_*_pbp` releases (play-by-play
  exactly as each source supplies it) with `data-raw/source_pbp/`; see the README there before changing or re-running it.
- `.github/workflows/college-tables.yml` builds the college adjusted rates, head coach and assistant coach releases, the college baseball pitching lines, the college player careers and the college basketball recruits (`data-raw/college_tables/`), then publishes the
  files of a build run you name. By hand only, once; the coach tables are CC BY-SA 4.0 (Wikipedia), so keep them apart from the CC BY 4.0 data.
- `.github/workflows/source-pbp-ncaa.yml` made the first upload of the four `source_ncaa_*_pbp` releases from saved stats.ncaa.org pages
  (`data-raw/source_pbp/ncaa.py`). By hand only; it refuses a release that exists. Never request stats.ncaa.org for them.

**Releases hold the data.** Every processed dataset is a GitHub release tagged by dataset
name; the CSV/RDS/Parquet/qs assets live there, not in the tree.

## Release-tag scheme + producer→consumer map

A tag is one dataset family. Each upload also attaches `timestamp.json` / `timestamp.txt`
(drives the README "Last updated" badges) and optional `package_function.json`.

Confirmed tag families (verify the live list before assuming others exist):

- **ESPN WNBA** (`wehoop-wnba-data`): `espn_wnba_pbp`, `espn_wnba_schedules`, `espn_wnba_rosters`,
  `espn_wnba_game_rosters`, `espn_wnba_officials`, `espn_wnba_player_boxscores`, `espn_wnba_player_season_stats`.
- **WNBA Stats** (`wehoop-wnba-stats-data`): `wnba_stats_pbp`, `wnba_stats_player_game_logs`, `wnba_stats_schedules`.
- **CFB** (`cfbfastR-data`): `espn_cfb_pbp`, `espn_cfb_rosters`, `cfbfastR_cfb_pbp`.
- **NHL** (`fastRhockey-nhl-data`): `nhl_pbp_full`, `nhl_pbp_lite`, `nhl_game_info`,
  `nhl_game_rosters`, `nhl_goalie_boxscores`, `nhl_linescore`.
- Basketball also covers NBA (`hoopR-nba-data`) and MBB (`hoopR-mbb-data`); baseball via `baseballr-data`.

**Pipeline shape:** a `*-raw` repo scrapes the source API on a seasonal schedule and pushes →
a `repository_dispatch` trigger fires the matching `*-data` repo → the `*-data` creation scripts
clean the data and call `sportsdataversedata::sportsdataverse_save()` to upload assets to the tag
(overwriting that season's assets) → the R package's `load_*()` downloads the release assets on demand.

## Conventions

- **Tag names are a load-bearing contract.** A `load_*()` helper hard-codes its release tag;
  renaming or deleting a tag silently breaks the consumer. Add new tags; do not rename existing ones.
- **Upload backend is the GitHub CLI, not piggyback.** `sportsdataverse_upload(files, tag, pkg_function=NULL, repo=..., overwrite=TRUE)`
  shells out to `gh release upload <tag> <files> -R <repo> --clobber`. `overwrite=TRUE` (`--clobber`)
  is the default, so re-uploads replace same-named assets in place. (`.onLoad` still patches
  `GITHUB_PAT`→`GH_TOKEN` — a piggyback-era quirk, since `gh` reads `GH_TOKEN`.)
- **`sportsdataverse_save()`** serializes a data frame to multiple formats (`file_types`,
  default subset of `c("rds","csv","parquet","qs","csv.gz")`), tags metadata, then uploads — the
  standard entrypoint producers call. Prefer it over calling `_upload()` directly.
- **Producers depend on this package as `sportsdataversedata`** (no hyphen in the namespace call).
- The release/automation surface is driven from `README.Rmd`; new pipelines should be added there
  (status table + release table) and the README re-rendered, not patched in `README.md`.

## Gotchas

- **`gh release upload` silently drops large assets on a single multi-file call.** Upload
  per-file (loop) for large or numerous assets rather than one batched invocation.
- **A stale "Last updated" badge means the pipeline stopped, not that the data is wrong.** The
  badge reads the tag's `timestamp.json`; a release with assets but no `timestamp.json` (pre-timestamp
  uploads) falls back to the release date.
- **`README.md` is generated** — edits there are clobbered on the next re-render. Edit `README.Rmd`.
- Uploads need a token: `gh` uses `GH_TOKEN`; CI workflows that set `GITHUB_PAT` are bridged in `.onLoad`.
- **Never add AI co-author trailers** (Claude/Copilot/etc.) to commits or PRs.

## Reference

- Producer repos: `wehoop-{wnba,wbb}-{raw,data}`, `wehoop-wnba-stats-{raw,data}`,
  `hoopR-{nba,mbb}-{raw,data}`, `cfbfastR-{raw,data}`, `fastRhockey-{nhl,pwhl}-{raw,data}`,
  `baseballr-data`, `nfl-{raw,data}`, `hoopR-kp-data` (KenPom, paywalled, committed in-repo).
- Consumer packages: hoopR, wehoop, cfbfastR, fastRhockey, baseballr (R `load_*()`); sportsdataverse-py (`load_*`).
- Live releases: <https://github.com/sportsdataverse/sportsdataverse-data/releases>
