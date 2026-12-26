"""Build, check and publish the derived basketball tables.

    python data-raw/basketball_derived/publish.py <table> <league> [--seasons 2024 2020-2023 | all] [--out DIR]
                                                  [--publish [--create]] [--allow-drops]

Without `--seasons` the current season is built. Without `--publish` nothing is uploaded. A release that does not
exist yet is only made with `--create`, so the daily run can't publish a table for the first time.

A season's three files go up together, the parquet last: the parquet is what the next run compares, so a run that
stopped halfway is repeated. Any failure exits non-zero and leaves that season's published files in place.
"""

from __future__ import annotations

import argparse
import hashlib
import importlib
import json
import os
import subprocess
import sys
import tempfile
import time
from datetime import datetime, timezone
from pathlib import Path

import polars as pl

from build import BUILDERS, LEAGUES, Built
from checks import FIRST_SEASON, MIN_GAMES, lost, problems, seasons_to_build

REPO = "sportsdataverse/sportsdataverse-data"
ESPN_TAG = {
    "nba": "espn_nba",
    "wnba": "espn_wnba",
    "mbb": "espn_mens_college_basketball",
    "wbb": "espn_womens_college_basketball",
}
LEAGUE_NAME = {"nba": "NBA", "wnba": "WNBA", "mbb": "men's college basketball", "wbb": "women's college basketball"}
R_PACKAGE = {"nba": "hoopR", "mbb": "hoopR", "wnba": "wehoop", "wbb": "wehoop"}
TITLE = {
    "official_seasons": "officials by season",
    "game_team_splits": "team splits by game",
    "game_player_splits": "player splits by game",
    "shot_lineups": "shots with the ten players on the court",
}
NOTES = {
    "official_seasons": (
        "One row per official and season: how the regular-season games they worked were played (fouls, free throws,"
        " pace, home results). It describes the games, not the official's calls. Each average has its own `_n`."
    ),
    "game_team_splits": (
        "One row per team and game, from ESPN's play-by-play: transition and half court, shot zones, second chances,"
        " points off turnovers and more. A game with no play-by-play has no row."
    ),
    "game_player_splits": (
        "One row per player and game, from ESPN's play-by-play: shots by zone, assisted share, second-chance and"
        " transition scoring, and per-100 rates. A game with no play-by-play or no box score has no row."
    ),
    "shot_lineups": (
        "One row per shot, from the league's own shot chart and possessions, with the five players of each side."
        " The players are empty where the possessions don't name all ten."
    ),
}


def tag_of(table: str, league: str) -> str:
    return f"{league}_shot_lineups" if table == "shot_lineups" else f"{ESPN_TAG[league]}_{table}"


def sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def current_season(league: str) -> int:
    return int(getattr(importlib.import_module(f"sportsdataverse.{league}"), f"most_recent_{league}_season")())


def parse_seasons(words: list[str], table: str, league: str) -> list[int]:
    """Season words as a list: years, ranges (`2010-2014`), or `all`; none is the current season."""
    now = current_season(league)
    if not words:
        return seasons_to_build(table, league, [now])
    if words == ["all"]:
        return seasons_to_build(table, league, range(FIRST_SEASON[table][league], now + 1))
    wanted: list[int] = []
    for word in words:
        first, _, last = word.partition("-")
        wanted += range(int(first), int(last or first) + 1)
    early = sorted(set(wanted) - set(seasons_to_build(table, league, wanted)))
    if early:
        raise ValueError(f"{league} {table}: the source is not complete enough in {early}")
    return seasons_to_build(table, league, wanted)


# --- release -----------------------------------------------------------------------------------------------------


def gh(*args: str, tries: int = 3) -> str:
    for attempt in range(tries):
        r = subprocess.run(["gh", *args], capture_output=True, text=True)
        if r.returncode == 0:
            return r.stdout
        if "HTTP 404" in r.stderr or attempt == tries - 1:
            break
        time.sleep(5 * 3**attempt)
    raise RuntimeError(f"gh {' '.join(args[:3])} failed: {r.stderr.strip()[-400:]}")


def live_assets(tag: str) -> dict[str, str] | None:
    """The release's files as {name: sha256}, or None when there is no such release."""
    try:
        release = json.loads(gh("api", f"repos/{REPO}/releases/tags/{tag}"))
    except RuntimeError as exc:
        if "HTTP 404" in str(exc):
            return None
        raise
    assets: dict[str, str] = {}
    page = 1
    while True:
        batch = json.loads(gh("api", f"repos/{REPO}/releases/{release['id']}/assets?per_page=100&page={page}"))
        assets |= {a["name"]: (a.get("digest") or "").removeprefix("sha256:") for a in batch if a["state"] == "uploaded"}
        if len(batch) < 100:
            return assets
        page += 1


def fetch(tag: str, name: str, digest: str, folder: Path) -> Path:
    gh("release", "download", tag, "-R", REPO, "-p", name, "-D", str(folder), "--clobber")
    if sha256(folder / name) != digest:
        raise RuntimeError(f"{tag}/{name}: the download does not match GitHub's sha256")
    return folder / name


# --- files -------------------------------------------------------------------------------------------------------


def write_files(built: Built, table: str, league: str, season: int, folder: Path) -> list[Path]:
    """The season's files in upload order, the parquet last."""
    from sportsdataverse._rds import write_rds

    folder.mkdir(parents=True, exist_ok=True)
    stem, package = f"{table}_{season}", R_PACKAGE[league]
    csv, rds, parquet = (folder / f"{stem}.{ext}" for ext in ("csv", "rds", "parquet"))
    built.frame.write_csv(csv)
    write_rds(
        built.frame,
        rds,
        cls=[f"{package}_data", "tbl_df", "tbl", "data.table", "data.frame"],
        attributes={
            f"{package}_timestamp": datetime.now(timezone.utc),
            f"{package}_type": f"{LEAGUE_NAME[league]} {TITLE[table]} from sportsdataverse-data",
        },
    )
    built.frame.write_parquet(parquet, compression="zstd", compression_level=9)
    if not pl.read_parquet(parquet).equals(built.frame):
        raise RuntimeError(f"{parquet.name}: reading it back gives other values")
    return [csv, rds, parquet]


def record(built: Built, parquet: Path) -> dict[str, object]:
    from importlib.metadata import version

    failed = built.facts.get("failed") or {}
    facts = {k: round(v, 5) if isinstance(v, float) else v for k, v in built.facts.items() if k != "failed"}
    return {
        "file": parquet.name,
        "rows": built.frame.height,
        "columns": built.frame.width,
        "sha256": sha256(parquet),
        "checks": facts | ({"failed_games": failed} if failed else {}),
        "sportsdataverse": version("sportsdataverse"),
        "built": datetime.now(timezone.utc).strftime("%Y-%m-%d %H:%M UTC"),
    }


# --- the run -----------------------------------------------------------------------------------------------------


def note(kind: str, message: str) -> None:
    print(f"::{kind}::{message}" if os.environ.get("GITHUB_ACTIONS") else f"{kind.upper()}: {message}", flush=True)


def one_table(name: str, league: str, season: int, built: Built, out: Path, live: dict[str, str] | None, allow_drops: bool) -> list[Path]:
    """Check one built table and return the files to upload (none when the published ones are the same)."""
    wrong = problems(name, league, season, built)
    if wrong:
        raise ValueError("; ".join(wrong))
    files = write_files(built, name, league, season, out / tag_of(name, league))
    parquet = files[-1]
    if live and live.get(parquet.name):
        if live[parquet.name] == sha256(parquet) and all(f.name in live for f in files):
            return []
        with tempfile.TemporaryDirectory() as tmp:
            published = pl.read_parquet(fetch(tag_of(name, league), parquet.name, live[parquet.name], Path(tmp)))
        gone = lost(name, built.frame, published)
        if gone and not allow_drops:
            raise ValueError("; ".join(gone))
        for message in gone:
            note("warning", f"{league} {season} {message}")
    return files


def upload(tag: str, table: str, league: str, files: list[Path], records: dict[str, object], live: dict[str, str] | None, out: Path) -> None:
    """Send the seasons' files, then the record of their checks."""
    from sportsdataverse.release import sportsdataverse_upload

    if live is None:
        gh("release", "create", tag, "-R", REPO, "--title", tag, "--notes", f"{LEAGUE_NAME[league]}: {NOTES[table]}")
    known: dict[str, object] = {}
    if live and "checks.json" in live:
        known = json.loads(fetch(tag, "checks.json", live["checks.json"], out).read_text())
    path = out / tag / "checks.json"
    path.write_text(json.dumps(dict(sorted((known | records).items())), indent=1) + "\n")
    sportsdataverse_upload([*files, path], tag)
    now = live_assets(tag) or {}
    wrong = [f.name for f in [*files, path] if now.get(f.name) != sha256(f)]
    if wrong:
        raise RuntimeError(f"{tag}: the release does not hold the new files: {wrong}")


def run(table: str, league: str, seasons: list[int], out: Path, publish: bool, create: bool, allow_drops: bool) -> list[str]:
    """Build the seasons of one table group and return what failed."""
    names = ["game_team_splits", "game_player_splits"] if table == "game_splits" else [table]
    live = {name: live_assets(tag_of(name, league)) for name in names}
    if publish and not create and not any(v is not None for v in live.values()):
        note("notice", f"{league} {table}: not published yet, nothing to refresh")
        return []
    failed: list[str] = []
    files: dict[str, list[Path]] = {name: [] for name in names}
    records: dict[str, dict[str, object]] = {name: {} for name in names}
    for season in seasons:
        started = time.time()
        try:
            built = BUILDERS[table](league, season)
        except Exception as exc:  # noqa: BLE001 - one season's fault must not stop the others; it fails the run below
            failed.append(f"{league} {table} {season}: {type(exc).__name__}: {exc}")
            note("error", failed[-1])
            continue
        games = max((b.facts.get("games") or b.facts.get("games_read") or MIN_GAMES for b in built.values()), default=0)
        if games < MIN_GAMES and season == current_season(league):
            note("notice", f"{league} {table} {season}: {games} games so far, too early")
            continue
        for name in names:
            try:
                if name not in built:
                    raise ValueError(f"{name}: no rows")
                new = one_table(name, league, season, built[name], out, live[name], allow_drops)
            except Exception as exc:  # noqa: BLE001 - as above
                failed.append(f"{league} {season} {exc}")
                note("error", failed[-1])
                continue
            state = "changed" if new else "unchanged"
            print(f"{league} {name} {season}: {built[name].frame.height:,} rows, {state}, {time.time() - started:.0f} s", flush=True)
            if new:
                files[name] += new
                records[name][str(season)] = record(built[name], new[-1])
    for name in names:
        tag = tag_of(name, league)
        if not files[name]:
            continue
        if not publish or (live[name] is None and not create):
            note("notice", f"{tag}: {len(files[name])} files built, nothing uploaded")
            continue
        upload(tag, name, league, files[name], records[name], live[name], out)
        note("notice", f"{tag}: {len(records[name])} seasons published")
    return failed


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("table", choices=BUILDERS)
    ap.add_argument("league", choices=LEAGUES)
    ap.add_argument("--seasons", nargs="*", default=[], help="years, ranges like 2010-2014, or all; default: the current one")
    ap.add_argument("--out", type=Path, default=Path("build/basketball_derived"))
    ap.add_argument("--publish", action="store_true", help="upload what changed; without it nothing is uploaded")
    ap.add_argument("--create", action="store_true", help="with --publish: make the release when it does not exist")
    ap.add_argument("--allow-drops", action="store_true", help="publish although published rows, games or columns are gone")
    a = ap.parse_args()
    if a.league not in FIRST_SEASON[a.table]:
        ap.error(f"{a.table} has no {a.league} table")
    out = a.out.resolve()
    out.mkdir(parents=True, exist_ok=True)
    failed = run(a.table, a.league, parse_seasons(a.seasons, a.table, a.league), out, a.publish, a.create, a.allow_drops)
    if os.environ.get("GITHUB_STEP_SUMMARY"):
        with open(os.environ["GITHUB_STEP_SUMMARY"], "a") as f:
            f.write("".join(f"- FAILED {line}\n" for line in failed) or f"- {a.league} {a.table}: all seasons passed\n")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
