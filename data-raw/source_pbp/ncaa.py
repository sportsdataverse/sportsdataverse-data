"""Build the four `source_ncaa_*_pbp` releases from saved stats.ncaa.org pages, and keep the current season up to date.

    python data-raw/source_pbp/ncaa.py refresh SOURCE [--season YYYY] [--publish] [--force] [--allow-drops]   # daily
    python data-raw/source_pbp/ncaa.py plan  [SOURCE ...] [--seasons YYYY ...]        # seasons and commits, as JSON
    python data-raw/source_pbp/ncaa.py build SOURCE SEASON [--commit SHA] [--out DIR]
    python data-raw/source_pbp/ncaa.py publish SOURCE --built DIR [--publish]         # without --publish: check only

Pages come only from the raw repositories on GitHub. Nothing here requests stats.ncaa.org.

`build` downloads a season's saved games (each checked against its git hash), writes one row per row of the page, and
then compares the finished file with the pages, read a second time by an unrelated parser. `refresh` does that for the
newest season when its saved games changed, and swaps the file in under the same guards as the other sources
(`refresh.py`). `publish` was the first upload: it puts every season
in a draft release, verifies each file there, and only then makes the release public. It refuses a release
that exists.
"""

import argparse
import datetime
import gzip
import itertools
import json
import multiprocessing
import os
import pathlib
import re
import tempfile
import zoneinfo
from concurrent.futures import ProcessPoolExecutor

import polars as pl
import pyarrow as pa
import pyarrow.parquet as pq

from ncaa_check import differences, second_reading
from ncaa_pages import BASEBALL, BASKETBALL, COLUMNS, FOOTBALL, Layout, is_play, missing_periods, rows
from refresh import (
    REPO,
    Refused,
    asset_sha,
    download,
    fingerprint,
    gh_api,
    open_release,
    options,
    put_season,
    run,
    run_one,
    sha256,
)

GAMES_PER_CHUNK = 200
# source: (release tag, raw repo, sport, season folders, league, years to add to a folder's name to get the season)
SOURCES = {
    "ncaa_mbb": ("source_ncaa_mbb_pbp", "ncaa-mbb-hoops-raw", BASKETBALL, "mbb/raw", "Division I men's college basketball", 0),
    "ncaa_wbb": ("source_ncaa_wbb_pbp", "ncaa-wbb-hoops-raw", BASKETBALL, "wbb/raw", "Division I women's college basketball", 0),
    "ncaa_baseball": ("source_ncaa_baseball_pbp", "baseballr-data", BASEBALL, "ncaa/raw", "Division I college baseball", 0),
    # the folders are named by the year the season ends, the files by the year it starts, like `ncaa_mfb_pbp`
    "ncaa_mfb": ("source_ncaa_mfb_pbp", "ncaa-mfb-football-raw", FOOTBALL, "mfb/raw", "Division I college football", -1),
}
# the baseball folders also hold Division II and III games: the season's schedule says which are Division I
BASEBALL_SCHEDULE = "ncaa/schedule_master/parquet/{}.parquet"


# --- raw files ---------------------------------------------------------------------------------------------------


def head(repo):
    return run("git", "ls-remote", f"https://github.com/sportsdataverse/{repo}", "HEAD").decode().split()[0]


def list_commit(repo, commit, work):
    """(the files of one commit as {path: git blob hash}, the commit's date). File contents are not fetched."""
    clone = f"{work}/clone"
    run("git", "init", "-q", clone)
    run("git", "-C", clone, "fetch", "-q", "--depth=1", "--filter=blob:none", f"https://github.com/sportsdataverse/{repo}", commit)
    listing = run("git", "-C", clone, "ls-tree", "-r", "-z", commit).decode().split("\0")
    day = run("git", "-C", clone, "show", "-s", "--format=%cs", commit).decode().strip()
    return {line.split("\t", 1)[1]: line.split()[2] for line in listing if line}, day


def seasons_in(source, tree):
    """{season: [game files]}"""
    *_, folder, _, shift = SOURCES[source]
    found = {}
    for path in tree:
        if m := re.fullmatch(rf"{folder}/(\d{{4}})/\d+\.json\.gz", path):
            found.setdefault(int(m[1]) + shift, []).append(path)
    return found


def division_one(files, schedule):
    """(the files of Division I games, how many others there are). A saved game the schedule doesn't have stops the build."""
    listed = pl.read_parquet(schedule, columns=["contest_id", "division"]).drop_nulls("contest_id")
    known, first = set(listed["contest_id"]), set(listed.filter(pl.col("division") == 1)["contest_id"])
    saved = {contest(f): f for f in files}
    if unknown := saved.keys() - known:
        raise RuntimeError(f"{len(unknown)} saved games are in no schedule, e.g. {sorted(unknown)[:5]}")
    return [f for c, f in saved.items() if c in first], len(saved.keys() - first)


def contest(path):
    return os.path.basename(path).split(".")[0]


def read_page(path):
    """The game's saved play-by-play page, or None where none was saved."""
    with gzip.open(path) as f:
        game = json.load(f)
    if str(game["contest_id"]) != contest(path):
        raise ValueError(f"{path} holds game {game['contest_id']}")
    return game.get("pages", game).get("play_by_play") or None


# --- build -------------------------------------------------------------------------------------------------------


def read_game(job):
    """(game, whether a page was saved, its rows, periods the page lacks). A game whose tables hold no plays gives no rows."""
    sport, path = job
    page = read_page(path)
    try:
        found = list(rows(sport, page)) if page else []
        lacks = missing_periods(sport, page) if page else 0
    except Layout as e:
        raise Layout(f"game {contest(path)}: {e}") from None
    return contest(path), page is not None, found if any(map(is_play, found)) else [], lacks


def check_game(job):
    """Differences between a game's stored rows and its page."""
    sport, path, stored = job
    page, football = read_page(path), sport == FOOTBALL
    if stored:
        return [f"game {contest(path)}, {d}" for d in differences(football, stored, page)]
    # nothing is stored, so the page may hold no play: at most the closing rows of empty tables
    left_out = [r for r in second_reading(football, page) if football or r[1] != "tfoot"] if page else []
    return [f"game {contest(path)}: {len(left_out)} plays left out"] if left_out else []


def write_season(sport, paths, out, pool):
    """Write the season to `out` and return its counts."""
    names = ("source_game_id", *COLUMNS[sport])
    schema = pa.schema([(n, pa.string()) for n in names])
    no_plays, no_page, short, total, plays = [], [], [], 0, 0
    with pq.ParquetWriter(out, schema, compression="zstd", compression_level=9) as writer:
        for start in range(0, len(paths), GAMES_PER_CHUNK):
            chunk = {n: [] for n in names}
            for game, saved, found, lacks in pool.map(read_game, [(sport, p) for p in paths[start : start + GAMES_PER_CHUNK]], chunksize=10):
                if not found:
                    (no_plays if saved else no_page).append(game)
                elif lacks:
                    short.append(game)
                for row in found:
                    if unknown := row.keys() - chunk.keys():
                        raise ValueError(f"game {game}: unknown columns {unknown}")
                    chunk["source_game_id"].append(game)
                    for name in COLUMNS[sport]:
                        chunk[name].append(row.get(name))
                    plays += is_play(row)
            if chunk["source_game_id"]:
                writer.write_table(pa.table(chunk, schema=schema), row_group_size=len(chunk["source_game_id"]))
                total += len(chunk["source_game_id"])
    return {
        "games": len(paths),
        "games_without_plays": no_plays,
        "games_without_page": no_page,
        "games_missing_periods": short,
        "rows": total,
        "plays": plays,
    }


def check_season(sport, paths, path, pool):
    """Compare the finished file with the pages: (differences, values compared). Games without rows are looked at too."""
    parquet = pq.ParquetFile(path)
    waiting, found, values = {contest(p): p for p in paths}, [], 0
    for group in range(parquet.num_row_groups):
        table = parquet.read_row_group(group)
        values += sum(len(c) - c.null_count for c in table.columns)
        batch = []
        for game, stored in itertools.groupby(table.to_pylist(), key=lambda row: row.pop("source_game_id")):
            if game not in waiting:
                raise RuntimeError(f"game {game} is stored in two places, or is not one of the season's games")
            batch.append((sport, waiting.pop(game), list(stored)))
        for differ in pool.map(check_game, batch, chunksize=10):
            found += differ
    for differ in pool.map(check_game, [(sport, p, []) for p in waiting.values()], chunksize=10):
        found += differ
    return found, values


class NoPlays(RuntimeError):
    """No game of the season has a play yet."""


def games_of(source, season, commit, tree, work):
    """(the season's game files, how many saved games of other divisions are left out)"""
    _, repo, sport, *_ = SOURCES[source]
    files = seasons_in(source, tree).get(season)
    if not files:
        raise RuntimeError(f"no {season} games in {repo}")
    if sport != BASEBALL:
        return files, 0
    schedule = BASEBALL_SCHEDULE.format(season)
    if schedule not in tree:
        raise RuntimeError(f"{repo} has {season} games but no {season} schedule to tell their division")
    download(repo, commit, [schedule], tree, f"{work}/raw")
    return division_one(files, f"{work}/raw/{schedule}")


def build(source, season, commit, work, out, workers=None):
    """Build and check one season of a commit. Returns its manifest record, also written beside the file."""
    tree, day = list_commit(SOURCES[source][1], commit, work)
    files, others = games_of(source, season, commit, tree, work)
    record = {"source": source, **build_games(source, season, files, (commit, day, tree), work, out, workers), "games_in_other_divisions": others}
    pathlib.Path(f"{out}/{season}.json").write_text(json.dumps(record))
    return record


def build_games(source, season, files, listing, work, out, workers=None):
    """Build `files` into the season's parquet file, check it, and return its manifest record."""
    _, repo, sport, *_ = SOURCES[source]
    commit, day, tree = listing
    files = sorted(files, key=lambda f: int(contest(f)))
    download(repo, commit, files, tree, f"{work}/raw")
    paths = [f"{work}/raw/{f}" for f in files]
    file = f"play_by_play_{season}.parquet"
    path = f"{out}/{file}"
    # polars and pyarrow run threads, which a forked worker could inherit in a bad state
    with ProcessPoolExecutor(workers, multiprocessing.get_context("forkserver")) as pool:
        counts = write_season(sport, paths, path, pool)
        if not counts["plays"]:
            raise NoPlays(f"{source} {season}: no plays")
        differ, values = check_season(sport, paths, path, pool)
    if differ:
        raise RuntimeError(f"{source} {season}: {len(differ)} differences from the pages, e.g. {differ[:3]}")
    second_reader(path, sport, counts)
    return {
        "file": file,
        "season": season,
        **counts,
        "columns": len(COLUMNS[sport]) + 1,
        "values_compared": values,
        "differences": 0,
        "bytes": os.path.getsize(path),
        "sha256": sha256(path),
        "commit": commit,
        "commit_date": day,
        "source_files_sha256": fingerprint(files, tree),
    }


def second_reader(path, sport, counts):
    """Open the file with polars and compare its shape and games with the build's counts."""
    frame = pl.read_parquet(path)
    ids = frame["source_game_id"]
    want = (
        counts["rows"],
        ["source_game_id", *COLUMNS[sport]],
        0,
        counts["games"] - len(counts["games_without_plays"] + counts["games_without_page"]),
    )
    got = (frame.height, frame.columns, ids.null_count(), ids.n_unique())
    if got != want:
        raise RuntimeError(f"polars sees (rows, columns, null ids, games) {got}, the build says {want}")


# --- publish -----------------------------------------------------------------------------------------------------


def release_notes(source, manifest):
    _, _, sport, _, league, shift = SOURCES[source]
    files = manifest["files"]
    empty = sum(len(f["games_without_plays"]) + len(f["games_without_page"]) for f in files)
    short = sum(len(f["games_missing_periods"]) for f in files)
    lines = [
        f"Play-by-play for {league} as stats.ncaa.org prints it, one parquet file per season, one row per row of the page, in the page's order.",
        "",
        f"- Seasons {files[0]['season']} to {files[-1]['season']}, named by the year the season {'starts' if shift else 'ends'}.",
        f"- {sum(f['plays'] for f in files):,} plays from {sum(f['games'] for f in files) - empty:,} games.",
        "- The current season's file is refreshed daily when new games were saved.",
        "- Every value is the page's own text. Nothing is parsed, repaired, reordered or modeled. For cleaned play-by-play, use the `ncaa_*_pbp` releases.",
        "- One column is added: `source_game_id`, the site's contest id.",
    ]
    if sport == FOOTBALL:
        lines.append(
            "- `period` is the quarter's heading, `situation` the bold line above a play and `text` the play."
            " The drive's own header is repeated on each play as `drive.*`. Every overtime of a game is under the one heading `1st OT`."
        )
    else:
        lines += [
            "- The page names two of its columns after the teams. Here `team_1` and `team_2` hold those names, in the page's order, and"
            " `team_1_text` and `team_2_text` the cells under them.",
            "- `period` is the heading above each table. `section` is `tbody` for a play and `tfoot` for a table's closing row.",
        ]
    if sport == BASKETBALL:
        lines.append(
            "- `both_text` is a row printed across both teams, such as `game start`. The `*_bold` columns hold the part of a cell printed in bold,"
            " the player's name on newer pages."
        )
    if sport == BASEBALL:
        lines.append("- From 2013 to 2016 most of the site's pages have a score line and no plays.")
    lines += [
        f"- `manifest.json` lists the source commit, sha256, game and play counts, and the games without plays ({empty:,} in these seasons).",
        *([f"- Games whose page has fewer periods of plays than its score table shows: {short:,}, also listed in the manifest."] if short else []),
        "",
        "The provider's own terms apply to this data. The CC BY 4.0 license here covers only SportsDataverse's compilation work,"
        " not the provider's content.",
    ]
    return "\n".join(lines) + "\n"


def built_files(source, folder, expected=None):
    """The manifest records of a built folder, after checking that the files are the ones that were checked."""
    _, repo, sport, *_ = SOURCES[source]
    records = sorted((json.loads(p.read_text()) for p in pathlib.Path(folder).glob("[0-9]*.json")), key=lambda r: r["season"])
    if not records:
        raise Refused(f"no built files in {folder}")
    seasons = [r["season"] for r in records]
    if seasons != list(range(seasons[0], seasons[-1] + 1)):
        raise Refused(f"seasons are missing: {seasons}")
    if len({r["commit"] for r in records}) != 1:
        raise Refused("the seasons were built from different commits")
    if any(r["source"] != source for r in records):
        raise Refused(f"these files are not all {source}")
    for r in records:
        path = f"{folder}/{r['file']}"
        if not os.path.exists(path) or sha256(path) != r["sha256"]:
            raise Refused(f"{r['file']} is not the file that was checked")
        second_reader(path, sport, r)
    if expected is not None and seasons != sorted(expected):
        raise Refused(f"built {seasons}, but {repo} has {sorted(expected)}")
    return records


def find_draft(tag):
    """The unfinished draft release with this tag, or None. Refuses a tag that is already public."""
    found, page = [], 1
    while True:
        batch = json.loads(gh_api(f"repos/{REPO}/releases?per_page=100&page={page}"))
        found += [r for r in batch if r["tag_name"] == tag]
        if len(batch) < 100:
            break
        page += 1
    if any(not r["draft"] for r in found):
        raise Refused(f"{tag} is already published")
    if len(found) > 1:
        raise Refused(f"{tag} has {len(found)} drafts")
    return found[0] if found else None


def uploaded(release):
    assets = json.loads(gh_api(f"repos/{REPO}/releases/{release['id']}/assets?per_page=100"))
    return {a["name"]: asset_sha(a) for a in assets if a["state"] == "uploaded"}


def publish(source, folder, work, really, expected=None):
    tag, repo, sport, _, league, _ = SOURCES[source]
    records = built_files(source, folder, expected)
    now = datetime.datetime.now(zoneinfo.ZoneInfo("America/Toronto"))
    manifest = {
        "source": source,
        "release_tag": tag,
        "repository": repo,
        "commit": records[0]["commit"],
        "seasons_without_plays": [],
        "files": [{k: v for k, v in r.items() if k != "source"} for r in records],
        "column_types": dict.fromkeys(COLUMNS[sport], "string"),
        "mixed_columns": {},
    }
    pathlib.Path(f"{work}/manifest.json").write_text(json.dumps(manifest, indent=1))
    pathlib.Path(f"{work}/timestamp.json").write_text(json.dumps({"last_updated": now.strftime("%Y-%m-%d %H:%M:%S %Z")}) + "\n")
    notes = f"{work}/notes.md"
    pathlib.Path(notes).write_text(release_notes(source, manifest))
    files = [f"{folder}/{r['file']}" for r in records] + [f"{work}/manifest.json", f"{work}/timestamp.json"]
    size = sum(map(os.path.getsize, files)) / 1e6
    summary = (
        f"{source}: {len(records)} seasons, {sum(r['games'] for r in records):,} games, {sum(r['plays'] for r in records):,} plays, {size:.0f} MB"
    )

    draft = find_draft(tag)
    if not really:
        return f"{summary} [checked, nothing uploaded]"
    about = ["-f", f"name=Source play-by-play: {league} (stats.ncaa.org)", "-F", f"body=@{notes}", "-f", "make_latest=false"]
    releases = f"repos/{REPO}/releases"
    if not draft:
        draft = json.loads(run("gh", "api", releases, "-f", f"tag_name={tag}", "-f", "target_commitish=main", "-F", "draft=true", *about, tries=1))
    have = uploaded(draft)
    # one call per file: a call with many files can drop one without an error. A stopped run continues where it was.
    for path in files:
        if have.get(os.path.basename(path)) != sha256(path):
            run("gh", "release", "upload", tag, path, "-R", REPO, "--clobber")
    want = {os.path.basename(p): sha256(p) for p in files}
    if uploaded(draft) != want:
        raise RuntimeError(f"{tag}: the draft does not hold exactly the built files, so it stays a draft")
    # the title and notes go again: a draft left by a stopped run may describe other files
    release = json.loads(gh_api(f"{releases}/{draft['id']}", "-X", "PATCH", "-F", "draft=false", *about))
    if release["draft"] or release["tag_name"] != tag or uploaded(release) != want:
        raise RuntimeError(f"{tag}: the published release does not hold the built files")
    return f"{summary} [published]"


# --- the daily refresh -------------------------------------------------------------------------------------------


def refresh_season(source, work, out, season=None, publish=False, force=False, allow_drops=False):
    """Refresh one source's newest season, or `season`, and return a one-line result."""
    tag, repo, sport, *_ = SOURCES[source]
    commit = head(repo)
    tree, day = list_commit(repo, commit, work)
    assets, manifest = open_release(tag, work, publish)
    published = {f["season"]: f for f in manifest["files"]}
    newest = max(seasons_in(source, tree))
    if not season and newest < max(published):
        raise Refused(f"{source}: {repo} has no games for {max(published)}, the newest published season")
    season = season or newest
    files, others = games_of(source, season, commit, tree, work)
    entry = published.get(season)
    same_games = entry and (entry["source_files_sha256"], entry["games_in_other_divisions"]) == (fingerprint(files, tree), others)
    if not force and same_games and asset_sha(assets.get(entry["file"])) == entry["sha256"]:
        return f"{source} {season}: no change in the saved games"
    try:
        record = build_games(source, season, files, (commit, day, tree), work, out)
    except NoPlays:
        if entry:
            raise Refused(f"{source} {season}: the saved games no longer hold any plays") from None
        return f"{source} {season}: {len(files)} games saved, no plays yet"
    record["games_in_other_divisions"] = others
    types = dict.fromkeys(COLUMNS[sport], "string")
    return put_season(source, (tag, assets, manifest), record, types, release_notes, work, out, publish, allow_drops)


# --- command line ------------------------------------------------------------------------------------------------


def plan(sources, seasons):
    """What a build run has to do: one entry per season, each source pinned to one commit."""
    jobs = []
    for source in sources:
        repo = SOURCES[source][1]
        commit = head(repo)
        with tempfile.TemporaryDirectory() as work:
            found = sorted(seasons_in(source, list_commit(repo, commit, work)[0]))
        if missing := set(seasons) - set(found):
            raise RuntimeError(f"{repo} has no {sorted(missing)}")
        jobs += [{"source": source, "season": s, "commit": commit} for s in found if not seasons or s in seasons]
    return jobs


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    commands = ap.add_subparsers(dest="command", required=True)
    p = commands.add_parser("plan")
    p.add_argument("sources", nargs="*", help="default: all four")
    p.add_argument("--seasons", nargs="*", type=int, default=[])
    p = commands.add_parser("build")
    p.add_argument("source", choices=SOURCES)
    p.add_argument("season", type=int)
    p.add_argument("--commit", help="default: the raw repository's newest")
    p.add_argument("--out", default="build/source_pbp")
    p.add_argument("--workers", type=int)
    p = commands.add_parser("refresh")
    p.add_argument("source", choices=SOURCES)
    options(p)
    p = commands.add_parser("publish")
    p.add_argument("source", choices=SOURCES)
    p.add_argument("--built", required=True, help="folder with every season's built files")
    p.add_argument("--publish", action="store_true", help="upload; without it the files are only checked")
    a = ap.parse_args()
    if a.command == "refresh":
        run_one(a, refresh_season)
    if a.command == "plan":
        if unknown := set(a.sources) - SOURCES.keys():
            ap.error(f"unknown sources {sorted(unknown)}")
        print(json.dumps(plan(a.sources or list(SOURCES), a.seasons)))
        return
    with tempfile.TemporaryDirectory() as work:
        if a.command == "build":
            out = pathlib.Path(a.out).resolve() / a.source
            out.mkdir(parents=True, exist_ok=True)
            r = build(a.source, a.season, a.commit or head(SOURCES[a.source][1]), work, str(out), a.workers)
            empty = len(r["games_without_plays"]) + len(r["games_without_page"])
            result = f"{a.source} {a.season}: {r['games']:,} games ({empty:,} without plays, {len(r['games_missing_periods'])} missing a period), {r['plays']:,} plays, {r['bytes'] / 1e6:.1f} MB, no differences"
        else:
            repo = SOURCES[a.source][1]
            commit = built_files(a.source, a.built)[0]["commit"]
            expected = seasons_in(a.source, list_commit(repo, commit, work)[0])
            result = publish(a.source, a.built, work, a.publish, expected)
    print(result)
    if summary := os.environ.get("GITHUB_STEP_SUMMARY"):
        with open(summary, "a") as f:
            f.write(f"- {result}\n")


if __name__ == "__main__":
    main()
