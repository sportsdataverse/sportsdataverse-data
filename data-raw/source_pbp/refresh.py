"""Refresh the current season's file on one `source_*_pbp` release.

    python data-raw/source_pbp/refresh.py <source> [--season YYYY] [--out DIR] [--publish] [--force] [--allow-drops]

1. List the raw repo at its latest commit and pick the newest season that has game files (or `--season`).
2. Stop when that season's raw files are the ones the published file was built from.
3. Download them (each checked against its git hash), build the season, compare every value with the raw files,
   and re-read the result with a second parquet reader.
4. Refuse when a published game is gone or lost a quarter of its plays (`--allow-drops` overrides).
5. With `--publish`: replace the season file, then the manifest, the timestamp and the release notes.

Any failure exits non-zero and leaves the published file in place.
"""

import argparse
import datetime
import hashlib
import json
import os
import pathlib
import re
import shutil
import subprocess
import sys
import tempfile
import time
import zoneinfo
from collections import Counter

import polars as pl
import pyarrow.parquet as pq

from build import build_season, game_id, read_raw, source_season

REPO = "sportsdataverse/sportsdataverse-data"
MAX_GAME_LOSS = 0.25
FILES_PER_CURL = 500  # takes seconds, so a curl that runs for CURL_SECONDS is stuck
CURL_SECONDS = 180

# source: (release tag, raw repo, game files, provider, league). A pattern's group is the season folder, or the
# game id when `SCHEDULES` names the league folder whose schedule files give each game its season.
SOURCES = {
    "espn_cfb": ("source_espn_cfb_pbp", "cfbfastR-cfb-raw", r"cfb/json/raw/(\d+)\.json", "ESPN", "college football"),
    "espn_nfl": ("source_espn_nfl_pbp", "nfl-raw", r"nfl/espn/raw/(\d{4})/.*", "ESPN", "the NFL"),
    "nflcom_nfl": ("source_nfl_com_pbp", "nfl-raw", r"nfl/raw/(\d{4})/.*json", "NFL.com", "the NFL"),
    "espn_nba": ("source_espn_nba_pbp", "hoopR-nba-raw", r"nba/json/raw/(\d+)\.json", "ESPN", "the NBA"),
    "nbastats_nba": (
        "source_nba_stats_pbp",
        "hoopR-nba-stats-raw",
        r"nba_stats/json/playbyplayv3/(\d{4})/.*json",
        "NBA Stats (stats.nba.com)",
        "the NBA",
    ),
    "espn_wnba": ("source_espn_wnba_pbp", "wehoop-wnba-raw", r"wnba/json/raw/(\d+)\.json", "ESPN", "the WNBA"),
    "wnbastats_wnba": (
        "source_wnba_stats_pbp",
        "wehoop-wnba-stats-raw",
        r"wnba_stats/json/playbyplayv3/(\d{4})/.*json",
        "WNBA Stats (stats.wnba.com)",
        "the WNBA",
    ),
    "espn_mbb": ("source_espn_mbb_pbp", "hoopR-mbb-raw", r"mbb/json/raw/(\d+)\.json", "ESPN", "men's college basketball"),
    "espn_wbb": ("source_espn_wbb_pbp", "wehoop-wbb-raw", r"wbb/json/raw/(\d+)\.json", "ESPN", "women's college basketball"),
    "nhl_nhl": ("source_nhl_pbp", "fastRhockey-nhl-raw", r"nhl/json/raw/(\d{4})\d+\.json", "NHL.com", "the NHL"),
    "hockeytech_pwhl": ("source_pwhl_pbp", "fastRhockey-pwhl-raw", r"pwhl/json/raw/(\d+)\.json", "HockeyTech", "the PWHL"),
    "mlbstatsapi_mlb": ("source_mlb_stats_api_pbp", "baseballr-mlb-raw", r"mlb/raw/statsapi/(\d{4})/.*", "the MLB Stats API", "MLB"),
}
SCHEDULES = {"espn_cfb": "cfb", "espn_nba": "nba", "espn_mbb": "mbb", "espn_wnba": "wnba", "espn_wbb": "wbb", "hockeytech_pwhl": "pwhl"}
END_YEAR = {"espn_nba", "nbastats_nba", "espn_mbb", "espn_wbb", "nhl_nhl", "hockeytech_pwhl"}


class Refused(Exception):
    """The new file must not replace the published one."""


def run(*cmd, tries=3, **kw):
    for attempt in range(tries):
        r = subprocess.run(cmd, capture_output=True, **kw)
        if r.returncode == 0:
            return r.stdout
        if attempt < tries - 1:
            time.sleep(5 * 3**attempt)
    raise RuntimeError(f"{' '.join(cmd[:4])} failed: {r.stderr.decode(errors='replace')[-400:]}")


def sha256(path):
    with open(path, "rb") as f:
        return hashlib.file_digest(f, "sha256").hexdigest()


# --- raw files ---------------------------------------------------------------------------------------------------


def list_raw(repo, work):
    """The raw repo's latest commit and its files as {path: git blob hash}. File contents are not fetched."""
    clone = f"{work}/clone"
    for attempt in range(3):
        shutil.rmtree(clone, ignore_errors=True)
        try:
            run(
                "git", "clone", "-q", "--depth=1", "--filter=blob:none", "--no-checkout", f"https://github.com/sportsdataverse/{repo}", clone, tries=1
            )
            break
        except RuntimeError:
            if attempt == 2:
                raise
            time.sleep(10)
    commit = run("git", "-C", clone, "rev-parse", "HEAD").decode().strip()
    tree = {}
    for line in run("git", "-C", clone, "ls-tree", "-r", "-z", "HEAD").decode().split("\0"):
        if line:
            meta, path = line.split("\t", 1)
            tree[path] = meta.split()[2]
    return commit, tree


def matches_git(path, blob):
    body = pathlib.Path(path).read_bytes()
    return hashlib.sha1(b"blob %d\0" % len(body) + body).hexdigest() == blob


def curl(repo, commit, files, raw_dir):
    """Ask for `files` once, each to its own `.part`. Returns why some may be missing, for the log."""
    config = "".join(f'url = "https://raw.githubusercontent.com/sportsdataverse/{repo}/{commit}/{f}"\noutput = "{raw_dir}/{f}.part"\n' for f in files)
    command = ["curl", "-sSf", "--compressed", "-Z", "--parallel-max", "24", "--retry", "4", "--retry-all-errors", "--max-time", "120"]
    command += ["--connect-timeout", "15", "--speed-limit", "1", "--speed-time", "30", "-K", "-"]  # 30 s without a byte is a stall: ask again
    try:
        done = subprocess.run(command, input=config.encode(), capture_output=True, timeout=CURL_SECONDS)
        return done.stderr.decode(errors="replace").strip()[-200:]
    except subprocess.TimeoutExpired as e:  # curl can wait for the rest of the job on one transfer
        return f"curl was stopped after {CURL_SECONDS} s {(e.stderr or b'').decode(errors='replace').strip()[-200:]}".strip()


def download(repo, commit, files, tree, raw_dir):
    """Download `files` into `raw_dir`; every one must match its git hash. Gives up after five rounds that bring nothing."""
    todo, why, idle = [f for f in files if not os.path.exists(f"{raw_dir}/{f}")], {}, 0
    for folder in {os.path.dirname(f) for f in todo}:
        os.makedirs(f"{raw_dir}/{folder}", exist_ok=True)
    while todo:
        before = len(todo)
        for start in range(0, before, FILES_PER_CURL):
            batch = todo[start : start + FILES_PER_CURL]
            why |= dict.fromkeys(batch, curl(repo, commit, batch, raw_dir) or "no answer from curl")
            for f in batch:
                part = f"{raw_dir}/{f}.part"
                if os.path.exists(part):
                    if matches_git(part, tree[f]):
                        os.rename(part, f"{raw_dir}/{f}")
                    else:
                        os.remove(part)
                        why[f] += ", and what arrived is not the file in git"
        todo = [f for f in todo if not os.path.exists(f"{raw_dir}/{f}")]
        idle = idle + 1 if len(todo) == before else 0
        if todo:
            message = f"{len(todo)} of {len(files)} files of {repo} did not download, e.g. {todo[0]}: {why[todo[0]]}"
            if idle == 5:
                raise RuntimeError(message)
            print(message, flush=True)
            time.sleep(10 * (idle + 1))


def seasons_of(source, commit, tree, raw_dir):
    """({season: [game files]}, [game files in no schedule])."""
    _, repo, pattern, *_ = SOURCES[source]
    found = [(m[1], path) for path in tree if (m := re.fullmatch(pattern, path))]
    if not found:
        raise RuntimeError(f"no game files in {repo}")
    seasons, unscheduled = {}, []
    if source not in SCHEDULES:
        for key, path in found:
            seasons.setdefault(int(key) + (source == "nhl_nhl"), []).append(path)
        return seasons, unscheduled
    schedules = sorted(p for p in tree if re.fullmatch(rf"{SCHEDULES[source]}/schedules/parquet/[^/]*\d{{4}}\.parquet", p))
    download(repo, commit, schedules, tree, raw_dir)
    season_by_game = {}
    for path in schedules:
        names = pq.read_schema(f"{raw_dir}/{path}").names
        column = "game_id" if "game_id" in names else "id"
        for value in pq.read_table(f"{raw_dir}/{path}", columns=[column]).column(0).to_pylist():
            season_by_game.setdefault(str(value).split(".")[0], int(path[-12:-8]))
    for key, path in found:
        if key in season_by_game:
            seasons.setdefault(season_by_game[key], []).append(path)
        else:
            unscheduled.append(path)
    return seasons, unscheduled


def fingerprint(files, tree):
    """One hash over the names and contents of the raw files a season was built from."""
    return hashlib.sha256("\n".join(f"{tree[f]} {f}" for f in sorted(files)).encode()).hexdigest()


# --- release -----------------------------------------------------------------------------------------------------


def gh_api(path, *args):
    return run("gh", "api", path, *args)


def live_release(tag):
    """The release with its assets as {name: asset}, read through the API so no cached copy is served."""
    release = json.loads(gh_api(f"repos/{REPO}/releases/tags/{tag}"))
    assets, page = {}, 1
    while True:
        batch = json.loads(gh_api(f"repos/{REPO}/releases/{release['id']}/assets?per_page=100&page={page}"))
        assets |= {a["name"]: a for a in batch if a["state"] == "uploaded"}
        if len(batch) < 100:
            return release, assets
        page += 1


def asset_sha(asset):
    return (asset.get("digest") or "").removeprefix("sha256:") if asset else None


def fetch_asset(asset, path):
    with open(path, "wb") as f:
        f.write(gh_api(f"repos/{REPO}/releases/assets/{asset['id']}", "-H", "Accept: application/octet-stream"))
    if asset_sha(asset) != sha256(path):
        raise RuntimeError(f"{asset['name']}: the download does not match GitHub's sha256")


def replace_asset(tag, path):
    """Swap one release file. The new copy is fully up and verified before the old one goes."""
    name = os.path.basename(path)
    temporary = f"{os.path.dirname(path)}/incoming_{name}"
    shutil.copyfile(path, temporary)
    run("gh", "release", "upload", tag, temporary, "-R", REPO, "--clobber")
    _, assets = live_release(tag)
    new = assets.get(f"incoming_{name}")
    if asset_sha(new) != sha256(path):
        raise RuntimeError(f"{name}: the uploaded copy does not match")
    if name in assets:
        try:
            gh_api(f"repos/{REPO}/releases/assets/{assets[name]['id']}", "-X", "DELETE")
        except RuntimeError:  # a delete whose answer was lost fails when it is tried again
            if name in live_release(tag)[1]:
                raise
    gh_api(f"repos/{REPO}/releases/assets/{new['id']}", "-X", "PATCH", "-f", f"name={name}")
    os.remove(temporary)


def finish_swaps(assets):
    """Finish a swap that an earlier run left half done, so a stopped run can't leave a file missing."""
    changed = False
    for name, asset in assets.items():
        if name.startswith("incoming_"):
            changed = True
            if name.removeprefix("incoming_") in assets:
                gh_api(f"repos/{REPO}/releases/assets/{asset['id']}", "-X", "DELETE")
            else:
                gh_api(f"repos/{REPO}/releases/assets/{asset['id']}", "-X", "PATCH", "-f", f"name={name.removeprefix('incoming_')}")
    return changed


def release_notes(source, manifest):
    tag, _, _, provider, league = SOURCES[source]
    files = manifest["files"]
    no_plays = sum(len(f["games_without_plays"]) for f in files)
    football = source in ("espn_cfb", "espn_nfl", "nflcom_nfl")
    lines = [
        f"Play-by-play for {league} as {provider} supplies it, one parquet file per season, one row per play, in the source's order.",
        "",
        f"- Seasons {files[0]['season']} to {files[-1]['season']}{', named by the year the season ends' if source in END_YEAR else ''}.",
        f"- {sum(f['plays'] for f in files):,} plays.",
        "- The current season's file is refreshed daily when the source has new games.",
        "- Column names and values are the source's own. Nested fields have dotted names, and lists are JSON text.",
        "- One column is added: `source_game_id`, the source's game id."
        + (" The source's drive fields are repeated on each play as `drive.*`." if football else ""),
    ]
    if source == "mlbstatsapi_mlb":
        lines.append("- A row is a plate appearance. Its pitches and runner events are inside `playEvents` and `runners` as JSON text.")
    lines += [
        "- A column appears only in the seasons where the source has it, so combine seasons by column name.",
        "- Nothing is repaired, reordered or modeled. For cleaned play-by-play, use the main releases.",
        "- `manifest.json` lists the source commit, sha256, game and play counts, and the games the source has no plays for"
        f" ({no_plays:,} in these seasons).",
        "",
        "The provider's own terms apply to this data. The CC BY 4.0 license here covers only SportsDataverse's compilation work,"
        " not the provider's content.",
    ]
    return "\n".join(lines) + "\n"


# --- checks ------------------------------------------------------------------------------------------------------


def plays_per_game(path):
    return Counter(pq.read_table(path, columns=["source_game_id"]).column(0).to_pylist())


def lost_plays(old, new):
    """Published games that are gone from the new file, or that lost a quarter of their plays."""
    return [f"{g} ({n} plays, now {new.get(g, 0)})" for g, n in sorted(old.items()) if new.get(g, 0) <= n * (1 - MAX_GAME_LOSS)]


def second_reader(path, report):
    """Re-read the file with polars and compare its shape and games with the build report."""
    frame = pl.read_parquet(path)
    ids = frame["source_game_id"]
    want = (report["plays"], report["columns"], 0, report["games"] - len(report["games_without_plays"]))
    got = (frame.height, frame.width, ids.null_count(), ids.n_unique())
    if got != want:
        raise RuntimeError(f"second reader sees (plays, columns, null ids, games) {got}, the build says {want}")


def merged_manifest(manifest, entry, types):
    """The manifest with `entry` as its season's record, and the column types widened where the season needs it."""
    files = sorted([f for f in manifest["files"] if f["season"] != entry["season"]] + [entry], key=lambda f: f["season"])
    known, mixed = dict(manifest["column_types"]), dict(manifest["mixed_columns"])
    for name, kind in types.items():
        if known.get(name, kind) != kind:
            mixed[name] = sorted({*mixed.get(name, []), known[name], kind})
        known[name] = kind
    empty = [s for s in manifest["seasons_without_plays"] if s != entry["season"]]
    return manifest | {"seasons_without_plays": empty, "files": files, "column_types": known, "mixed_columns": mixed}


# --- the refresh -------------------------------------------------------------------------------------------------


def note(kind, message):
    print(f"::{kind}::{message}" if os.environ.get("GITHUB_ACTIONS") else f"{kind.upper()}: {message}", flush=True)


def open_release(tag, work, publish):
    """(the release's files, its manifest), after finishing a swap that an earlier run left half done."""
    _, assets = live_release(tag)
    if publish and finish_swaps(assets):
        _, assets = live_release(tag)
    fetch_asset(assets["manifest.json"], f"{work}/manifest.json")
    return assets, json.loads(pathlib.Path(f"{work}/manifest.json").read_text())


def put_season(source, release, record, types, notes, work, out, publish, allow_drops):
    """Put a built and checked season on its release, unless published games would go. Returns a one-line result.

    `release` is (tag, assets, manifest), `types` the season's column types, and `notes` writes the release notes.
    """
    (tag, assets, manifest), season, file = release, record["season"], record["file"]
    path = f"{out}/{file}"
    old = next((f for f in manifest["files"] if f["season"] == season), None)
    if old:
        if old["file"] in assets:
            fetch_asset(assets[old["file"]], f"{work}/published.parquet")
            lost = lost_plays(plays_per_game(f"{work}/published.parquet"), plays_per_game(path))
        else:  # a run stopped between removing the old file and naming the new one: only the totals are left
            note("warning", f"{source} {season}: the season file is missing from the release")
            lost = ["season total"] if record["plays"] < old["plays"] * (1 - MAX_GAME_LOSS) else []
        if lost:
            message = f"{source} {season}: {len(lost)} published games are gone or lost plays, e.g. {lost[:5]}"
            if not allow_drops:
                raise Refused(message)
            note("warning", message)
    for name, kind in types.items():
        if manifest["column_types"].get(name, kind) != kind:
            note("warning", f"{source} {season}: column {name} is now {kind}, was {manifest['column_types'][name]}")

    manifest = merged_manifest(manifest, record, types)
    pathlib.Path(f"{out}/manifest.json").write_text(json.dumps(manifest, indent=1))
    pathlib.Path(f"{out}/notes.md").write_text(notes(source, manifest))
    now = datetime.datetime.now(zoneinfo.ZoneInfo("America/Toronto")).strftime("%Y-%m-%d %H:%M:%S %Z")
    pathlib.Path(f"{out}/timestamp.json").write_text(json.dumps({"last_updated": now}) + "\n")

    before = f"{old['games']} games, {old['plays']:,} plays" if old else "not published yet"
    same_file = asset_sha(assets.get(file)) == record["sha256"]
    result = f"{source} {season}: {record['games']} games, {record['plays']:,} plays (was {before}), {record['bytes'] / 1e6:.1f} MB"
    if same_file:
        result += ", file unchanged"
    if not publish:
        return f"{result} [dry run, nothing uploaded]"

    if not same_file:
        replace_asset(tag, path)
        replace_asset(tag, f"{out}/timestamp.json")
    replace_asset(tag, f"{out}/manifest.json")
    run("gh", "release", "edit", tag, "-R", REPO, "--notes-file", f"{out}/notes.md")
    _, assets = live_release(tag)
    wrong = [n for n, f in {"manifest.json": f"{out}/manifest.json", file: path}.items() if asset_sha(assets.get(n)) != sha256(f)]
    if wrong or any(n.startswith("incoming_") for n in assets):
        raise RuntimeError(f"{tag}: the release does not hold the new files: {wrong or 'a temporary copy is left'}")
    return f"{result} [published]"


def refresh(source, work, out, season=None, publish=False, force=False, allow_drops=False):
    """Refresh one source and return a one-line result."""
    tag, repo, *_ = SOURCES[source]
    raw_dir = f"{work}/raw"
    commit, tree = list_raw(repo, work)
    assets, manifest = open_release(tag, work, publish)
    published = {f["season"]: f for f in manifest["files"]}

    seasons, unscheduled = seasons_of(source, commit, tree, raw_dir)
    # games in no schedule carry their season inside the file, so they count as inputs until they are read
    current = season or max(seasons)
    inputs = fingerprint([*seasons.get(current, []), *unscheduled], tree)
    entry = published.get(season or max(published))
    if not force and entry and entry.get("source_files_sha256") == inputs and asset_sha(assets.get(entry["file"])) == entry["sha256"]:
        return f"{source} {entry['season']}: no change in the raw files"

    download(repo, commit, unscheduled, tree, raw_dir)
    unknown = []
    for f in unscheduled:
        year = source_season(source, json.loads(read_raw(f"{raw_dir}/{f}")))
        if year is None:
            unknown.append(game_id(f))
        else:
            seasons.setdefault(int(year), []).append(f)
    if unknown:
        note("warning", f"{source}: {len(unknown)} games have no season and are left out, e.g. {unknown[:5]}")
    if not season and max(seasons) < max(published):
        raise Refused(f"{source}: {repo} has no game files for {max(published)}, the newest published season")
    season = season or max(seasons)
    if season not in seasons:
        raise RuntimeError(f"no {season} game files in {repo}")

    download(repo, commit, seasons[season], tree, raw_dir)
    file = f"play_by_play_{season}.parquet"
    path = f"{out}/{file}"
    report = build_season(source, season, seasons[season], raw_dir, path, manifest["column_types"])
    if not report["plays"]:
        if season in published:
            raise Refused(f"{source} {season}: the raw files no longer hold any plays")
        return f"{source} {season}: {report['games']} games listed, no plays yet"
    if report["differences"]:
        raise RuntimeError(f"{source} {season}: {report['differences']} differences from the source, e.g. {report['examples']}")
    second_reader(path, report)

    record = {
        "file": file,
        "season": season,
        "games": report["games"],
        "games_without_plays": report["games_without_plays"],
        "plays": report["plays"],
        "columns": report["columns"],
        "values_compared": report["values_compared"],
        "differences": report["differences"],
        "bytes": os.path.getsize(path),
        "sha256": sha256(path),
        "season_mismatch": report["season_mismatch"],
        "plays_without_drive": report["plays_without_drive"],
        "commit": commit,
        "source_files_sha256": inputs,
    }
    return put_season(source, (tag, assets, manifest), record, report["types"], release_notes, work, out, publish, allow_drops)


def options(ap):
    ap.add_argument("--season", type=int, help="default: the newest season with game files")
    ap.add_argument("--out", default="build/source_pbp", help="folder for the built files")
    ap.add_argument("--publish", action="store_true", help="upload the result; without it nothing is changed")
    ap.add_argument("--force", action="store_true", help="rebuild although the raw files did not change")
    ap.add_argument("--allow-drops", action="store_true", help="publish although published games lost plays")


def run_one(a, refresh_source):
    """Run one source's refresh, print its result for the job log and page, and exit 1 if it failed."""
    out = pathlib.Path(a.out).resolve() / a.source
    out.mkdir(parents=True, exist_ok=True)
    started, failed = time.time(), False
    with tempfile.TemporaryDirectory() as work:
        try:
            result = refresh_source(a.source, work, str(out), a.season, a.publish, a.force, a.allow_drops)
            note("notice", f"{result}, {time.time() - started:.0f} s")
        except (Refused, RuntimeError, ValueError, KeyError) as e:
            failed, result = True, f"{a.source}: FAILED, {type(e).__name__}: {e}"
            note("error", result)
    if os.environ.get("GITHUB_STEP_SUMMARY"):
        with open(os.environ["GITHUB_STEP_SUMMARY"], "a") as f:
            f.write(f"- {result}\n")
    sys.exit(failed)


def main():
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("source", choices=SOURCES)
    options(ap)
    a = ap.parse_args()
    run_one(a, refresh)


if __name__ == "__main__":
    main()
