"""Build, check and publish college basketball and baseball tables, and correct one NHL settings file.

    python publish.py build <set> --out DIR             # build and check; uploads nothing
    python publish.py publish <set> --built DIR         # check the built files again, then upload them

The sets:

adjusted_breakdowns  opponent-adjusted team rates, one file per season, from the published schedules and team boxes
head_coaches         head coaches by season, from head_coaches.csv.gz
assistant_coaches    assistant coaches by season, from assistant_coaches.csv.gz (Wikipedia, CC BY-SA 4.0)
baseball_pitching    college baseball pitching lines added up from the plays, for the seasons without official ones
player_careers       one id per college basketball player across seasons and schools, by player_careers.py
recruits             college basketball recruiting classes, read from ESPN by recruits.py
nhl_constants        nhl_player_impact_constants.json on nhl_xg_models, from sportsdataverse-py
nba_coaches_note     no file: adds the credit for the corrected 1999-2000 NBA coaches to that release's description
baseball_splits_note no file: corrects the seasons and file counts in ncaa_baseball_situational_stats' description

A release that is already public is refused. A new one stays a draft until it holds every file. The NHL file is replaced
only while the public one is still the one this was written against. After an upload every file is compared with the hash
GitHub reports, and a run that stopped halfway can be run again.
"""

from __future__ import annotations

import argparse
import dataclasses
import gzip
import hashlib
import json
import tempfile
import time
import urllib.request
from collections.abc import Callable
from pathlib import Path

import baseball_pitching
import player_careers
import polars as pl
import pyreadr
import recruits
from sportsdataverse._rds import write_rds
from sportsdataverse.release import (
    DEFAULT_REPO,
    _GhCliError,
    _invoke_gh,
    upload_release_sidecars,
)

HERE = Path(__file__).resolve().parent
LEAGUES = ("mbb", "wbb")
NAMES = {"mbb": "NCAA men's basketball", "wbb": "NCAA women's basketball"}
LAST = 2026
#: Seasons in which a full schedule of team boxes exists.
BREAKDOWN_SEASONS = {"mbb": range(2005, LAST + 1), "wbb": range(2017, LAST + 1)}
COACH_SEASONS = {"mbb": range(2010, LAST + 1), "wbb": range(2011, LAST + 1)}
ASSISTANT_SEASONS = {"mbb": range(2013, LAST + 1), "wbb": range(2024, LAST + 1)}

PITCHING_TAG = "ncaa_baseball_player_pitching_from_pbp"
SPLITS_TAG = "ncaa_baseball_situational_stats"
#: The splits release's description when it had three seasons, and what it holds now.
SPLITS_NOTE = {
    "**3 seasons** (2024–2026) · **9 assets** · 56.0 MB · last asset written **2026-08-27**": (
        "**15 seasons** (2012–2026) · **45 assets** · 262.9 MB · last asset written **2026-12-05**"
    ),
    **{f"| `{kind}` | 3 |": f"| `{kind}` | 15 |" for kind in ("csv.gz", "parquet", "rds")},
}

NHL_TAG = "nhl_xg_models"
NHL_FILE = "nhl_player_impact_constants.json"
NHL_MANIFEST = "nhl_model_constants_meta.json"
#: The public file and manifest this replaces.
NHL_OLD = {
    NHL_FILE: "a555d465e4928c73fed162486b76adc8cf96e9d0dd963d0e7e05ca9dcb471d2a",
    NHL_MANIFEST: "e904fef193e02a028ac9edb1b80381444834d9229906907971ed75b864ef6ce6",
}


def sha256(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def fail(where: str, problems: dict[str, bool]) -> None:
    bad = [name for name, wrong in problems.items() if wrong]
    if bad:
        raise SystemExit(f"{where}: not published, failed on: {', '.join(bad)}")


# --- tables -------------------------------------------------------------------------------------------------------


def check_breakdowns(table: pl.DataFrame, league: str, season: int) -> None:
    """Raise unless a season's adjusted rates are complete and hang together."""
    stems = [c.removesuffix("_adj") for c in table.columns if c.endswith("_adj")]
    want = ["efg_off", "efg_def", "orb_def", "three_share_def"] + (["orb_off"] if league == "wbb" else [])
    values = [pl.col(f"{s}_{k}") for s in stems for k in ("raw", "adj", "shrunk")]
    fail(
        f"{league} adjusted_breakdowns {season}",
        {
            "the rates": sorted(stems) != sorted(want),
            "another season's rows": table["season"].unique().to_list() != [season],
            "a team listed twice": table["team_id"].is_duplicated().any(),
            "fewer than 330 teams": table.height < 330,
            "a missing value": sum(table.null_count().row(0)) > 0,
            "a rate outside 0 to 100": not table.select(pl.all_horizontal(e.is_between(0, 100) for e in values).all())[
                0, 0
            ],
            "a team with fewer than 10 games": table.select(pl.min_horizontal(pl.col("^.*_n$").min()))[0, 0] < 10,
            "a shrunk value farther from the mean than the adjusted one": any(
                table.select(
                    (
                        (pl.col(f"{s}_shrunk") - pl.col(f"{s}_adj").mean()).abs()
                        > (pl.col(f"{s}_adj") - pl.col(f"{s}_adj").mean()).abs() + 1e-9
                    ).any()
                )[0, 0]
                for s in stems
            ),
            "ranks out of order": any(
                not table.sort(f"{s}_rank")[f"{s}_shrunk"].is_sorted(descending=s.endswith("_off")) for s in stems
            ),
        },
    )


def check_head_coaches(table: pl.DataFrame, league: str) -> None:
    placed = pl.col("start_date").is_not_null()  # the rest are official season records, see head_coaches.py
    per_team = table.group_by("season", "team_id").agg(
        pl.col("stint_order").sort().alias("order"), pl.len(), pl.col("games").filter(placed).sum()
    )
    fail(
        f"{league}_head_coaches",
        {
            "the seasons": table["season"].unique().sort().to_list() != list(COACH_SEASONS[league]),
            "a missing coach": table.select("coach_id", "coach_name", "team", "games").null_count().sum_horizontal()[0]
            > 0,
            "a spell listed twice": table.select("season", "team_id", "stint_order").is_duplicated().any(),
            "spells not numbered from 1": per_team.filter(pl.col("order") != pl.int_ranges(1, pl.col("len") + 1)).height
            > 0,
            "wins and losses that are not the games": (table["wins"] + table["losses"] != table["games"]).any(),
            "a spell that ends before it starts": (table["end_date"] < table["start_date"]).any(),
            "a spell without dates that is not explained": table.filter(
                ~placed & ~pl.col("basis").is_in(["co_head", "unresolved"])
            ).height
            > 0,
            "a team with more than 41 games": per_team["games"].max() > 41,
            "a season with fewer than 340 teams": per_team.group_by("season").len()["len"].min() < 340,
        },
    )


def check_assistants(table: pl.DataFrame, league: str) -> None:
    per_season = table.group_by("season").agg(pl.n_unique("team_id"))
    fail(
        f"{league}_assistant_coaches",
        {
            "the seasons": table["season"].unique().sort().to_list() != list(ASSISTANT_SEASONS[league]),
            "a missing name or source": table.select("coach_name", "source_article", "source_url", "license")
            .null_count()
            .sum_horizontal()[0]
            > 0,
            "the license": table["license"].unique().to_list() != ["CC BY-SA 4.0"],
            "a source that is not a fixed Wikipedia revision": not table["source_url"]
            .str.contains(r"^https://en\.wikipedia\.org/w/index\.php\?oldid=\d+$")
            .all(),
            "a person listed twice on a team": table.select("season", "team_id", "coach_name").is_duplicated().any(),
            "markup left in a name": table["coach_name"].str.contains(r"[\[\]{}<>|=\d]").any(),
            # women's 2025-26 has no article for 49 schools
            "a season with fewer than 300 teams": per_season["team_id"].min() < 300,
        },
    )


def check_pitching(table: pl.DataFrame, season: int) -> None:
    """Raise unless a season's pitching lines hang together."""
    counts = baseball_pitching.COUNTS
    first = table.group_by("contest_id", "team").agg(pl.col("app_order").min())
    fail(
        f"{PITCHING_TAG} {season}",
        {
            "another season's rows": table["season"].unique().to_list() != [season],
            "a pitcher listed twice in a game": table.select("contest_id", "player_id").is_duplicated().any(),
            "a missing pitcher or count": table.select("contest_id", "team", "player_id", "name", "ip", *counts)
            .null_count()
            .sum_horizontal()[0]
            > 0,
            "a negative count": table.select(pl.min_horizontal(pl.col(*counts).min()))[0, 0] < 0,
            "more home runs than hits": (table["hr_a"] > table["h"]).any(),
            "innings that are not the outs": (
                table["ip"]
                != pl.select(
                    (table["outs"] // 3).cast(pl.String) + "." + (table["outs"] % 3).cast(pl.String)
                ).to_series()
            ).any(),
            "fewer than 15,000 lines": table.height < 15_000,
            "more than 0.5% of team-games without a starter": first.filter(pl.col("app_order") > 1).height
            > 0.005 * first.height,
        },
    )


def check_careers(table: pl.DataFrame, league: str, least: int = 85_000) -> None:
    """Raise unless every roster row is there once and every career could be one person's."""
    known = table.select("season", "career_id", "player_id", "player", "team_id", "team", "ncaa_org_id", "games")
    span = table.group_by("career_id").agg(
        (pl.col("season").max() - pl.col("season").min() + 1).alias("years"),
        pl.col("season").min().alias("first"),
        pl.col("season").n_unique().alias("seasons"),
    )
    seasons = table.group_by("career_id", "season").agg(
        pl.col("team_id").n_unique().alias("schools"), pl.len().alias("rows")
    )
    fail(
        f"ncaa_{league}_player_careers",
        {
            "the columns": tuple(table.columns) != player_careers.COLUMNS,
            "the seasons": table["season"].unique().sort().to_list() != list(player_careers.SEASONS),
            f"fewer than {least:,} rows": table.height < least,
            "a missing value": known.null_count().sum_horizontal()[0] > 0,
            "a player listed twice": table.select("season", "player_id").is_duplicated().any(),
            "an ESPN id that is not a number": not table["espn_athlete_id"].drop_nulls().str.contains(r"^\d+$").all(),
            "an id that is not the league letter and a player id of its first season": not table.join(
                span, on="career_id"
            )
            .filter(pl.col("season") == pl.col("first"))
            .group_by("career_id")
            .agg((pl.col("career_id").first() == league[0] + pl.col("player_id")).any().alias("ok"))["ok"]
            .all(),
            "more than 1 in 1,000 careers over more than 8 years": (span["years"] > 8).mean() > 0.001,
            "a career at two schools in one season": seasons["schools"].max() > 1,
            "more than 1 in 500 careers listed twice by a school": (
                seasons.filter(pl.col("rows") > 1)["career_id"].n_unique() > span.height / 500
            ),
            "fewer than half of the careers with a second season": (span["seasons"] > 1).mean() < 0.5,
        },
    )


def check_recruits(table: pl.DataFrame, league: str) -> None:
    """Raise unless every class is there and holds no number ESPN uses for "nobody graded this player"."""
    classes = recruits.SEASONS[league]
    linked = pl.col("espn_athlete_id").is_not_null()
    # the women's classes from 2023 on have grades and no ranks
    ranked = [s for s in classes if league == "mbb" or s <= 2022]
    top = table.filter(pl.col("rank") <= 100)
    per_class = table.group_by("season").agg(pl.len(), pl.col("grade").count().alias("graded"))
    fail(
        f"{league}_recruits",
        {
            "the columns": dict(table.schema) != recruits.SCHEMA,
            "the classes": table["season"].unique().sort().to_list() != list(classes),
            "a recruit listed twice": table["recruit_id"].is_duplicated().any(),
            "a missing name": table["player"].null_count() > 0,
            "a class of fewer than 100 players": per_class["len"].min() < 100,
            "a class with fewer than 100 graded players": per_class["graded"].min() < 100,
            "a grade outside 41 to 100": not table["grade"].drop_nulls().is_between(41, 100).all(),
            "a rank without a grade": table.filter(
                pl.any_horizontal(pl.col(*recruits.RANKS.values()).is_not_null()) & pl.col("grade").is_null()
            ).height
            > 0,
            "a class without its top 100": sorted(top["season"].unique()) != ranked
            or top.group_by("season").len()["len"].min() < 95,
            "two players ranked first": top.filter(pl.col("rank") == 1)["season"].is_duplicated().any(),
            "fewer than 90% of the top 100 with a school": top["team_id"].is_not_null().mean() < 0.9,
            "an ESPN id that is not a number": not table["espn_athlete_id"].drop_nulls().str.contains(r"^\d+$").all(),
            "an ESPN id from before they fit the box scores": table.filter(
                linked & (pl.col("season") < recruits.LINKED[league])
            ).height
            > 0,
        },
    )


def write(table: pl.DataFrame, stem: Path, kind: str, extra: dict[str, str] | None = None, csv: str = "csv") -> None:
    """The table as csv (or csv.gz), parquet and rds; ``season`` is an R integer in all three."""
    table = table.with_columns(pl.col("season").cast(pl.Int32))
    about = {"sportsdataverse_type": kind, **(extra or {})}
    text = table.write_csv().encode()
    Path(f"{stem}.{csv}").write_bytes(gzip.compress(text, mtime=0) if csv == "csv.gz" else text)
    table.write_parquet(f"{stem}.parquet", metadata=about)
    write_rds(table, f"{stem}.rds", attributes=about)


def build_breakdowns(out: Path) -> None:
    from sportsdataverse.mbb import mbb_adjusted_breakdowns

    for league, name in (("mbb", "mens"), ("wbb", "womens")):
        (out / f"{league}_adjusted_breakdowns").mkdir(parents=True)
        for season in BREAKDOWN_SEASONS[league]:
            table = mbb_adjusted_breakdowns(season, league=name).with_columns(pl.col("team_id").cast(pl.Int64))
            table = table.sort("team_id")
            check_breakdowns(table, league, season)
            stem = out / f"{league}_adjusted_breakdowns" / f"{league}_adjusted_breakdowns_{season}"
            write(table, stem, f"{NAMES[league]}: opponent-adjusted team rates")
            print(league, season, table.height, flush=True)


def build_coaches(kind: str, check: Callable[[pl.DataFrame, str], None], extra: dict[str, str]) -> Callable:
    def build(out: Path) -> None:
        both = pl.read_csv(HERE / f"{kind}.csv.gz", try_parse_dates=True, schema_overrides={"coach_id": pl.String})
        for league in LEAGUES:
            table = both.filter(pl.col("league") == league).drop("league")
            check(table, league)
            (out / f"{league}_{kind}").mkdir(parents=True)
            title = f"{NAMES[league]}: {kind.replace('_', ' ')} by season"
            write(table, out / f"{league}_{kind}" / f"{league}_{kind}", title, extra)
            print(league, kind, table.height, flush=True)

    return build


def build_pitching(out: Path) -> None:
    """Every season's lines, after measuring the method on the seasons with official lines and against the NCAA's splits."""
    folder = out / PITCHING_TAG
    folder.mkdir(parents=True)
    for season in sorted((*baseball_pitching.SEASONS, *baseball_pitching.OFFICIAL)):
        table = baseball_pitching.build(season)
        hits = baseball_pitching.against_splits(table, baseball_pitching.read(SPLITS_TAG, season))
        low = {
            "hits that differ from the NCAA's splits": hits["h"]
            < (99.9 if season in baseball_pitching.SEASONS else 99.5)
            or hits["found"] < 90
        }
        print(season, table.height, "splits", {k: round(v, 2) for k, v in hits.items()}, end=" ")
        if season in baseball_pitching.OFFICIAL:
            stats = baseball_pitching.read("ncaa_baseball_player_stats", season)
            lines = baseball_pitching.against_official(table, stats)
            low["lines that differ from the official ones"] = lines["four"] < 98.9 or lines["found"] < 99.5
            print("official", {k: round(v, 2) for k, v in lines.items()}, end="")
        print(flush=True)
        fail(f"{PITCHING_TAG} {season}", low)
        if season in baseball_pitching.SEASONS:
            check_pitching(table, season)
            kind = "NCAA baseball: pitching lines added up from the plays (not official statistics)"
            write(table, folder / f"{PITCHING_TAG}_{season}", kind, csv="csv.gz")


def build_careers(out: Path) -> None:
    for league in LEAGUES:
        table = player_careers.build(league)
        check_careers(table, league)
        tag = f"ncaa_{league}_player_careers"
        (out / tag).mkdir(parents=True)
        write(table, out / tag / tag, f"{NAMES[league]}: one id per player across seasons and schools", csv="csv.gz")
        print(tag, table.height, "rows", table["career_id"].n_unique(), "careers", flush=True)


def build_recruits(out: Path) -> None:
    for league in LEAGUES:
        table = recruits.build(league)
        check_recruits(table, league)
        tag = f"{league}_recruits"
        (out / tag).mkdir(parents=True)
        write(table, out / tag / tag, f"{NAMES[league]}: recruiting classes as ESPN lists them", csv="csv.gz")
        print(tag, table.height, "recruits", table["grade"].count(), "graded", flush=True)


WIKIPEDIA = {"source": "Wikipedia, https://en.wikipedia.org/", "license": "CC BY-SA 4.0"}
MIXED = {"source": "stats.ncaa.org, ESPN and Wikipedia, https://en.wikipedia.org/", "license": "CC BY-SA 4.0"}
TABLES: dict[str, Callable[[Path], None]] = {
    "adjusted_breakdowns": build_breakdowns,
    "head_coaches": build_coaches("head_coaches", check_head_coaches, MIXED),
    "assistant_coaches": build_coaches("assistant_coaches", check_assistants, WIKIPEDIA),
    "baseball_pitching": build_pitching,
    "player_careers": build_careers,
    "recruits": build_recruits,
}


def same_rows(table: pl.DataFrame, path: Path) -> None:
    """Raise unless the csv and the rds beside a parquet file hold the same values."""
    text = next(p for p in (path.with_suffix(".csv"), path.with_suffix(".csv.gz")) if p.exists())
    csv = pl.read_csv(text, schema=table.schema)
    r = pl.from_pandas(next(iter(pyreadr.read_r(str(path.with_suffix(".rds"))).values())))
    for name, other in (("csv", csv), ("rds", r)):
        if other.columns != table.columns or not other.cast(dict(table.schema)).equals(table):
            raise SystemExit(f"{path.stem}: the {name} and the parquet differ")


def recheck(kind: str, league: str, folder: Path) -> list[Path]:
    """Check the parquet files of a build again and hold the csv files to them; returns the files to upload."""
    for path in sorted(folder.glob("*.parquet")):
        table = pl.read_parquet(path)
        if kind == "adjusted_breakdowns":
            check_breakdowns(table, league, int(path.stem[-4:]))
        elif kind == "head_coaches":
            check_head_coaches(table, league)
        elif kind == "baseball_pitching":
            check_pitching(table, int(path.stem[-4:]))
        elif kind == "player_careers":
            check_careers(table, league)
        elif kind == "recruits":
            check_recruits(table, league)
        else:
            check_assistants(table, league)
        same_rows(table, path)
    files = sorted(p for p in folder.iterdir() if p.suffix in (".csv", ".gz", ".parquet", ".rds"))
    seasons = {"adjusted_breakdowns": len(BREAKDOWN_SEASONS.get(league, ())), "baseball_pitching": 10}.get(kind, 1)
    if len(files) != 3 * seasons:
        raise SystemExit(f"{folder.name}: {len(files)} files, expected {3 * seasons}")
    return files


def digests(assets: list[dict]) -> dict[str, str]:
    return {a["name"]: str(a["digest"]).removeprefix("sha256:") for a in assets if a["state"] == "uploaded"}


def find_draft(tag: str) -> dict | None:
    """The unfinished draft release of an earlier run, or None. Refuses a tag that is already public."""
    found, page = [], 1
    while batch := json.loads(_invoke_gh(["api", f"repos/{DEFAULT_REPO}/releases?per_page=100&page={page}"])):
        found += [r for r in batch if r["tag_name"] == tag]
        page += 1
    if any(not r["draft"] for r in found) or len(found) > 1:
        raise SystemExit(f"{tag} is already released, or has more than one draft")
    return found[0] if found else None


def compare(tag: str, held: dict[str, str], files: dict[str, str]) -> None:
    wrong = [name for name, digest in files.items() if held.get(name) != digest]
    if wrong:
        raise SystemExit(f"{tag}: {len(wrong)} files are missing or differ on the release: {', '.join(wrong)}")
    print(f"{tag}: {len(files)} files compared", flush=True)


def publish_tables(kind: str, built: Path) -> None:
    """Fill a draft of each release and make it public once it holds every file. A stopped run goes on where it was."""
    releases = f"repos/{DEFAULT_REPO}/releases"
    before = "ncaa_" if kind == "player_careers" else ""
    folders = {f"{before}{league}_{kind}": league for league in LEAGUES}
    if kind == "baseball_pitching":
        folders = {PITCHING_TAG: ""}
    ready = {tag: recheck(kind, league, built / tag) for tag, league in folders.items()}
    # one league may be out already when the run before this one stopped at the other
    public = [tag for tag in ready if is_public(tag)]
    if len(public) == len(ready):
        raise SystemExit(f"already released: {', '.join(public)}")
    for tag, files in ready.items():
        want = {f.name: sha256(f.read_bytes()) for f in files}
        if tag in public:
            compare(tag, public_files(tag), want)
            continue
        about = ["-f", f"name={tag}", "-F", f"body=@{HERE / 'notes' / tag}.md", "-f", "make_latest=false"]
        draft = find_draft(tag)
        if draft is None:
            new = ["-f", f"tag_name={tag}", "-f", "target_commitish=main", "-F", "draft=true", *about]
            draft = json.loads(_invoke_gh(["api", releases, *new]))
        assets = f"{releases}/{draft['id']}/assets?per_page=100"
        have = digests(json.loads(_invoke_gh(["api", assets])))
        for path in files:
            if have.get(path.name) != want[path.name]:
                upload(tag, path)
        upload_release_sidecars(tag, runner=_invoke_gh)
        compare(tag, digests(json.loads(_invoke_gh(["api", assets]))), want)
        _invoke_gh(["api", f"{releases}/{draft['id']}", "-X", "PATCH", "-F", "draft=false", *about, "--silent"])
        compare(tag, public_files(tag), want)


def upload(tag: str, path: Path) -> None:
    for attempt in range(3):
        try:
            _invoke_gh(["release", "upload", tag, str(path), "-R", DEFAULT_REPO, "--clobber"])
            return
        except _GhCliError:
            if attempt == 2:
                raise
            time.sleep(20 * (attempt + 1))


def public_files(tag: str) -> dict[str, str]:
    return digests(json.loads(_invoke_gh(["api", f"repos/{DEFAULT_REPO}/releases/tags/{tag}"]))["assets"])


def is_public(tag: str) -> bool:
    try:
        _invoke_gh(["api", f"repos/{DEFAULT_REPO}/releases/tags/{tag}", "--silent"])
    except _GhCliError as exc:
        if "HTTP 404" in exc.stderr:
            return False
        raise
    return True


# --- the NHL settings file ----------------------------------------------------------------------------------------


def nhl_files(manifest: dict) -> dict[str, bytes]:
    """The settings file as fastRhockey-nhl-data's ``xg_publish.py`` writes it, and the manifest naming it."""
    from sportsdataverse.nhl import nhl_player_impact_constants as module

    constants = {league: dataclasses.asdict(c) for league, c in module.LEAGUE_CONSTANTS.items()}
    body = {"module": module.__name__, "constants": constants}
    settings = (json.dumps(body, indent=2, sort_keys=True, allow_nan=False) + "\n").encode()
    commit = next(
        line.rsplit("@", 1)[1].strip()
        for line in (HERE / "requirements.txt").read_text().splitlines()
        if line.startswith("sportsdataverse ")
    )
    new = {
        "version": commit[:12],
        "source": f"sportsdataverse/sportsdataverse-py@{commit}",
        "files": {**manifest["files"], NHL_FILE: sha256(settings)},
    }
    return {NHL_FILE: settings, NHL_MANIFEST: (json.dumps(new, indent=2, sort_keys=True) + "\n").encode()}


def check_nhl(files: dict[str, bytes], old: dict) -> None:
    new = json.loads(files[NHL_FILE])["constants"]
    was = old["constants"]
    fail(
        NHL_FILE,
        {
            "the leagues": new.keys() != was.keys(),
            "the settings it lists": any(new[lg].keys() != was[lg].keys() for lg in was),
            "the wider penalty range": any(max(new[lg]["rapm_lambda_grid"]) < 40000 for lg in new),
            "the manifest": json.loads(files[NHL_MANIFEST])["files"][NHL_FILE] != sha256(files[NHL_FILE]),
        },
    )


def download(name: str, folder: Path) -> bytes:
    url = f"https://github.com/{DEFAULT_REPO}/releases/download/{NHL_TAG}/{name}"
    with urllib.request.urlopen(url, timeout=60) as r:
        data = r.read()
    (folder / name).write_bytes(data)
    return data


def check_live(held: dict[str, str], new: dict[str, bytes]) -> None:
    """Raise unless each public file is the one this replaces, or already the new one (a stopped or finished run)."""
    fail(
        NHL_TAG,
        {
            f"{name} is neither the old file nor the new one": held.get(name) not in (old, sha256(new[name]))
            for name, old in NHL_OLD.items()
        },
    )


def build_nhl(out: Path) -> None:
    live = {name: download(name, out) for name in NHL_OLD}
    files = nhl_files(json.loads(live[NHL_MANIFEST]))
    check_live({name: sha256(data) for name, data in live.items()}, files)
    check_nhl(files, json.loads(live[NHL_FILE]))
    for name, data in files.items():
        (out / name).write_bytes(data)
        print(name, sha256(data), "replaces", sha256(live[name]), flush=True)


def publish_nhl(built: Path) -> None:
    files = {name: (built / name).read_bytes() for name in NHL_OLD}
    held = public_files(NHL_TAG)
    check_nhl(files, json.loads(files[NHL_FILE]))
    check_live(held, files)
    # the manifest last: a reader that sees the new manifest finds the file it names
    for name in NHL_OLD:
        if held[name] != sha256(files[name]):
            upload(NHL_TAG, built / name)
    upload_release_sidecars(NHL_TAG, runner=_invoke_gh)
    others = {name: h for name, h in held.items() if name not in NHL_OLD and not name.startswith("timestamp")}
    compare(NHL_TAG, public_files(NHL_TAG), {**others, **{name: sha256(data) for name, data in files.items()}})


def note_nba_coaches() -> None:
    """Credit the source of the corrected 1999-2000 NBA coaches file in its release's description, once."""
    release = json.loads(_invoke_gh(["api", f"repos/{DEFAULT_REPO}/releases/tags/nba_stats_coaches"]))
    note = (HERE / "notes" / "nba_stats_coaches_2000.md").read_text(encoding="utf-8")
    if note.strip() in release["body"].replace("\r\n", "\n"):
        print("nba_stats_coaches: already credited")
        return
    with tempfile.NamedTemporaryFile("w", suffix=".md", encoding="utf-8") as body:
        body.write(release["body"].rstrip() + "\n\n" + note)
        body.flush()
        path = f"repos/{DEFAULT_REPO}/releases/{release['id']}"
        _invoke_gh(["api", "-X", "PATCH", path, "-F", f"body=@{body.name}", "--silent"])
    print("nba_stats_coaches: credited")


def splits_body(body: str) -> str:
    """The splits release's description with the seasons and counts it has now; raise when it is neither old nor new."""
    for old, new in SPLITS_NOTE.items():
        if body.count(old) + body.count(new) != 1:
            raise SystemExit(f"{SPLITS_TAG}: the description has changed, so nothing was edited: {old}")
        body = body.replace(old, new)
    return body


def note_splits() -> None:
    """Correct the seasons in the description of the NCAA's situational splits, once."""
    release = json.loads(_invoke_gh(["api", f"repos/{DEFAULT_REPO}/releases/tags/{SPLITS_TAG}"]))
    files = [a["name"] for a in release["assets"] if a["name"].startswith(SPLITS_TAG)]
    if len(files) != 45:
        raise SystemExit(f"{SPLITS_TAG}: {len(files)} files, expected 45")
    body = splits_body(release["body"])
    if body == release["body"]:
        print(f"{SPLITS_TAG}: already corrected")
        return
    with tempfile.NamedTemporaryFile("w", suffix=".md", encoding="utf-8", newline="") as f:
        f.write(body)
        f.flush()
        path = f"repos/{DEFAULT_REPO}/releases/{release['id']}"
        _invoke_gh(["api", "-X", "PATCH", path, "-F", f"body=@{f.name}", "-f", "make_latest=false", "--silent"])
    print(f"{SPLITS_TAG}: corrected")


NOTES = {"nba_coaches_note": note_nba_coaches, "baseball_splits_note": note_splits}


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("step", choices=("build", "publish"))
    ap.add_argument("set", choices=(*TABLES, "nhl_constants", *NOTES))
    ap.add_argument("--out", type=Path)
    ap.add_argument("--built", type=Path)
    a = ap.parse_args()
    if a.set in NOTES:
        if a.step == "publish":
            NOTES[a.set]()
    elif a.step == "build":
        a.out.mkdir(parents=True, exist_ok=True)
        (build_nhl if a.set == "nhl_constants" else TABLES[a.set])(a.out)
    elif a.set == "nhl_constants":
        publish_nhl(a.built)
    else:
        publish_tables(a.set, a.built)


if __name__ == "__main__":
    main()
