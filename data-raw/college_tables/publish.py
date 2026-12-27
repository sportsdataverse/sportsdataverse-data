"""Build, check and publish six college basketball tables, and correct one NHL settings file.

    python publish.py build <set> --out DIR             # build and check; uploads nothing
    python publish.py publish <set> --built DIR         # check the built files again, then upload them

The sets:

adjusted_breakdowns  opponent-adjusted team rates, one file per season, from the published schedules and team boxes
head_coaches         head coaches by season, from head_coaches.csv.gz
assistant_coaches    assistant coaches by season, from assistant_coaches.csv.gz (Wikipedia, CC BY-SA 4.0)
nhl_constants        nhl_player_impact_constants.json on nhl_xg_models, from sportsdataverse-py
nba_coaches_note     no file: adds the credit for the corrected 1999-2000 NBA coaches to that release's description

A new release is refused when its tag already exists. The NHL file is replaced only while the public one is still the
one this was written against. After an upload every file is compared with the hash GitHub reports.
"""

from __future__ import annotations

import argparse
import dataclasses
import hashlib
import json
import tempfile
import urllib.request
from collections.abc import Callable
from pathlib import Path

import polars as pl
from sportsdataverse._rds import write_rds
from sportsdataverse.release import (
    DEFAULT_REPO,
    _GhCliError,
    _invoke_gh,
    sportsdataverse_upload,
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
            # women's 2025-26 has no article for 39 schools
            "a season with fewer than 300 teams": per_season["team_id"].min() < 300,
        },
    )


def write(table: pl.DataFrame, stem: Path, kind: str, extra: dict[str, str] | None = None) -> None:
    """The table as csv, parquet and rds; ``season`` is an R integer in all three."""
    table = table.with_columns(pl.col("season").cast(pl.Int32))
    about = {"sportsdataverse_type": kind, **(extra or {})}
    table.write_csv(f"{stem}.csv")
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


WIKIPEDIA = {"source": "Wikipedia, https://en.wikipedia.org/", "license": "CC BY-SA 4.0"}
MIXED = {"source": "stats.ncaa.org, ESPN and Wikipedia, https://en.wikipedia.org/", "license": "CC BY-SA 4.0"}
TABLES: dict[str, Callable[[Path], None]] = {
    "adjusted_breakdowns": build_breakdowns,
    "head_coaches": build_coaches("head_coaches", check_head_coaches, MIXED),
    "assistant_coaches": build_coaches("assistant_coaches", check_assistants, WIKIPEDIA),
}


def recheck(kind: str, league: str, folder: Path) -> list[Path]:
    """Check the parquet files of a build again and hold the csv files to them; returns the files to upload."""
    for path in sorted(folder.glob("*.parquet")):
        table = pl.read_parquet(path)
        if kind == "adjusted_breakdowns":
            check_breakdowns(table, league, int(path.stem[-4:]))
        elif kind == "head_coaches":
            check_head_coaches(table, league)
        else:
            check_assistants(table, league)
        if pl.read_csv(path.with_suffix(".csv"), schema=table.schema).select(pl.len())[0, 0] != table.height:
            raise SystemExit(f"{path.stem}: the csv and the parquet differ")
    files = sorted(p for p in folder.iterdir() if p.suffix in (".csv", ".parquet", ".rds"))
    seasons = len(BREAKDOWN_SEASONS[league]) if kind == "adjusted_breakdowns" else 1
    if len(files) != 3 * seasons:
        raise SystemExit(f"{folder.name}: {len(files)} files, expected {3 * seasons}")
    return files


def live(tag: str) -> dict[str, str] | None:
    """The release's files as {name: sha256}, or None when there is no such release."""
    try:
        release = json.loads(_invoke_gh(["api", f"repos/{DEFAULT_REPO}/releases/tags/{tag}"]))
    except _GhCliError as exc:
        if "HTTP 404" in exc.stderr:
            return None
        raise
    return {a["name"]: str(a["digest"]).removeprefix("sha256:") for a in release["assets"]}


def confirm(tag: str, files: dict[str, str]) -> None:
    held = live(tag) or {}
    wrong = [name for name, digest in files.items() if held.get(name) != digest]
    if wrong:
        raise SystemExit(f"{tag}: {len(wrong)} files are missing or differ on the release: {', '.join(wrong)}")
    print(f"{tag}: {len(files)} files uploaded and compared", flush=True)


def publish_tables(kind: str, built: Path) -> None:
    ready = {f"{league}_{kind}": recheck(kind, league, built / f"{league}_{kind}") for league in LEAGUES}
    taken = [tag for tag in ready if live(tag) is not None]
    if taken:
        raise SystemExit(f"already released: {', '.join(taken)}")
    for tag, files in ready.items():
        create = ["release", "create", tag, "-R", DEFAULT_REPO, "--title", tag, "--latest=false"]
        _invoke_gh([*create, "--notes-file", str(HERE / "notes" / f"{tag}.md")])
        sportsdataverse_upload(files, tag)
        confirm(tag, {f.name: sha256(f.read_bytes()) for f in files})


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


def build_nhl(out: Path) -> None:
    (out / "old").mkdir(parents=True)
    old = {name: download(name, out / "old") for name in NHL_OLD}
    fail(
        NHL_TAG, {f"{name} is no longer the file this replaces": sha256(old[name]) != h for name, h in NHL_OLD.items()}
    )
    files = nhl_files(json.loads(old[NHL_MANIFEST]))
    check_nhl(files, json.loads(old[NHL_FILE]))
    for name, data in files.items():
        (out / name).write_bytes(data)
        print(name, sha256(data), flush=True)


def publish_nhl(built: Path) -> None:
    files = {name: (built / name).read_bytes() for name in NHL_OLD}
    check_nhl(files, json.loads((built / "old" / NHL_FILE).read_bytes()))
    held = live(NHL_TAG) or {}
    fail(NHL_TAG, {f"{name} is no longer the file this replaces": held.get(name) != h for name, h in NHL_OLD.items()})
    # the manifest last: a reader that sees the new manifest finds the file it names
    for name in NHL_OLD:
        _invoke_gh(["release", "upload", NHL_TAG, str(built / name), "-R", DEFAULT_REPO, "--clobber"])
    upload_release_sidecars(NHL_TAG, runner=_invoke_gh)
    others = {name: h for name, h in held.items() if name not in NHL_OLD and not name.startswith("timestamp")}
    confirm(NHL_TAG, {**others, **{name: sha256(data) for name, data in files.items()}})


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


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("step", choices=("build", "publish"))
    ap.add_argument("set", choices=(*TABLES, "nhl_constants", "nba_coaches_note"))
    ap.add_argument("--out", type=Path)
    ap.add_argument("--built", type=Path)
    a = ap.parse_args()
    if a.set == "nba_coaches_note":
        if a.step == "publish":
            note_nba_coaches()
    elif a.step == "build":
        a.out.mkdir(parents=True, exist_ok=True)
        (build_nhl if a.set == "nhl_constants" else TABLES[a.set])(a.out)
    elif a.set == "nhl_constants":
        publish_nhl(a.built)
    else:
        publish_tables(a.set, a.built)


if __name__ == "__main__":
    main()
