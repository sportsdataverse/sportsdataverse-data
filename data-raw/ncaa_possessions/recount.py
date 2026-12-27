"""Recount the possessions in the released NCAA basketball play-by-play, possessions and matchup stints.

The released counts of 2010 to 2026 end a possession at every made free throw that no other free throw or defensive
rebound follows directly, so a substitution between two throws splits a possession the shooting team keeps.
sportsdataverse-py ends it at the trip's last throw since #1988. This script applies that rule to the released plays and
takes the possessions, the stints' `n_possessions` and the columns read off a possession from them. It also fills in the
stats.ncaa.org and ESPN ids of 17 team seasons that #2148 added, in those files and the box scores.

One season at a time. `--build` first repeats the old count from the released plays and stops unless it gives the
released numbers. `--publish` uploads the files, each only while the release still holds the file it was built from.

    python recount.py mbb 2015 --build recounted      # uploads nothing
    python recount.py mbb 2015 --publish recounted
    python recount.py mbb --teams --build teams       # the 17 team seasons in the released team list
    python recount.py mbb --teams --publish teams
    python recount.py mbb --stamp                     # after the last season: refresh the releases' timestamps
"""

import argparse
import json
import shutil
import sys
import tempfile
from collections import Counter
from importlib.resources import files
from pathlib import Path
from typing import NoReturn

import polars as pl
from sportsdataverse._basketball_possession_context import NCAA_CONTEXT_SCHEMA
from sportsdataverse._rds import write_rds
from sportsdataverse.mbb.mbb_ncaa_descriptors import NCAA_PBP_ADDED_SCHEMA, add_ncaa_pbp_columns
from sportsdataverse.mbb.mbb_ncaa_game_pbp import _classify_event, _mark_transitions
from sportsdataverse.mbb.mbb_ncaa_pbp_possessions import _stamp_possessions
from sportsdataverse.mbb.mbb_ncaa_possession_seg import ncaa_mbb_possessions

sys.path.insert(0, str(Path(__file__).parents[1] / "ncaa_swapped_scores"))
from fix_scores import EXTENSIONS, download, gzip_file, released_digests, sha256, stamp, upload  # noqa: E402

#: 2027 is rebuilt daily: it is read from its pages again instead
SEASONS = range(2010, 2027)
#: play-by-play last, because the others are made from it
COUNTED = ("possessions", "matchup_stints", "pbp")
BOXES = ("team_box", "player_box")
#: what each file was built from, kept beside the new files
SOURCES = "sources.json"
#: the released list of the ESPN team of each stats.ncaa.org team season
TEAM_LIST = "ncaa_espn_team_crosswalk"
#: the team seasons that sportsdataverse-py had no id for before #2148, by the name on the page: the stats.ncaa.org id
#: (a new one every season) and the ESPN id
TEAM_IDS: dict[tuple[str, int], dict[str, tuple[str, str]]] = {
    ("mbb", 2010): {"Centenary (LA)": ("51135", "2113"), "Winston-Salem": ("51406", "2736")},
    ("mbb", 2011): {"Centenary (LA)": ("28293", "2113")},
    ("mbb", 2019): {"North Ala.": ("450905", "2453"), "California Baptist": ("451095", "2856")},
    ("mbb", 2020): {
        "North Ala.": ("486750", "2453"),
        "California Baptist": ("487001", "2856"),
        "Merrimack": ("487079", "2771"),
    },
    ("wbb", 2024): {"East Texas A&M": ("561268", "2837"), "Chicago St.": ("560675", "2130")},
    ("wbb", 2025): {
        "East Texas A&M": ("591978", "2837"),
        "Chicago St.": ("591715", "2130"),
        "Mercyhurst": ("592223", "2385"),
    },
    ("wbb", 2026): {
        "East Texas A&M": ("610014", "2837"),
        "Chicago St.": ("610273", "2130"),
        "Mercyhurst": ("610636", "2385"),
        "New Haven": ("611189", "2441"),
    },
}
GAME = "contest_id"
STAMPED = ("poss_num", "poss_team", "poss_length", "is_transition")
POSS_IDS = ("poss_team_ncaa_team_id", "poss_team_espn_team_id")
SLOTS = [f"{side}_{i}" for side in ("home", "away") for i in range(1, 6)]
NEEDED = (
    "period", "game_seconds", "home", "away", "event_team", "event_type", "event_result", "event_description",
    "event_length",
)  # fmt: skip
#: how many games are recounted at a time, to stay well inside a runner's memory
PIECE = 500


def fail(message: str) -> NoReturn:
    sys.exit(message)


def relabel_own_goals(plays: pl.DataFrame) -> pl.DataFrame:
    """An own goal after a turnover was read as a turnover. Its description still says what it was."""
    wrong = pl.col("event_description").str.contains("wrongbasket") & (pl.col("event_type") == "Turnover")
    label = _classify_event("A, 2pt wrongbasket", is_v2=True, fix_own_goals=True)[1]
    return plays.with_columns(pl.when(wrong).then(pl.lit(label)).otherwise("event_type").alias("event_type"))


def stamped(plays: pl.DataFrame, *, fix_ft_trips: bool) -> pl.DataFrame:
    """The columns `STAMPED` counted again, game by game. A game that has no possessions keeps its blanks."""
    out: dict[str, list] = {c: [] for c in STAMPED}
    for game in plays.select(GAME, *NEEDED, *STAMPED).partition_by(GAME, maintain_order=True):
        rows = game.to_dicts()
        if all(r["game_seconds"] is not None and r["poss_num"] is not None for r in rows):
            _stamp_possessions(rows, rows[0]["home"], rows[0]["away"], fix_ft_trips=fix_ft_trips)
            _mark_transitions(rows, fix_transition=True)
        for c in STAMPED:
            out[c].extend(r[c] for r in rows)
    return pl.DataFrame({c: pl.Series(c, out[c], dtype=plays.schema[c]) for c in STAMPED})


def with_team(plays: pl.DataFrame) -> pl.DataFrame:
    """The ids of the team with the ball, from the ids of the two sides."""
    ball = pl.col("poss_team")
    return plays.with_columns(
        pl.when(ball == pl.col("home"))
        .then(pl.col(f"home_{c.removeprefix('poss_team_')}"))
        .when(ball == pl.col("away"))
        .then(pl.col(f"away_{c.removeprefix('poss_team_')}"))
        .alias(c)
        for c in POSS_IDS
    )


def described(plays: pl.DataFrame, league: str) -> pl.DataFrame:
    """The columns read off the event and its possession, made again."""
    made = add_ncaa_pbp_columns(plays.with_columns(game_id=pl.col(GAME)), mens=league == "mbb")
    return made.select(plays.columns).cast(dict(plays.schema))


def possessions_of(plays: pl.DataFrame, like: pl.DataFrame) -> pl.DataFrame:
    """The possessions table of the plays, with the columns and the order of the released one."""
    made = ncaa_mbb_possessions(plays.with_columns(game_id=pl.col(GAME))).rename({"game_id": GAME})
    of_game = [
        "home_ncaa_team_id",
        "home_espn_team_id",
        "away_ncaa_team_id",
        "away_espn_team_id",
        "espn_game_id",
        "season",
    ]
    made = with_team(made.join(plays.group_by(GAME).agg(pl.col(of_game).first()), on=GAME, how="left"))
    players = (
        pl.concat(
            plays.select(
                GAME, pl.lit(s[:4]).alias("side"), name=s, id=f"{s}_player_id", clean=f"{s}_clean_name"
            ).unique()
            for s in SLOTS
        )
        .drop_nulls("name")
        .unique()
    )
    assert not players.select(GAME, "side", "name").is_duplicated().any(), "a player has two ids in one game"
    for s in SLOTS:
        slot = players.filter(side=s[:4]).select(
            GAME, **{s: "name", f"{s}_player_id": "id", f"{s}_clean_name": "clean"}
        )
        made = made.join(slot, on=[GAME, s], how="left")
    order = plays.select(GAME).unique(maintain_order=True).with_row_index("game_order")
    keys = ["game_order", "period", "poss_num"]
    return (
        made.join(order, on=GAME).sort(keys, maintain_order=True).select(like.columns).cast(dict(like.schema)).rechunk()
    )


def stint_rows(stints: list[tuple], rows: pl.DataFrame) -> list[int] | None:
    """Where each stint starts in `rows`: a run of its number of events, at its clock, with its released count."""
    period, second, number = (rows[c].to_list() for c in ("period", "game_seconds", "poss_num"))
    found, at = [], 0
    for per, first, last, events, count in stints:
        end = at + events
        if (
            events < 1
            or end > len(period)
            or not (period[at] == period[end - 1] == per and second[at] == first and second[end - 1] == last)
            or (count is not None and len(set(number[at:end]) - {None}) != count)
        ):
            return None
        found.append(at)
        at = end
    return found if at == len(period) else None


def fit_stints(listed: list[tuple], game: pl.DataFrame) -> tuple[str, pl.DataFrame, list[int]] | None:
    """The rows of a game that its stints lie on and where each starts: by the released count, or by the clock alone."""
    ways = {"exact": listed, "by the clock": [(*s[:4], None) for s in listed]}
    for way, stints in ways.items():
        for rows in (game.filter("on"), game):
            if (starts := stint_rows(stints, rows)) is not None:
                return way, rows, starts
    return None


def recounted_stints(stints: pl.DataFrame, plays: pl.DataFrame, number: pl.Series) -> tuple[pl.DataFrame, Counter]:
    """The stints with `n_possessions` counted with `number`, the new `poss_num` of `plays`.

    The released stints come from an earlier reading of the pages, so each game's stints are first laid over the
    released plays (the rows with ten players, or all of them), where the old numbers must give the released counts.
    In about one game in a hundred a few do not, because rows of one second were put in order since: there the clock
    alone has to fit. A game that fits neither way keeps its counts.
    """
    columns = ["period", "start_seconds", "end_seconds", "n_events", "n_possessions"]
    on_court = pl.all_horizontal(pl.col(SLOTS).is_not_null())
    rows = plays.select(GAME, "period", "game_seconds", "poss_num", on=on_court).with_columns(new=number)
    games = {k[0]: v for k, v in rows.partition_by(GAME, as_dict=True).items()}
    moved = set(rows.filter(pl.col("poss_num").ne_missing(pl.col("new")))[GAME])
    counts, how = [], Counter()
    for (game,), part in stints.partition_by(GAME, as_dict=True, maintain_order=True).items():
        old = part["n_possessions"].to_list()
        if game not in moved:
            how["unchanged"] += 1
            counts += old
            continue
        listed = part.select(columns).rows()
        fit = fit_stints(listed, games[game])
        if fit is None:
            how["left alone"] += 1
            print(f"stints of {game} do not fit its plays: left alone")
            counts += old
            continue
        way, mine, starts = fit
        how[way] += 1
        new = mine["new"].to_list()
        counts += [len(set(new[i : i + s[3]]) - {None}) for i, s in zip(starts, listed, strict=True)]
    return stints.with_columns(pl.Series("n_possessions", counts, dtype=stints.schema["n_possessions"])), how


def with_team_ids(table: pl.DataFrame, ids: dict[str, tuple[str, str]]) -> pl.DataFrame:
    """Fill the two ids of a side where they are empty and the side is a team of `ids`."""
    filled = []
    for at, source in enumerate(("ncaa", "espn")):
        known = {team: pair[at] for team, pair in ids.items()}
        for c in table.columns:
            if c.endswith(f"_{source}_team_id"):
                team = pl.col(c.removesuffix(f"_{source}_team_id"))
                new = team.replace_strict(known, default=None, return_dtype=pl.String).cast(table.schema[c])
                filled.append(pl.coalesce(c, new).alias(c))
    return table.with_columns(filled)


def differences(old: pl.DataFrame, new: pl.DataFrame) -> dict[str, int]:
    assert old.schema == new.schema and old.height == new.height, "another shape"
    counts = {c: int(old[c].ne_missing(new[c]).sum()) for c in old.columns}
    return {c: n for c, n in counts.items() if n}


def recount_games(plays: pl.DataFrame, possessions: pl.DataFrame, league: str) -> tuple[pl.DataFrame, pl.DataFrame]:
    """The plays and the possessions of some games. Stops unless the old rule gives the released numbers."""
    before = stamped(plays, fix_ft_trips=False)
    blank = plays["is_transition"].is_null()  # some games were released without it
    for c in STAMPED:
        differs = before[c].ne_missing(plays[c])
        if (differs & ~blank if c == "is_transition" else differs).any():
            fail(f"the old rule does not give the released {c}: recounted already, or read from its page again?")
    if wrong := differences(possessions, possessions_of(plays, possessions)):
        fail(f"the plays do not give the released possessions: {wrong}")

    fixed = relabel_own_goals(plays)
    new = with_team(fixed.with_columns(stamped(fixed, fix_ft_trips=True)))
    new = described(
        new.with_columns(pl.when(blank).then(None).otherwise("is_transition").alias("is_transition")), league
    )
    own_goal = set(plays[GAME].filter(plays["event_type"].ne_missing(fixed["event_type"])))
    for c in set(differences(plays, new)) - {*STAMPED, *POSS_IDS, *NCAA_CONTEXT_SCHEMA, "in_penalty"}:
        games = set(plays[GAME].filter(plays[c].ne_missing(new[c])))
        assert c in {*NCAA_PBP_ADDED_SCHEMA, "event_type"} and games <= own_goal, f"{c} changed"
    return new, possessions_of(new, possessions)


def recount(old: dict[str, pl.DataFrame], league: str) -> dict[str, pl.DataFrame]:
    """The three counted tables of a season."""
    plays, possessions, stints = (old[k] for k in ("pbp", "possessions", "matchup_stints"))
    games = plays[GAME].unique(maintain_order=True)
    pieces = []
    for at in range(0, len(games), PIECE):
        mine = pl.col(GAME).is_in(games[at : at + PIECE].implode())
        pieces.append(recount_games(plays.filter(mine), possessions.filter(mine), league))
    new = {"pbp": pl.concat([p for p, _ in pieces]), "possessions": pl.concat([p for _, p in pieces])}
    del pieces
    # the pieces are in the order of the released tables only if each game's rows stand together there
    assert new["pbp"].select(GAME, "game_play_number").equals(plays.select(GAME, "game_play_number")), "the plays moved"
    new["matchup_stints"], how = recounted_stints(stints, plays, new["pbp"]["poss_num"])
    changed = differences(plays, new["pbp"])
    counted = plays[GAME].filter(plays["poss_num"].ne_missing(new["pbp"]["poss_num"])).n_unique()
    print(f"possessions {possessions.height} -> {new['possessions'].height}, {counted} of {len(games)} games recounted")
    print(f"stints {dict(how)}, {differences(stints, new['matchup_stints'])}")
    print(f"plays {changed}")
    return new


def write(out: Path, stem: str, table: pl.DataFrame) -> None:
    table.write_parquet(out / f"{stem}.parquet")
    assert pl.read_parquet(out / f"{stem}.parquet").equals(table), f"{stem}: the written file differs"
    raw = out / f"{stem}.csv"
    table.write_csv(raw)
    gzip_file(raw, out / f"{stem}.csv.gz")
    raw.unlink()
    write_rds(table, out / f"{stem}.rds")


def build(league: str, season: int, out: Path, keep: Path | None) -> None:
    """Leave the season's new files in ``out`` with `sources.json`, and copies of the ones they replace in ``keep``."""
    out.mkdir(parents=True, exist_ok=True)
    ids = TEAM_IDS.get((league, season), {})
    kinds = (*BOXES, *COUNTED) if ids else COUNTED
    stems = {k: f"ncaa_{league}_{k}_{season}" for k in kinds}
    made: dict[str, dict[str, str]] = {}
    with tempfile.TemporaryDirectory() as tmp:
        src = Path(tmp)
        for kind, stem in stems.items():
            digests = released_digests(f"ncaa_{league}_{kind}")
            for name in (f"{stem}.{e}" for e in EXTENSIONS):
                if name not in digests:
                    fail(f"not on the release: {name}")
                made[name] = {"tag": f"ncaa_{league}_{kind}", "before": digests[name]}
            download(f"ncaa_{league}_{kind}", f"{stem}.parquet", src)
            if sha256(src / f"{stem}.parquet") != digests[f"{stem}.parquet"]:
                fail(f"{stem} was replaced while this ran: try again")
        old = {k: pl.read_parquet(src / f"{s}.parquet") for k, s in stems.items()}
        new = {**{k: old[k] for k in BOXES if k in old}, **recount(old, league)}
        if ids:
            for kind in ("team_box", "player_box", "possessions", "pbp"):
                filled = with_team_ids(new[kind], ids)
                print(f"{kind} ids {differences(new[kind], filled)}")
                new[kind] = filled
        if same := [k for k in stems if old[k].equals(new[k])]:
            fail(f"nothing to change in {same}")
        del old  # the season's plays take gigabytes, and writing the .rds takes more
        for kind, stem in stems.items():
            write(out, stem, new.pop(kind))
            if keep:
                keep.mkdir(parents=True, exist_ok=True)
                shutil.copy(src / f"{stem}.parquet", keep)
    for name, v in made.items():
        v["after"] = sha256(out / name)
    (out / SOURCES).write_text(json.dumps({"league": league, "season": season, "files": made}))


def build_teams(league: str, out: Path, keep: Path | None) -> None:
    """The released team list with the rows of `TEAM_IDS`, as sportsdataverse-py has them. No other row changes."""
    tag, names = f"{league}_crosswalk", [f"{TEAM_LIST}.parquet", f"{TEAM_LIST}.csv"]
    out.mkdir(parents=True, exist_ok=True)
    keep = keep or out / "released"
    keep.mkdir(parents=True, exist_ok=True)
    digests = released_digests(tag)
    for name in names:
        download(tag, name, keep)
        if sha256(keep / name) != digests[name]:
            fail(f"{name} was replaced while this ran: try again")
    old = pl.read_parquet(keep / names[0])
    package = files("sportsdataverse") / league / "data" / f"{TEAM_LIST}_{league}.csv"
    listed = pl.read_csv(package.read_bytes(), schema_overrides=dict(old.schema))
    keys = ["season", "ncaa_team"]
    wanted = [
        {"season": f"{y - 1}-{y % 100:02d}", "ncaa_team": n, "ncaa": ncaa, "espn": espn}
        for (lg, y), ids in TEAM_IDS.items()
        if lg == league
        for n, (ncaa, espn) in ids.items()
    ]
    same = (pl.col("espn_team_id") == pl.col("espn")) & (pl.col("ncaa_team_id").cast(pl.String) == pl.col("ncaa"))
    rows = listed.join(pl.DataFrame(wanted), on=keys).filter(same)
    if rows.height != len(wanted):
        fail("sportsdataverse-py lists other ids")
    if rows.join(old, on=keys).height:
        fail("the team list has them already")
    org = old.group_by("ncaa_team").agg(pl.col("ncaa_org_id").last())  # null for a school with no other season
    rows = rows.join(org, on="ncaa_team", how="left").select(old.columns)
    order = listed.select(keys).with_row_index("place")
    new = pl.concat([old, rows]).join(order, on=keys, how="left").sort("place", nulls_last=True).select(old.columns)
    assert new.join(rows, on=keys, how="anti").equals(old), "another row changed or moved"
    new.write_parquet(out / names[0])
    new.write_csv(out / names[1])
    print(f"{league}: {old.height} -> {new.height} team seasons")
    made = {n: {"tag": tag, "before": digests[n], "after": sha256(out / n)} for n in names}
    (out / SOURCES).write_text(json.dumps({"league": league, "season": None, "files": made}))


def publish(league: str, season: int | None, folder: Path) -> None:
    built = json.loads((folder / SOURCES).read_text())
    if (built["league"], built["season"]) != (league, season):
        fail(f"these files are {built['league']} {built['season']}")
    made = built["files"]
    if wrong := [n for n, v in made.items() if sha256(folder / n) != v["after"]]:
        fail(f"not the checked bytes: {wrong}")
    # all of the season or none of it: the possessions and stints are counted from the plays
    released = {tag: released_digests(tag) for tag in {v["tag"] for v in made.values()}}
    if moved := [n for n, v in made.items() if released[v["tag"]].get(n) not in (v["before"], v["after"], None)]:
        fail(f"published since the build, so not touched: {moved}")
    for n, v in made.items():
        upload(folder / n, v["before"], v["tag"])
    print(f"{league} {season}: {len(made)} files published")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("league", choices=("mbb", "wbb"))
    parser.add_argument("season", type=int, nargs="?", choices=SEASONS)
    parser.add_argument("--build", type=Path, metavar="FOLDER", help="recount a season into FOLDER")
    parser.add_argument("--keep", type=Path, metavar="FOLDER", help="with --build: copy the parquet files it replaces")
    parser.add_argument("--publish", type=Path, metavar="FOLDER", help="upload the season's files from FOLDER")
    parser.add_argument("--teams", action="store_true", help="the team list instead of a season")
    parser.add_argument("--stamp", action="store_true", help="refresh the releases' timestamps")
    args = parser.parse_args()
    if args.stamp:
        stamp(args.league, (*BOXES, *COUNTED))
    elif args.teams and args.build:
        build_teams(args.league, args.build, args.keep)
    elif args.season and args.build:
        build(args.league, args.season, args.build, args.keep)
    elif (args.teams or args.season) and args.publish:
        publish(args.league, args.season, args.publish)
    else:
        parser.error("give a season or --teams with --build or --publish, or --stamp")


if __name__ == "__main__":
    main()
