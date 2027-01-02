"""Run from this folder: ``pytest test_college_tables.py``. The infoboxes are cut from real articles."""

import gzip
import json

import assistants
import baseball_pitching
import player_careers
import polars as pl
import publish
import pytest
import recruits

# The 2018-19 Fordham men
FORDHAM = """{{short description|American college basketball season}}
{{Infobox NCAA team season
  |mode=Basketball
  |team=Fordham Rams
  |head_coach=[[Jeff Neubauer]]
  |hc_year = 4th
  |assoc_coach= Rodney Crawford
  |asst_coach1=Ali Ton
  |asst_coach2=Michael DePaoli
  |asst_coach3=
  |stadium= [[Rose Hill Gymnasium]]
}}
{{2018–19 Atlantic 10 men's basketball standings}}
The '''2018–19 Fordham Rams men's basketball team''' represented [[Fordham University]]"""


def test_an_empty_field_does_not_take_the_next_line():
    box = assistants.infobox(FORDHAM)
    assert (box["assoc_coach"], box["asst_coach1"], box["asst_coach2"]) == (
        "Rodney Crawford",
        "Ali Ton",
        "Michael DePaoli",
    )
    assert "asst_coach3" not in box
    assert not assistants.is_womens(FORDHAM)


@pytest.mark.parametrize(
    ("value", "want"),
    [
        ("[[T. J. Sorrentine]]", [("T. J. Sorrentine", None, "T. J. Sorrentine")]),
        (
            "[[Joe Dooley (basketball)|Joe Dooley]] (10th Season)",
            [("Joe Dooley", "10th Season", "Joe Dooley (basketball)")],
        ),
        ("Phil Martelli, Jr.", [("Phil Martelli, Jr.", None, None)]),
        (
            '[[Bubba Wells|Charles "Bubba" Wells]]<br>Mike Waldo<br />Troy Pierce',
            [('Charles "Bubba" Wells', None, "Bubba Wells"), ("Mike Waldo", None, None), ("Troy Pierce", None, None)],
        ),
        ("Jeff Linder<br />(taking leave of absence)", [("Jeff Linder", "taking leave of absence", None)]),
        (
            'Kaci Bailey<ref name="New UCA coaches 2013">{{cite web|url=http://x|title=y}}</ref>',
            [("Kaci Bailey", None, None)],
        ),
        ("Vacant", []),
    ],
)
def test_people(value, want):
    assert assistants.people(value) == want


def coaches(kind: str) -> pl.DataFrame:
    path = publish.HERE / f"{kind}.csv.gz"
    return pl.read_csv(path, try_parse_dates=True, schema_overrides={"coach_id": pl.String})


@pytest.mark.parametrize("league", publish.LEAGUES)
def test_the_committed_tables_pass_and_a_broken_one_does_not(league):
    head = coaches("head_coaches").filter(league=league).drop("league")
    publish.check_head_coaches(head, league)
    with pytest.raises(SystemExit, match="wins and losses"):
        publish.check_head_coaches(head.with_columns(wins=pl.col("wins") + 1), league)
    with pytest.raises(SystemExit, match="spell listed twice"):
        publish.check_head_coaches(pl.concat([head, head.head(1)]), league)

    staff = coaches("assistant_coaches").filter(league=league).drop("league")
    publish.check_assistants(staff, league)
    with pytest.raises(SystemExit, match="the license"):
        publish.check_assistants(staff.with_columns(license=pl.lit("CC BY 4.0")), league)
    with pytest.raises(SystemExit, match="listed twice on a team"):
        publish.check_assistants(pl.concat([staff, staff.head(1)]), league)


def test_the_nhl_file_must_have_the_wider_range():
    manifest = {"files": {publish.NHL_FILE: "old", "nhl_in_game_wp.json": "kept"}}
    files = publish.nhl_files(manifest)
    new = publish.json.loads(files[publish.NHL_FILE])
    assert publish.json.loads(files[publish.NHL_MANIFEST])["files"]["nhl_in_game_wp.json"] == "kept"
    publish.check_nhl(files, new)
    new["constants"]["nhl"]["rapm_lambda_grid"] = [10.0, 5000.0]
    narrow = (publish.json.dumps(new) + "\n").encode()
    with pytest.raises(SystemExit, match="wider penalty range"):
        publish.check_nhl({**files, publish.NHL_FILE: narrow}, new)


class FakeGitHub:
    """Just enough of the release API to run a publish, stop it, and run it again."""

    def __init__(self, stop_after: int | None = None):
        self.releases: list[dict] = []
        self.stop_after = stop_after
        self.uploads: list[str] = []

    def find(self, tag):
        return next(r for r in self.releases if r["tag_name"] == tag)

    def __call__(self, args):
        if args[:2] == ["release", "upload"]:
            if self.stop_after is not None and len(self.uploads) >= self.stop_after:
                raise publish._GhCliError("stopped", "HTTP 500")
            path = publish.Path(args[3])
            release = self.find(args[2])
            release["assets"] = [a for a in release["assets"] if a["name"] != path.name]
            digest = "sha256:" + publish.sha256(path.read_bytes())
            release["assets"].append({"name": path.name, "digest": digest, "state": "uploaded"})
            self.uploads.append(path.name)
            return ""
        path = args[1]
        if "/tags/" in path:
            tag = path.rsplit("/", 1)[1]
            live = [r for r in self.releases if r["tag_name"] == tag and not r["draft"]]
            if not live:
                raise publish._GhCliError("missing", "HTTP 404")
            return publish.json.dumps(live[0])
        if "?per_page" in path and "/assets" not in path:
            return publish.json.dumps(self.releases if path.endswith("page=1") else [])
        if "/assets?" in path:
            return publish.json.dumps(self.releases[int(path.split("/")[-2])]["assets"])
        if "PATCH" in args:
            self.releases[int(path.rsplit("/", 1)[1])]["draft"] = False
            return ""
        tag = next(a for a in args if a.startswith("tag_name=")).removeprefix("tag_name=")
        self.releases.append({"id": len(self.releases), "tag_name": tag, "draft": True, "assets": []})
        return publish.json.dumps(self.releases[-1])


@pytest.fixture
def built(tmp_path):
    publish.TABLES["head_coaches"](tmp_path)
    return tmp_path


def test_a_stopped_publish_stays_a_draft_and_goes_on(built, monkeypatch):
    monkeypatch.setattr(publish.time, "sleep", lambda _: None)
    hub = FakeGitHub(stop_after=2)
    monkeypatch.setattr(publish, "_invoke_gh", hub)
    with pytest.raises(publish._GhCliError):
        publish.publish_tables("head_coaches", built)
    assert [r["draft"] for r in hub.releases] == [True]

    hub.stop_after = None
    publish.publish_tables("head_coaches", built)
    assert [(r["tag_name"], r["draft"]) for r in hub.releases] == [
        ("mbb_head_coaches", False),
        ("wbb_head_coaches", False),
    ]
    assert hub.uploads.count("mbb_head_coaches.csv") == 1
    with pytest.raises(SystemExit, match="already released"):
        publish.publish_tables("head_coaches", built)


def test_a_csv_that_differs_is_found(built):
    path = built / "mbb_head_coaches" / "mbb_head_coaches.csv"
    path.write_text(path.read_text().replace("Jeff Lebo", "Jeff Lebow", 1))
    with pytest.raises(SystemExit, match="the csv and the parquet differ"):
        publish.recheck("head_coaches", "mbb", built / "mbb_head_coaches")


def test_a_stopped_nhl_upload_goes_on(tmp_path, monkeypatch):
    files = publish.nhl_files({"files": {publish.NHL_FILE: "old"}})
    for name, data in files.items():
        (tmp_path / name).write_bytes(data)
    monkeypatch.setattr(publish.time, "sleep", lambda _: None)
    hub = FakeGitHub(stop_after=1)
    assets = [{"name": n, "digest": f"sha256:{h}", "state": "uploaded"} for n, h in publish.NHL_OLD.items()]
    assets.append({"name": "xg_model_5v5.json", "digest": "sha256:kept", "state": "uploaded"})
    hub.releases.append({"id": 0, "tag_name": publish.NHL_TAG, "draft": False, "assets": assets})
    monkeypatch.setattr(publish, "_invoke_gh", hub)
    with pytest.raises(publish._GhCliError):
        publish.publish_nhl(tmp_path)
    hub.stop_after = None
    publish.publish_nhl(tmp_path)
    assert hub.uploads[:2] == [publish.NHL_FILE, publish.NHL_MANIFEST]
    assert {n for n in hub.uploads if not n.startswith("timestamp")} == set(publish.NHL_OLD)

    hub.releases[0]["assets"][-1]["digest"] = "sha256:other"
    hub.releases[0]["assets"] = [a if a["name"] != publish.NHL_FILE else {**a, "digest": "sha256:x"} for a in assets]
    with pytest.raises(SystemExit, match="neither the old file nor the new one"):
        publish.publish_nhl(tmp_path)


# Two real games, cut from the published files: 2021 words a pitching change "A to p for B", 2026 "A replaces B".
GAMES = publish.HERE / "fixtures" / "baseball_pitching"


@pytest.mark.parametrize(
    ("season", "starters"), [(2021, {"Tyler Smith", "Ryan Twitchell"}), (2026, {"Jake Frohn", "Tyler Foster"})]
)
def test_pitching_lines_have_the_ncaas_hits(season, starters):
    lines = baseball_pitching.build(season, GAMES)
    splits = baseball_pitching.read(publish.SPLITS_TAG, season, GAMES)
    assert baseball_pitching.against_splits(lines, splits) == {"found": 100.0, "h": 100.0}
    assert set(lines.filter(pl.col("app_order") == 1)["name"]) == starters
    assert lines["changes_unmatched"].sum() == 0


def test_pitching_lines_equal_the_official_ones():
    lines = baseball_pitching.build(2026, GAMES)
    official = baseball_pitching.against_official(
        lines, baseball_pitching.read("ncaa_baseball_player_stats", 2026, GAMES)
    )
    assert official["found"] == official["four"] == official["bf"] == 100.0


@pytest.mark.parametrize(
    ("play", "want"),
    [
        ("WILSON, A.J.", 1),
        ("WILSON", None),  # two of them
        ("Suarez,Danny", 2),
        ("SUARES, D", 2),  # misspelled
        ("Nobody, Known", None),
    ],
)
def test_a_name_that_fits_two_men_fits_none(play, want):
    assert baseball_pitching.find(play, ["Tyler Wilson", "A.J. Wilson", "Danny Suarez"]) == want


@pytest.mark.parametrize(
    ("fielders", "text", "moved"),
    [
        # contests 1656324 and 1664964 (2019): the change is written while the changing team bats
        (["Jose Fernandez", "Abdallah Salman"], "R. Hernandez to p for J. Moore.", {"away": 1}),
        (["Chase Maddux", "Matthew Mitchell"], "MITCHELL, N. to p.", {"away": 2}),
        # a tie goes to the team in the field
        (["Chase Maddux", "Nate Mitchell"], "MITCHELL, N. to p.", {"home": 1}),
    ],
)
def test_a_change_moves_the_team_whose_pitcher_it_names(fielders, text, moved):
    listed = {"home": fielders, "away": ["Anthony Becerra", "Raul Hernandez", "Nikoh Mitchell"]}
    half = {"contest_id": "1", "outs_on_play": 0, "play_type": "walk", "description": "walked"}
    top, bottom = {**half, "batting": "away", "fielding": "home"}, {**half, "batting": "home", "fielding": "away"}
    change = {**top, "play_type": "substitution", "description": text}
    men = {("1", t): [{"name": n} for n in names] for t, names in listed.items()}
    rows, unmatched = baseball_pitching.charge(pl.DataFrame([change, top, bottom]), men)
    assert {(t, i) for _, t, i in rows} == {(t, moved.get(t, 0)) for t in listed}
    assert not any(unmatched.values())


def test_broken_pitching_lines_are_refused(tmp_path):
    lines = baseball_pitching.build(2021, GAMES)
    with pytest.raises(SystemExit, match="failed on: fewer than 15,000 lines$"):
        publish.check_pitching(lines, 2021)
    twice = pl.concat([lines, lines.head(1).with_columns(h=pl.lit(0, pl.Int64), hr_a=pl.lit(1, pl.Int64))])
    with pytest.raises(SystemExit, match="a pitcher listed twice in a game, more home runs than hits"):
        publish.check_pitching(twice, 2021)
    publish.write(lines, tmp_path / "lines_2021", "test", csv="csv.gz")
    table = pl.read_parquet(tmp_path / "lines_2021.parquet")
    publish.same_rows(table, tmp_path / "lines_2021.parquet")


def test_the_splits_description_is_corrected_once():
    old = "\n".join(["**NCAA baseball**", *publish.SPLITS_NOTE, "the rest"])
    new = publish.splits_body(old)
    assert new == "\n".join(["**NCAA baseball**", *publish.SPLITS_NOTE.values(), "the rest"])
    assert publish.splits_body(new) == new
    with pytest.raises(SystemExit, match="has changed"):
        publish.splits_body("rewritten by hand")


def careers(league: str) -> pl.DataFrame:
    """190 real careers as ``link_player_careers`` returns them."""
    path = publish.HERE / "fixtures" / "player_careers" / f"{league}.csv.gz"
    ids = dict.fromkeys(("player_id", "person_id", "espn_athlete_id"), pl.String)
    return player_careers.table(pl.read_csv(path, schema_overrides=ids))


@pytest.mark.parametrize("league", publish.LEAGUES)
def test_careers_pass_and_broken_ones_do_not(league):
    table = careers(league)
    publish.check_careers(table, league, least=400)
    assert "---" not in table["class"].to_list()
    first = pl.int_range(pl.len()) == 0
    once = table.unique("career_id", keep="first", maintain_order=True)
    twice = pl.concat([once, once.with_columns(player_id="1" + pl.col("player_id"))])
    for what, broken in {
        "fewer than 85,000 rows": None,
        "a player listed twice": pl.concat([table, table.head(1)]),
        "a missing value": table.with_columns(team=pl.when(first).then(None).otherwise("team")),
        "the seasons": table.filter(pl.col("season") < 2027),
        "an id that is not the league letter": table.with_columns(career_id="x" + pl.col("career_id")),
        "fewer than half of the careers with a second season": twice,
        "a career at two schools in one season": table.with_columns(season=pl.col("season").min().over("career_id")),
    }.items():
        with pytest.raises(SystemExit, match=what):
            publish.check_careers(*((table, league) if broken is None else (broken, league, 400)))


def test_careers_go_to_their_own_releases(tmp_path, monkeypatch):
    monkeypatch.setattr(player_careers, "build", careers)
    monkeypatch.setattr(publish.check_careers, "__defaults__", (400,))
    hub = FakeGitHub()
    monkeypatch.setattr(publish, "_invoke_gh", hub)
    publish.TABLES["player_careers"](tmp_path)
    publish.publish_tables("player_careers", tmp_path)
    assert [(r["tag_name"], r["draft"]) for r in hub.releases] == [
        ("ncaa_mbb_player_careers", False),
        ("ncaa_wbb_player_careers", False),
    ]
    assert len([name for name in hub.uploads if "careers" in name]) == 6


# ESPN's records of January 1, 2027, without addresses and scouting text: two whole classes and seven players.
RECRUITS = publish.HERE / "fixtures" / "recruits"


@pytest.fixture
def one_class(monkeypatch):
    monkeypatch.setenv("RECRUITS_RAW", str(RECRUITS))
    monkeypatch.setattr(recruits, "SEASONS", {league: range(2022, 2023) for league in publish.LEAGUES})


def test_ungraded_players_have_no_grade_and_no_rank():
    with gzip.open(RECRUITS / "odd.jsonl.gz", "rt") as lines:
        table = recruits.table([json.loads(line) for line in lines], "mbb")
    got = {r["player"]: r for r in table.iter_rows(named=True)}
    # ESPN numbers Abdul-Bassit 3rd with its "not graded" 40, and the junior college player Dauda 1st beside Wiggins
    assert (got["Jalil Abdul-Bassit"]["grade"], got["Jalil Abdul-Bassit"]["junior_college"]) == (None, True)
    assert (got["Ismaila Dauda"]["grade"], got["Ismaila Dauda"]["junior_college"]) == (67, True)
    assert table["rank"].null_count() == table.height  # seven players are no ranked class
    # five schools are marked as signed at once
    assert (got["Damen Bell-Holter"]["status"], got["Damen Bell-Holter"]["team_id"]) == ("Signed", None)
    assert got["Jabari Parker"]["team_id"] == "150"
    # the ids of the men's classes before 2014 match nobody in the box scores
    assert table["espn_athlete_id"].null_count() == table.height


def test_a_shared_rank_stays_with_the_better_grade(one_class):
    records = recruits.read("mbb", 2022)
    first = next(r for r in records if {"name": "rank", "value": 1.0} in r["attributes"] and r["grade"] > 90)
    last = next(r for r in records if 41 < r["grade"] < 70)
    last["attributes"] = [*last["attributes"], {"name": "rank", "value": 1.0}]
    top = recruits.table(records, "mbb").filter(pl.col("rank") == 1)
    assert top["recruit_id"].to_list() == [first["athlete"]["id"]]


@pytest.mark.parametrize("league", publish.LEAGUES)
def test_recruits_pass_and_broken_ones_do_not(league, one_class):
    table = recruits.build(league)
    publish.check_recruits(table, league)
    first = pl.int_range(pl.len()) == 0
    for what, broken in {
        "a recruit listed twice": pl.concat([table, table.head(1)]),
        "a missing name": table.with_columns(player=pl.when(first).then(None).otherwise("player")),
        "the classes": table.with_columns(season=pl.lit(2021, pl.Int32)),
        "a class of fewer than 100 players": table.head(99),
        "a grade outside 41 to 100": table.with_columns(
            grade=pl.when(first).then(40).otherwise("grade").cast(pl.Int32)
        ),
        "a rank without a grade": table.with_columns(grade=pl.when(first).then(None).otherwise("grade")),
        "a class without its top 100": table.filter(pl.col("rank") > 10),
        "two players ranked first": table.with_columns(
            rank=pl.when(pl.col("rank") == 2).then(1).otherwise("rank").cast(pl.Int32)
        ),
        "fewer than 90% of the top 100 with a school": table.with_columns(team_id=pl.lit(None, pl.String)),
        "the columns": table.with_columns(zip_code=pl.lit("1")),
    }.items():
        with pytest.raises(SystemExit, match=what):
            publish.check_recruits(broken, league)


def test_a_class_with_a_record_missing_stops_the_capture(monkeypatch):
    pages = {1: {"pageCount": 1, "count": 2, "items": [{"$ref": "a"}]}}
    monkeypatch.setattr(recruits, "get", lambda url: pages[1] if "page=1" in url else {})
    with pytest.raises(SystemExit, match="1 records, ESPN counts 2"):
        recruits.capture("mbb", 2026)


def test_recruits_go_to_their_own_releases(tmp_path, monkeypatch, one_class):
    hub = FakeGitHub()
    monkeypatch.setattr(publish, "_invoke_gh", hub)
    publish.TABLES["recruits"](tmp_path)
    publish.publish_tables("recruits", tmp_path)
    assert [(r["tag_name"], r["draft"]) for r in hub.releases] == [("mbb_recruits", False), ("wbb_recruits", False)]
    assert len([name for name in hub.uploads if "recruits" in name]) == 6
