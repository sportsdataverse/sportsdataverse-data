"""Run from this folder: ``pytest test_college_tables.py``. The infoboxes are cut from real articles."""

import assistants
import polars as pl
import publish
import pytest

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
