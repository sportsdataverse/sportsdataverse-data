"""Tests on real saved pages of stats.ncaa.org, read from the raw repositories at fixed commits.

python -m unittest discover -s data-raw/source_pbp
"""

import json
import pathlib
import re
import shutil
import tempfile
import unittest
from unittest import mock

import polars as pl
import pyarrow as pa
import pyarrow.parquet as pq

import ncaa
import refresh
from ncaa_check import differences
from ncaa_pages import BASEBALL, BASKETBALL, COLUMNS, FOOTBALL, Layout, is_play, missing_periods, rows

COMMITS = {
    "ncaa_mbb": "51d9d3911779ac121f1ec602127fd84f240699cb",
    "ncaa_wbb": "bf35728157970480aa71949844829e39705ac0ba",
    "ncaa_baseball": "881cb494974d3bc507f9fb458ea3fa9050cbd01c",
    "ncaa_mfb": "2b6a5d41f280698aaa19047c6bf1ce04092ccaba",
}
# source: {saved game: (git hash, rows, plays)}, counted on December 26, 2026. Two of them are pages without plays.
GAMES = {
    "ncaa_mbb": {
        "mbb/raw/2010/1108380.json.gz": ("2bed7d8ccad491ec8a671c0e7bce5e519a286493", 470, 468),
        "mbb/raw/2011/848097.json.gz": ("269351c7d1ae3a38b0363ee94c49ddb019b06ef5", 206, 204),  # carriage returns inside cells
        "mbb/raw/2013/742504.json.gz": ("40c779fd0cb45bd4c3ace0471711e1eeb225d95c", 368, 366),
        "mbb/raw/2027/6659130.json.gz": ("1a0131d17e6e3d773553feccfe56008435a3b133", 554, 554),
    },
    "ncaa_wbb": {
        "wbb/raw/2014/549684.json.gz": ("905cd3bc15ab97d69951f5cf7f1e4d64f4ea6737", 488, 486),  # a page of garbled bytes
        "wbb/raw/2019/1633626.json.gz": ("6b959b418ac14b35d8e8651c88cbe9498cafd62a", 517, 513),
        "wbb/raw/2027/6660199.json.gz": ("02dce7cfa44b10803c6cca720f592773cf2b1237", 552, 552),
    },
    "ncaa_baseball": {
        "ncaa/raw/2012/758301.json.gz": ("33e93c61548e0302dfc5507e61537e8615817479", 105, 96),
        "ncaa/raw/2013/680278.json.gz": ("5809ecf407feddfee3dda058f8763e82c8d7d219", 9, 0),
        "ncaa/raw/2026/6438072.json.gz": ("55d84e4912cd36bece1279f66201385ded0ea919", 0, 0),
        "ncaa/raw/2026/6538508.json.gz": ("844e556a3ae05ddf477957f81cad7aefeeb67793", 107, 98),
    },
    "ncaa_mfb": {
        "mfb/raw/2014/688921.json.gz": ("8c90ed4113e86dac76a65b4750a7be78431dc43d", 190, 190),
        "mfb/raw/2022/2082019.json.gz": ("777f834b1ab23545adc58967120db947d83ba3cf", 226, 226),
        "mfb/raw/2022/2083015.json.gz": ("7381e9b91fe0443f4780f8a53223b44966fc6f28", 0, 0),
        "mfb/raw/2027/6620120.json.gz": ("36078bbf8d91097c7436ff066bd6de55236a0d5b", 224, 224),
    },
}
SCHEDULES = {
    "ncaa/schedule_master/parquet/2013.parquet": "34931c03cf04b735e0543f3eaeaf35444e7e57f7",
    "ncaa/schedule_master/parquet/2026.parquet": "5661d030de03ec042a4f353cc10b180ec1fef3f7",
}
OTHER_DIVISION = "ncaa/raw/2026/6438072.json.gz"


def tree(source):
    return {path: blob for path, (blob, *_) in GAMES[source].items()} | (SCHEDULES if source == "ncaa_baseball" else {})


class Pages(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        folder = tempfile.TemporaryDirectory()
        cls.addClassCleanup(folder.cleanup)
        cls.dir = folder.name
        for source in GAMES:
            refresh.download(ncaa.SOURCES[source][1], COMMITS[source], list(tree(source)), tree(source), cls.dir)

    def page(self, path):
        return ncaa.read_page(f"{self.dir}/{path}")

    def build(self, source, season, out):
        """Build a season from the few games above instead of the whole repository."""
        with (
            mock.patch.object(ncaa, "list_commit", lambda repo, commit, work: (tree(source), "2026-12-26")),
            tempfile.TemporaryDirectory() as work,
        ):
            return ncaa.build(source, season, COMMITS[source], work, str(out), 2)

    def test_both_readers_agree_on_every_page(self):
        for source, games in GAMES.items():
            sport = ncaa.SOURCES[source][2]
            for path, (_, count, plays) in games.items():
                if path == OTHER_DIVISION:
                    continue
                with self.subTest(path):
                    found = list(rows(sport, self.page(path)))
                    self.assertEqual((len(found), sum(map(is_play, found))), (count, plays))
                    self.assertLessEqual({k for r in found for k in r}, set(COLUMNS[sport]))
                    stored = [{c: r.get(c) for c in COLUMNS[sport]} for r in found]
                    self.assertEqual(differences(sport == FOOTBALL, stored, self.page(path)), [])

    def test_cells_are_what_the_page_shows(self):
        basketball = list(rows(BASKETBALL, self.page("mbb/raw/2027/6659130.json.gz")))
        self.assertEqual((basketball[2]["Time"], basketball[2]["both_text"], basketball[2]["period"]), ("20:00:00", "game start", "1st Half"))
        first = {"team_1": "Le Moyne", "team_2": "Niagara", "Time": "19:32:00", "Score": "0-0", "team_2_text": None}
        first |= {"team_1_text": "Khalil Williams, 2pt jumpshot   missed", "team_1_bold": "Khalil Williams,"}
        self.assertLessEqual(first.items(), basketball[5].items())
        older = list(rows(BASKETBALL, self.page("wbb/raw/2019/1633626.json.gz")))
        self.assertIn("End of 1st Period", [r.get("both_text") for r in older if not is_play(r)])
        baseball = list(rows(BASEBALL, self.page("ncaa/raw/2012/758301.json.gz")))
        want = {"period": "1st Inning", "section": "tbody", "team_1": "Brown", "team_2": "FIU", "Score": "2-0", "team_2_text": None}
        self.assertLessEqual((want | {"team_1_text": "DiBiase, M homered to right field, 2 RBI Tyler, G scored."}).items(), baseball[2].items())
        football = next(rows(FOOTBALL, self.page("mfb/raw/2027/6620120.json.gz")))
        self.assertEqual(
            football,
            {
                "period": "1st Quarter",
                "situation": "1st & 10 at APP35",
                "text": "(15:00) London,James kickoff 65 yards to the CLT00, Touchback.",
                "drive.class": "non_scoring_play",
                "drive.team": "Charlotte",
                "drive.result": "PUNT",
                "drive.detail": "15:00,CLT25, 3 plays, 5 yards, 01:17",
                "drive.score": "0 - 0",
            },
        )

    def test_a_changed_page_stops_the_reader(self):
        basketball, football = self.page("mbb/raw/2027/6659130.json.gz"), self.page("mfb/raw/2027/6620120.json.gz")
        changes = {
            "renamed column": (BASKETBALL, basketball.replace(">Score</th>", ">Total</th>")),
            "cut short": (BASKETBALL, basketball[: basketball.index("End of") if "End of" in basketball else len(basketball) // 2]),
            "error page": (BASKETBALL, "<html><body><h2>Access Denied</h2></body></html>"),
            "every table renamed": (BASKETBALL, basketball.replace('class="table"', 'class="plays"').replace("card-body", "card-plays")),
            "text beside the cells": (BASKETBALL, basketball.replace("<tbody>", "<tbody>Timeout", 1)),
            "every quarter renamed": (FOOTBALL, football.replace("drives", "x").replace("h1>", "h2>").replace("h5", "h6")),
            "text beside a play": (FOOTBALL, football.replace("Touchback.</br>\n", "Touchback.</br></span>Fumble<span>\n", 1)),
            "text between plays": (FOOTBALL, re.sub(r"(</span>\s*</div>\s*</br>)", r"\1Timeout", football, count=1)),
            "extra cell": (BASKETBALL, basketball.replace("<td>19:58:00</td>", "<td>19:58:00</td><td>x</td>", 1)),
            "renamed card": (BASKETBALL, basketball.replace('class="card table-responsive"', 'class="card"', 1)),
            "renamed quarter": (FOOTBALL, football.replace('<div class="drives">', '<div class="drive-list">', 1)),
            "new drive class": (FOOTBALL, football.replace('<h5 class="non_scoring_play">', '<h5 class="other">', 1)),
            "third span in a play": (FOOTBALL, football.replace("Touchback.</br>\n", "Touchback.</br></span><span>\n", 1)),
        }
        for name, (sport, page) in changes.items():
            with self.subTest(name):
                self.assertFalse(page in (basketball, football), "the page was not changed")
                with self.assertRaises(Layout):
                    list(rows(sport, page))

    def test_names_the_periods_a_page_lacks(self):
        basketball, football = self.page("mbb/raw/2027/6659130.json.gz"), self.page("mfb/raw/2027/6620120.json.gz")
        self.assertEqual((missing_periods(BASKETBALL, basketball), missing_periods(FOOTBALL, football)), (0, 0))
        basketball = basketball[: basketball.rindex('<div class="card table-responsive">')] + "</html>"
        football = football[: football.rindex("<div", 0, football.rindex("<h1>"))] + "</html>"
        self.assertEqual((missing_periods(BASKETBALL, basketball), missing_periods(FOOTBALL, football)), (1, 1))

    def test_build_leaves_out_and_names_games_without_plays(self):
        with tempfile.TemporaryDirectory() as out:
            record = self.build("ncaa_mfb", 2021, out)  # the 2022 folder is the season that started in 2021
            self.assertEqual((record["games"], record["plays"], record["rows"], record["differences"]), (2, 226, 226, 0))
            self.assertEqual((record["games_without_plays"], record["games_without_page"]), (["2083015"], []))
            frame = pl.read_parquet(f"{out}/play_by_play_2021.parquet")
            self.assertEqual(frame["source_game_id"].unique().to_list(), ["2082019"])
            self.assertEqual(json.loads(pathlib.Path(out, "2021.json").read_text()), record)

    def test_build_keeps_division_one_baseball_only(self):
        with tempfile.TemporaryDirectory() as out:
            record = self.build("ncaa_baseball", 2026, out)
            self.assertEqual((record["games"], record["games_in_other_divisions"], record["plays"]), (1, 1, 98))
        with self.assertRaisesRegex(RuntimeError, "in no schedule"):
            ncaa.division_one(["ncaa/raw/2026/1.json.gz"], f"{self.dir}/ncaa/schedule_master/parquet/2026.parquet")

    def test_a_season_without_any_play_is_refused(self):
        with tempfile.TemporaryDirectory() as out, self.assertRaisesRegex(RuntimeError, "no plays"):
            self.build("ncaa_baseball", 2013, out)

    def test_check_catches_damage(self):
        path = f"{self.dir}/mbb/raw/2010/1108380.json.gz"
        with tempfile.TemporaryDirectory() as out:
            self.build("ncaa_mbb", 2010, out)
            table = pq.read_table(f"{out}/play_by_play_2010.parquet")

        def found(changed):
            stored = [{k: v for k, v in r.items() if k != "source_game_id"} for r in changed.to_pylist()]
            return ncaa.check_game((BASKETBALL, path, stored))

        def with_cell(name, row, value):
            values = table[name].to_pylist()
            self.assertNotEqual(values[row], value)
            values[row] = value
            return table.set_column(table.schema.get_field_index(name), name, pa.array(values, pa.string()))

        self.assertEqual(found(table), [])
        self.assertEqual(len(ncaa.check_game((BASKETBALL, f"{self.dir}/mbb/raw/2027/6659130.json.gz", []))), 1)
        event = next(i for i, v in enumerate(table["team_1_text"].to_pylist()) if v)
        damaged = {
            "changed": with_cell("team_1_text", event, "x"),
            "blanked": with_cell("team_1_text", event, None),
            "other side": with_cell("team_2_text", event, "x"),
            "score": with_cell("Score", event, "99-0"),
            "period": with_cell("period", event, "2nd Half"),
            "invented bold": with_cell("both_bold", event, "x"),
            "dropped": table.slice(0, table.num_rows - 1),
            "repeated": pa.concat_tables([table, table.slice(table.num_rows - 1)]),
            "swapped": table.take([1, 0, *range(2, table.num_rows)]),
            "no rows": table.slice(0, 0),
        }
        for name, changed in damaged.items():
            with self.subTest(name):
                self.assertGreater(len(found(changed)), 0)

    def test_check_catches_a_drive_field_in_the_wrong_column(self):
        page = self.page("mfb/raw/2027/6620120.json.gz")
        stored = list(rows(FOOTBALL, page))
        self.assertEqual(differences(True, stored, page), [])
        for row in stored:
            row["drive.detail"], row["drive.result"] = f"{row['drive.result']} {row['drive.detail']}", None
        self.assertEqual(len(differences(True, stored, page)), len(stored))


class FakeRelease:
    """The release calls `publish` makes. `drop` never arrives; the run stops before upload number `stop_before`."""

    def __init__(self, drop=None, stop_before=None):
        self.drop, self.stop_before, self.release, self.assets, self.uploads = drop, stop_before, None, {}, 0
        self.others = []

    def run(self, *cmd, **_):
        if cmd[:2] == ("gh", "api"):
            return self.gh_api(*cmd[2:])
        assert cmd[:3] == ("gh", "release", "upload") and refresh.REPO in cmd and self.release["draft"]
        self.uploads += 1
        if self.uploads == self.stop_before:
            raise RuntimeError("stopped")
        if pathlib.Path(cmd[4]).name != self.drop:
            self.assets[pathlib.Path(cmd[4]).name] = refresh.sha256(cmd[4])

    def gh_api(self, path, *args):
        if "/assets" in path:
            return json.dumps([{"name": n, "digest": f"sha256:{s}", "state": "uploaded"} for n, s in self.assets.items()])
        if args:  # create the draft, or change it
            sent = dict(a.split("=", 1) for a in args if "=" in a)
            assert sent["make_latest"] == "false" and (self.release is None) == ("PATCH" not in args)
            self.release = {"id": 1, "tag_name": "", **(self.release or {}), **sent, "draft": sent["draft"] == "true"}
            self.release["body"] = pathlib.Path(sent["body"].removeprefix("@")).read_text()
            return json.dumps(self.release)
        return json.dumps(self.others + ([self.release] if self.release else []))


class Publish(unittest.TestCase):
    """Uses two real football seasons, 2013 and 2014, built from one game and renamed to sit side by side."""

    @classmethod
    def setUpClass(cls):
        folder = tempfile.TemporaryDirectory()
        cls.addClassCleanup(folder.cleanup)
        cls.built = pathlib.Path(folder.name, "built")
        cls.built.mkdir()
        source = "ncaa_mfb"
        with mock.patch.object(ncaa, "list_commit", lambda repo, commit, work: (tree(source), "2026-12-26")), tempfile.TemporaryDirectory() as work:
            record = ncaa.build(source, 2013, COMMITS[source], work, str(cls.built), 1)
        shutil.copyfile(cls.built / record["file"], cls.built / "play_by_play_2014.parquet")
        (cls.built / "2014.json").write_text(json.dumps(record | {"season": 2014, "file": "play_by_play_2014.parquet"}))

    def publish(self, release, really=True, built=None, expected=(2013, 2014)):
        with mock.patch.multiple(ncaa, run=release.run, gh_api=release.gh_api), tempfile.TemporaryDirectory() as work:
            return ncaa.publish("ncaa_mfb", str(built or self.built), work, really, expected)

    def test_publishes_every_file_once(self):
        release = FakeRelease()
        self.assertIn("nothing uploaded", self.publish(release, really=False))
        self.assertIsNone(release.release)
        self.assertIn("[published]", self.publish(release))
        self.assertEqual(sorted(release.assets), ["manifest.json", "play_by_play_2013.parquet", "play_by_play_2014.parquet", "timestamp.json"])
        self.assertFalse(release.release["draft"])
        self.assertIn("Seasons 2013 to 2014, named by the year the season starts.", release.release["body"])
        self.assertIn("refreshed daily", release.release["body"])
        with self.assertRaisesRegex(refresh.Refused, "already published"):
            self.publish(release)

    def test_refuses_a_public_release_listed_after_a_draft(self):
        release = FakeRelease()
        release.others = [{"tag_name": "source_ncaa_mfb_pbp", "draft": d, "id": i} for i, d in enumerate([True, False])]
        with self.assertRaisesRegex(refresh.Refused, "already published"):
            self.publish(release)
        release.others[1]["draft"] = True
        with self.assertRaisesRegex(refresh.Refused, "2 drafts"):
            self.publish(release)
        self.assertEqual(release.uploads, 0)

    def test_stays_a_draft_when_a_file_is_missing(self):
        release = FakeRelease(drop="play_by_play_2014.parquet")
        with self.assertRaisesRegex(RuntimeError, "stays a draft"):
            self.publish(release)
        self.assertTrue(release.release["draft"])

    def test_a_stopped_upload_continues(self):
        release = FakeRelease(stop_before=2)
        with self.assertRaisesRegex(RuntimeError, "stopped"):
            self.publish(release)
        self.assertTrue(release.release["draft"])
        release.release["body"] = "notes of other files"
        self.publish(release)
        self.assertIn("Seasons 2013 to 2014", release.release["body"])
        # one before the stop, the stopped one, then the three that were left
        self.assertEqual((release.uploads, release.release["draft"]), (5, False))

    def test_refuses_files_that_are_not_the_checked_ones(self):
        def changed(edit):
            folder = tempfile.TemporaryDirectory()
            self.addCleanup(folder.cleanup)
            built = pathlib.Path(folder.name, "built")
            shutil.copytree(self.built, built)
            edit(built)
            return built

        def other_commit(built):
            record = json.loads((built / "2014.json").read_text())
            (built / "2014.json").write_text(json.dumps(record | {"commit": "0" * 40}))

        cases = {
            "not the file": lambda b: (b / "play_by_play_2014.parquet").write_bytes(b"x"),
            "different commits": other_commit,
            "no built files": lambda b: [p.unlink() for p in b.glob("*.json")],
        }
        for message, edit in cases.items():
            with self.subTest(message), self.assertRaisesRegex(refresh.Refused, message):
                self.publish(FakeRelease(), built=changed(edit))
        with self.assertRaisesRegex(refresh.Refused, "but ncaa-mfb-football-raw has"):
            self.publish(FakeRelease(), expected=(2013, 2014, 2015))


class LiveRelease:
    """A published release held in a folder: the calls a refresh makes to read and swap its files."""

    def __init__(self, folder):
        self.folder, self.uploads, self.notes = pathlib.Path(folder), [], None

    def live_release(self, tag):
        return {}, {p.name: {"id": p.name, "name": p.name, "digest": f"sha256:{refresh.sha256(p)}"} for p in self.folder.iterdir()}

    def fetch_asset(self, asset, path):
        shutil.copyfile(self.folder / asset["name"], path)

    def replace_asset(self, tag, path):
        self.uploads.append(pathlib.Path(path).name)
        shutil.copyfile(path, self.folder / self.uploads[-1])

    def gh_api(self, path, _, method, *fields):
        """Delete or rename a file, as the end of a stopped swap needs."""
        file = self.folder / path.rsplit("/", 1)[1]
        self.uploads.append(f"{method} {file.name}")
        file.rename(self.folder / fields[1].removeprefix("name=")) if method == "PATCH" else file.unlink()

    def run(self, *cmd, **_):
        assert cmd[:3] == ("gh", "release", "edit")
        self.notes = pathlib.Path(cmd[-1]).read_text()


class Refresh(unittest.TestCase):
    """The real football folder 2022 (season 2021) with one game saved, and later with a second one."""

    PLAYS, EMPTY = "mfb/raw/2022/2082019.json.gz", "mfb/raw/2022/2083015.json.gz"
    LATER = "mfb/raw/2027/6620120.json.gz"

    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.dir = pathlib.Path(folder.name)
        (self.dir / "live").mkdir()
        self.release = LiveRelease(self.dir / "live")
        self.saved = tree("ncaa_mfb")
        # published so far: season 2021 with one game that has plays
        start = {"source": "ncaa_mfb", "seasons_without_plays": [], "files": [], "column_types": {}, "mixed_columns": {}}
        (self.dir / "live/manifest.json").write_text(
            json.dumps(start | {"files": [{"season": 2020, "plays": 1, "games_without_plays": [], "file": "x"}]})
        )
        self.assertIn("[published]", self.refresh([self.PLAYS]))
        self.release.uploads.clear()

    def refresh(self, games, source="ncaa_mfb", **options):
        listing = {g: self.saved[g] for g in games}
        real = {n: getattr(self.release, n) for n in ("live_release", "fetch_asset", "replace_asset", "gh_api", "run")}
        with (
            mock.patch.multiple(refresh, **real),
            mock.patch.multiple(ncaa, head=lambda repo: COMMITS[source], list_commit=lambda repo, commit, work: (listing, "2026-12-27")),
            mock.patch.object(ncaa, "release_notes", lambda source, manifest: json.dumps([f["season"] for f in manifest["files"]])),
            # `download` runs curl through its own module, so only the release calls are replaced
            tempfile.TemporaryDirectory() as work,
            tempfile.TemporaryDirectory() as out,
        ):
            return ncaa.refresh_season(source, work, out, **{"publish": True} | options)

    def manifest(self):
        return json.loads((self.dir / "live/manifest.json").read_text())

    def test_nothing_happens_when_no_game_changed(self):
        self.assertIn("no change", self.refresh([self.PLAYS]))
        self.assertEqual(self.release.uploads, [])

    def test_a_dry_run_uploads_nothing(self):
        self.assertIn("[dry run, nothing uploaded]", self.refresh([self.PLAYS, self.EMPTY], publish=False))
        self.assertEqual(self.release.uploads, [])

    def test_a_new_game_without_plays_changes_the_manifest_only(self):
        self.assertIn("file unchanged [published]", self.refresh([self.PLAYS, self.EMPTY]))
        self.assertEqual(self.release.uploads, ["manifest.json"])
        self.assertEqual(self.manifest()["files"][-1]["games_without_plays"], ["2083015"])

    def test_a_new_season_starts_with_its_first_plays(self):
        self.assertIn("ncaa_mfb 2026: 1 games, 224 plays (was not published yet)", self.refresh([self.PLAYS, self.LATER]))
        self.assertEqual(self.release.uploads, ["play_by_play_2026.parquet", "timestamp.json", "manifest.json"])
        self.assertEqual([f["season"] for f in self.manifest()["files"]], [2020, 2021, 2026])
        self.assertEqual(self.release.notes, "[2020, 2021, 2026]")
        self.release.uploads.clear()
        with self.assertRaisesRegex(refresh.Refused, "no games for 2026"):
            self.refresh([self.PLAYS])
        self.assertEqual(self.release.uploads, [])

    def test_a_new_season_without_plays_waits(self):
        self.saved["mfb/raw/2023/2083015.json.gz"] = self.saved[self.EMPTY]
        with mock.patch.object(ncaa, "download", lambda repo, commit, files, listing, raw: self.save_empty(raw, files)):
            self.assertIn("2022: 1 games saved, no plays yet", self.refresh([self.PLAYS, "mfb/raw/2023/2083015.json.gz"]))
        self.assertEqual(self.release.uploads, [])

    def save_empty(self, raw, files):
        """The empty 2022 page, standing in for the first game of a new season."""
        refresh.download("ncaa-mfb-football-raw", COMMITS["ncaa_mfb"], [self.EMPTY], self.saved, raw)
        pathlib.Path(raw, files[0]).parent.mkdir(parents=True)
        shutil.copyfile(pathlib.Path(raw, self.EMPTY), pathlib.Path(raw, files[0]))

    def test_a_stopped_swap_is_finished_but_not_by_a_dry_run(self):
        file, waiting = (self.dir / "live" / n for n in ("play_by_play_2021.parquet", "incoming_play_by_play_2021.parquet"))
        file.rename(waiting)
        self.assertIn("[dry run, nothing uploaded]", self.refresh([self.PLAYS], publish=False))
        self.assertEqual((self.release.uploads, waiting.exists()), ([], True))
        self.assertIn("no change", self.refresh([self.PLAYS]))
        self.assertEqual((self.release.uploads, file.exists()), (["PATCH incoming_play_by_play_2021.parquet"], True))

    def test_a_season_file_that_is_not_the_manifests_is_replaced(self):
        file = self.dir / "live/play_by_play_2021.parquet"
        good = file.read_bytes()
        pq.write_table(pq.read_table(file), file, compression="none")
        self.assertIn("[published]", self.refresh([self.PLAYS]))
        self.assertEqual(self.release.uploads, ["play_by_play_2021.parquet", "timestamp.json", "manifest.json"])
        self.assertEqual(file.read_bytes(), good)

    def test_force_rebuilds_and_season_picks_an_older_one(self):
        self.release.notes = None
        self.assertIn("file unchanged [published]", self.refresh([self.PLAYS], force=True))
        self.assertEqual((self.release.uploads, self.release.notes), (["manifest.json"], "[2020, 2021]"))
        self.assertIn("ncaa_mfb 2021: no change", self.refresh([self.PLAYS, self.LATER], season=2021))

    def test_an_upload_that_did_not_arrive_fails(self):
        with mock.patch.object(self.release, "replace_asset", lambda tag, path: None):
            with self.assertRaisesRegex(RuntimeError, "does not hold the new files: .'manifest.json', 'play_by_play_2026.parquet'"):
                self.refresh([self.PLAYS, self.LATER])

    def test_baseball_counts_the_games_of_other_divisions(self):
        self.saved = tree("ncaa_baseball") | SCHEDULES
        empty = {"seasons_without_plays": [], "column_types": {}, "mixed_columns": {}}
        (self.dir / "live/manifest.json").write_text(
            json.dumps(empty | {"files": [{"season": 2025, "plays": 1, "games_without_plays": [], "file": "x"}]})
        )
        saved = ["ncaa/raw/2026/6538508.json.gz", "ncaa/schedule_master/parquet/2026.parquet"]
        self.assertIn("1 games, 98 plays", self.refresh(saved, "ncaa_baseball"))
        self.assertIn("no change", self.refresh(saved, "ncaa_baseball"))
        self.assertIn("1 games, 98 plays", self.refresh([*saved, OTHER_DIVISION], "ncaa_baseball"))
        self.assertEqual(self.manifest()["files"][-1]["games_in_other_divisions"], 1)

    def test_the_command_line_passes_its_options_on(self):
        seen = {}

        def refresh_source(source, work, out, season=None, publish=False, force=False, allow_drops=False):
            seen.update(source=source, season=season, publish=publish, force=force, allow_drops=allow_drops)
            return "done"

        with tempfile.TemporaryDirectory() as out, mock.patch.object(ncaa, "refresh_season", refresh_source):
            for flag in ("publish", "force", "allow_drops"):
                command = ["ncaa.py", "refresh", "ncaa_mfb", "--season", "2021", "--out", out, f"--{flag.replace('_', '-')}"]
                with self.subTest(flag), mock.patch("sys.argv", command), self.assertRaises(SystemExit) as stop:
                    ncaa.main()
                self.assertFalse(stop.exception.code)
                self.assertEqual(seen, {"source": "ncaa_mfb", "season": 2021, "publish": False, "force": False, "allow_drops": False} | {flag: True})

    def test_a_vanished_game_is_refused(self):
        with self.assertRaisesRegex(refresh.Refused, "no longer hold any plays"):
            self.refresh([self.EMPTY])
        other = "mfb/raw/2022/6620120.json.gz"  # another game's page in place of the published one
        self.saved[other] = self.saved[self.LATER]
        with mock.patch.object(ncaa, "download", lambda repo, commit, files, listing, raw: self.save_other(raw, other)):
            with self.assertRaisesRegex(refresh.Refused, "1 published games are gone or lost plays, e.g. .'2082019"):
                self.refresh([other])
        self.assertEqual(self.release.uploads, [])

    def save_other(self, raw, path):
        refresh.download("ncaa-mfb-football-raw", COMMITS["ncaa_mfb"], [self.LATER], self.saved, raw)
        pathlib.Path(raw, path).parent.mkdir(parents=True)
        shutil.copyfile(pathlib.Path(raw, self.LATER), pathlib.Path(raw, path))


if __name__ == "__main__":
    unittest.main()
