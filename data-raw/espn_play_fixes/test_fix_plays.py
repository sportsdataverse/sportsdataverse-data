"""Offline checks against the released team boxes and the two captured builds."""

import io
import json
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest.mock import patch

import polars as pl

import fix_plays as fixes
import review
from games import GAMES, LEAGUES, PLANS, TABLES, seasons

CAPTURE = json.loads(Path(__file__).with_name("team_boxes.json").read_text())


def team_box(league):
    capture = CAPTURE[league]
    cells = review.plan(league, capture["season"]).filter(pl.col("table") == "team_box")
    schema = {k: getattr(pl, t) for k, t in zip(capture["columns"], capture["types"], strict=True)}
    released = pl.DataFrame(capture["rows"], schema=schema, orient="row")
    return released, cells


def oracle(released, cells, side):
    """Project the captured patch values by row, leaving all other values in place."""
    result = released.to_dicts()
    for edit in cells.iter_rows(named=True):
        rows = [r for r in result if r["game_id"] == edit["game_id"]]
        rows[edit["row"]][edit["column"]] = json.loads(edit[side])
    return pl.DataFrame(result, schema=released.schema)


class Captures(unittest.TestCase):
    def test_every_planned_table_has_counts_and_unique_targets(self):
        counts = json.loads(review.COUNTS.read_text())
        for (league, season), games in GAMES.items():
            cells = review.plan(league, season)
            self.assertEqual(set(cells["game_id"]), set(games))
            self.assertFalse(cells.select("table", "game_id", "row", "column").is_duplicated().any())
            for (table,), part in cells.group_by("table"):
                expected = counts.pop(f"{league}/{season}/{table}")
                self.assertEqual(set(expected), set(map(str, part["game_id"])))
                for key in TABLES[table][2]:
                    identity = part.filter(pl.col("column") == key, pl.col("before") == pl.col("after"))
                    self.assertEqual(identity.height, part.select("game_id", "row").unique().height)
        self.assertFalse(counts)

    def test_partial_or_duplicate_plan_rejected(self):
        part = review.plan("wbb", 2009)
        with tempfile.TemporaryDirectory() as tmp, patch.object(review, "CELLS", Path(tmp) / "part.parquet"):
            pl.concat([part, part]).write_parquet(review.CELLS)
            with self.assertRaisesRegex(SystemExit, "unrecognized"):
                review.plan("wbb", 2009)

    def test_both_captures_and_noop(self):
        for league in ("mbb", "wbb", "wnba"):
            with self.subTest(league=league):
                released, cells = team_box(league)
                before, after = (oracle(released, cells, s) for s in ("before", "after"))
                saved = before.clone()
                new = fixes.corrected(before, cells, league)
                self.assertTrue(before.equals(saved))
                self.assertTrue(new.equals(after))
                fixes.check(before, new, cells, league)
                self.assertIs(fixes.corrected(new, cells, league), new)

    def test_mismatched_public_boxes_block_with_evidence(self):
        for league, n in (("mbb", 8), ("wbb", 11)):
            released, cells = team_box(league)
            report, _ = review.inspect_table(released, cells)
            self.assertEqual(report["cells"]["conflict"], n)
            self.assertTrue(
                {"game_id", "team_id", "field", "before", "after", "observed"} <= report["examples"][0].keys()
            )
            with self.assertRaisesRegex(SystemExit, "conflict"):
                fixes.corrected(released, cells, league)

    def test_partial_duplicate_truncated_and_missing(self):
        released, cells = team_box("wnba")
        after = oracle(released, cells, "after")
        for frame, state in (
            (pl.concat([released.head(1), after.tail(1)]), "partial"),
            (released[[0, 0]], "duplicate"),
            (released.reverse(), "conflict"),
            (released.head(1), "insufficient"),
            (released.clear(), "insufficient"),
            (released.drop("team_id"), "insufficient"),
            (released.with_columns(pl.col("team_id").shift(1)), "insufficient"),
            (released.with_columns(pl.col("sc_fg_pct").fill_null(float("nan")) * float("nan")), "malformed"),
        ):
            with self.subTest(state=state), self.assertRaisesRegex(SystemExit, state):
                fixes.corrected(frame, cells, "wnba")

    def test_identity_anchor_must_be_present_and_unique(self):
        released, cells = team_box("wnba")
        for bad in (cells.head(-1), pl.concat([cells, cells.tail(1)])):
            with self.assertRaisesRegex(SystemExit, "malformed"):
                fixes.corrected(released, bad, "wnba")

    def test_audit_reports_all_absent_and_stale_without_upload(self):
        with (
            tempfile.TemporaryDirectory() as tmp,
            patch.object(fixes, "released_digests", side_effect=CAPTURE["assets"].get),
            patch.object(fixes, "upload") as upload,
        ):
            cache = Path(tmp) / "team_box" / "parquet"
            cache.mkdir(parents=True)
            team_box("wnba")[0].write_parquet(cache / "team_box_2003.parquet")
            lines = io.StringIO()
            with redirect_stdout(lines), self.assertRaisesRegex(SystemExit, "audit blocked"):
                fixes.audit("wnba", 2003, Path(tmp))
            self.assertEqual(
                [json.loads(line)["state"] for line in lines.getvalue().splitlines()], ["stale", "insufficient"]
            )
            upload.assert_not_called()


class FreeThrows(unittest.TestCase):
    """The second plan: technical free throws in the games the first plan leaves alone."""

    def setUp(self):
        review.use("free_throws")
        self.addCleanup(review.use, "games")

    def test_each_plan_names_its_own_seasons_and_games(self):
        self.assertEqual(seasons("games"), sorted(GAMES))
        rows = json.loads(review.COUNTS.read_text())
        self.assertEqual({(k.split("/")[0], int(k.split("/")[1])) for k in rows}, set(seasons("free_throws")))
        self.assertEqual(
            [s for a in LEAGUES for s in seasons("free_throws", a)],
            sorted(seasons("free_throws"), key=lambda s: list(LEAGUES).index(s[0])),
        )
        first = {(league, season, g) for (league, season), games in GAMES.items() for g in games}
        second = {(*k.split("/")[:2], int(g)) for k, games in rows.items() for g in games}
        self.assertFalse(first & {(league, int(season), g) for league, season, g in second})

    def test_counts_and_targets_match(self):
        counts = json.loads(review.COUNTS.read_text())
        for league, season in seasons("free_throws"):
            cells = review.plan(league, season)
            self.assertFalse(cells.select("table", "game_id", "row", "column").is_duplicated().any())
            for (table,), part in cells.group_by("table"):
                self.assertEqual(set(counts.pop(f"{league}/{season}/{table}")), set(map(str, part["game_id"])))
                for key in TABLES[table][2]:
                    identity = part.filter(pl.col("column") == key, pl.col("before") == pl.col("after"))
                    self.assertEqual(identity.height, part.select("game_id", "row").unique().height)
        self.assertFalse(counts)

    def test_only_second_chance_values_change_and_boxes_follow_the_plays(self):
        cells = pl.concat([review.plan(league) for league in LEAGUES]).filter(pl.col("before") != pl.col("after"))
        plays = cells.filter(pl.col("table") == "pbp")
        flag, points = (plays.filter(pl.col("column") == c) for c in ("is_second_chance_play", "sc_play_pts"))
        self.assertEqual(flag.height + points.height, plays.height)
        self.assertEqual(set(flag.select("before", "after").rows()), {("true", "false")})
        self.assertEqual(set(points.select("before", "after").rows()), {("1", "0")})
        boxes = cells.filter(pl.col("table") != "pbp")
        self.assertTrue(boxes["column"].str.contains("^(opp_)?sc_").all())
        game = ["league", "season", "game_id"]
        fall = pl.col("before").str.json_decode(pl.Float64) - pl.col("after").str.json_decode(pl.Float64)
        # every free throw is an attempt, and a made one is a point as well
        for column, taken in (("sc_fta", flag), ("sc_ft_pts", points)):
            with self.subTest(column):
                team = (
                    boxes.filter(pl.col("table") == "team_box", pl.col("column") == column)
                    .group_by(game)
                    .agg(fall=fall.sum())
                )
                both = taken.group_by(game).agg(plays=pl.len()).join(team, on=game, how="full", coalesce=True)
                self.assertEqual(
                    both.filter(pl.col("fall").is_null()).select("league", "season").unique().rows(), [("wnba", 2002)]
                )
                both = both.drop_nulls("fall")
                self.assertTrue((both["plays"] == both["fall"]).all())

    def test_box_columns_agree_with_each_other_and_with_the_plays(self):
        cells = pl.concat([review.plan(league) for league in LEAGUES])
        value = {s: pl.col(s).str.json_decode(pl.Float64) for s in ("before", "after")}
        row = ["league", "season", "game_id", "row"]
        changed = cells.filter(pl.col("before") != pl.col("after"))

        def wide(table):
            part = changed.filter(pl.col("table") == table).with_columns(**value)
            return part.pivot(on="column", index=row, values=["before", "after"])

        team = wide("team_box")
        taken = pl.col("before_sc_fta") - pl.col("after_sc_fta")
        fall = {
            c: (pl.col(f"before_{c}") - pl.col(f"after_{c}")).fill_null(0)
            for c in ("sc_ftm", "sc_ft_pts", "sc_pts", "sc_pts_unattributed")
        }
        own = team.filter(pl.col("before_sc_fta").is_not_null())
        self.assertTrue(own.select((taken > 0).all()).item())
        self.assertTrue(own.select((fall["sc_ftm"] == fall["sc_ft_pts"]).all()).item())
        # points no play accounts for move the other way
        points = fall["sc_ft_pts"] + fall["sc_pts_unattributed"]
        self.assertTrue(own.select((fall["sc_pts"] == points).all()).item())
        for side in ("before", "after"):
            rate = own.filter(pl.col(f"{side}_sc_ft_pct").is_not_null())
            makes = pl.col(f"{side}_sc_ft_pct") * pl.col(f"{side}_sc_fta")
            self.assertTrue(rate.select(((makes - makes.round()).abs() < 1e-9).all()).item())
            known = rate.filter(pl.col(f"{side}_sc_ftm").is_not_null())
            self.assertTrue(known.select(((makes - pl.col(f"{side}_sc_ftm")).abs() < 1e-9).all()).item())
        # the possessions stay, so points per possession fall as the points do
        scored = own.filter(pl.col("before_sc_ppp").is_not_null())
        cross = pl.col("before_sc_ppp") * pl.col("after_sc_pts") - pl.col("after_sc_ppp") * pl.col("before_sc_pts")
        self.assertTrue(scored.select((cross.abs() < 1e-9).all()).item())

        # one side's opponent columns are the other side's own
        sides = changed.filter(pl.col("table") == "team_box")
        mine = sides.filter(pl.col("column").is_in(["sc_fta", "sc_ftm", "sc_ft_pts", "sc_pts", "sc_ppp"]))
        theirs = sides.filter(pl.col("column").str.starts_with("opp_")).with_columns(
            pl.col("column").str.strip_prefix("opp_"), row=1 - pl.col("row")
        )
        key = [*row, "column", "before", "after"]
        self.assertEqual(set(mine.select(key).rows()), set(theirs.select(key).rows()))

        # the shooters' own columns fall by the same free throws;
        # in six games the release has no row for the shooter
        unnamed = {220307027, 220309007, 280182099, 280212379, 303502635, 401183194}
        game = ["league", "season", "game_id"]
        plays = changed.filter(pl.col("table") == "pbp")
        player = changed.filter(pl.col("table") == "player_box").with_columns(**value)
        for column, flag in (
            ("sc_fta", "is_second_chance_play"),
            ("sc_ftm", "sc_play_pts"),
            ("sc_ft_pts", "sc_play_pts"),
            ("sc_pts", "sc_play_pts"),
        ):
            with self.subTest(column):
                a = plays.filter(pl.col("column") == flag).group_by(game).agg(n=pl.len())
                b = player.filter(pl.col("column") == column).group_by(game)
                b = b.agg(n=(pl.col("before") - pl.col("after")).sum().cast(pl.UInt32))
                self.assertLessEqual({r[2] for r in set(a.rows()) ^ set(b.rows())}, unnamed)

    def test_released_nba_box(self):
        released, cells = team_box("nba")
        self.assertTrue(oracle(released, cells, "before").equals(released))
        new = fixes.corrected(released, cells, "nba")
        self.assertTrue(new.equals(oracle(released, cells, "after")))
        self.assertFalse(new.equals(released))
        fixes.check(released, new, cells, "nba")
        self.assertIs(fixes.corrected(new, cells, "nba"), new)

    def test_a_build_of_the_other_plan_is_refused(self):
        with tempfile.TemporaryDirectory() as tmp, patch.object(fixes, "upload") as upload:
            data = dict(league="nba", season=2005, plan=PLANS["games"][2], files={})
            (Path(tmp) / fixes.SOURCES).write_text(json.dumps(data))
            with self.assertRaisesRegex(SystemExit, "season or patch differs"):
                fixes.publish("nba", 2005, Path(tmp))
            upload.assert_not_called()

    def test_only_the_releases_a_plan_changes_are_stamped(self):
        boxes = {"pbp", "team_boxscores", "player_boxscores"}
        want = {
            ("free_throws", "nba"): boxes,
            ("free_throws", "wnba"): boxes,
            ("free_throws", "mbb"): boxes,
            ("free_throws", "wbb"): boxes,
            ("games", "mbb"): boxes | {"shots"},
            ("games", "wbb"): boxes | {"shots"},
        }
        for (name, league), tables in want.items():
            argv = ["fix_plays.py", league, "--plan", name, "--stamp"]
            with (
                self.subTest(plan=name, league=league),
                patch.object(sys, "argv", argv),
                patch("sportsdataverse.release.upload_release_sidecars") as stamped,
            ):
                fixes.main()
                tags = [call.args[0] for call in stamped.call_args_list]
                self.assertEqual(sorted(tags), sorted(f"{LEAGUES[league][0]}_{t}" for t in tables))

    def test_the_workflow_names_the_plan_in_every_step(self):
        text = (Path(__file__).parents[2] / ".github/workflows/espn-play-fixes.yml").read_text()
        calls = [line for line in text.splitlines() if "fix_plays.py" in line]
        self.assertEqual(len(calls), 3)
        self.assertTrue(all('--plan "$PLAN"' in line for line in calls))
        self.assertEqual(text.count("PLAN: ${{ inputs.plan }}"), 4)


class Publication(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.folder = Path(tmp.name)
        self.assets = {tag: files.copy() for tag, files in CAPTURE["assets"].items()}
        self.files = {
            name: dict(tag=tag, before=d, after=d) for tag, files in self.assets.items() for name, d in files.items()
        }
        self.upload = self.enterContext(patch.object(fixes.subprocess, "run"))
        self.wait = self.enterContext(patch.object(fixes, "wait_for_requests"))
        self.sleep = self.enterContext(patch.object(fixes.time, "sleep"))
        self.enterContext(patch.object(fixes, "released_digests", side_effect=self.assets.get))

    def publish(self, resume=False):
        data = dict(league="wnba", season=2003, plan=review.PLAN_SHA256, files=self.files)
        (self.folder / fixes.SOURCES).write_text(json.dumps(data))
        with redirect_stdout(io.StringIO()):
            fixes.publish("wnba", 2003, self.folder, resume)

    def test_noop_all_formats(self):
        self.publish()
        self.upload.assert_not_called()

    def test_partial_manifest_and_duplicate_keys(self):
        self.files.pop("team_box_2003.csv")
        with self.assertRaisesRegex(SystemExit, "insufficient"):
            self.publish()
        with self.assertRaisesRegex(SystemExit, "duplicate"):
            fixes.unique_keys(list(self.files.items()) * 2)
        self.upload.assert_not_called()

    def test_stale_unchanged_companion_blocks_before_first_upload(self):
        name = "team_box_2003.parquet"
        team_box("wnba")[0].write_parquet(self.folder / name)
        self.files[name]["after"] = fixes.sha256(self.folder / name)
        self.assets[fixes.tag_of("wnba", "pbp")].pop("play_by_play_2003.rds")
        with self.assertRaisesRegex(SystemExit, "missing or replaced"):
            self.publish(resume=True)
        self.upload.assert_not_called()

    def test_resume_only_the_recorded_interrupted_file(self):
        name = "team_box_2003.parquet"
        old, cells = team_box("wnba")
        oracle(old, cells, "after").write_parquet(self.folder / name)
        self.files[name]["after"] = fixes.sha256(self.folder / name)
        tag = self.files[name]["tag"]
        self.assets[tag].pop(name)
        with self.assertRaisesRegex(SystemExit, "missing or replaced"):
            self.publish(resume=True)
        self.assets[tag][name] = self.files[name]["before"]
        self.upload.side_effect = OSError("interrupted")
        with self.assertRaises(OSError):
            self.publish()
        self.assets[tag].pop(name)
        self.upload.reset_mock(side_effect=True)
        with self.assertRaisesRegex(SystemExit, "missing or replaced"):
            self.publish()
        self.upload.assert_not_called()

        def restore(*args, **kwargs):
            self.assets[tag][name] = self.files[name]["after"]

        self.upload.side_effect = restore
        self.publish(resume=True)
        self.upload.assert_called_once_with(
            ["gh", "release", "upload", tag, str(self.folder / name), "-R", fixes.REPO, "--clobber"], check=False
        )
        self.assertFalse((self.folder / fixes.PENDING).exists())
        self.assets[tag][name] = self.files[name]["after"]
        self.upload.reset_mock()
        self.publish(resume=True)
        self.upload.assert_not_called()

    def test_disappeared_after_preflight(self):
        name = "team_box_2003.parquet"
        team_box("wnba")[0].write_parquet(self.folder / name)
        self.files[name]["after"] = fixes.sha256(self.folder / name)
        self.wait.side_effect = lambda: self.assets[self.files[name]["tag"]].pop(name)
        with self.assertRaisesRegex(SystemExit, "missing or replaced before upload"):
            self.publish()
        self.upload.assert_not_called()
        self.assertFalse((self.folder / fixes.PENDING).exists())

    def test_concurrent_replacement_during_backoff(self):
        name = "team_box_2003.parquet"
        team_box("wnba")[0].write_parquet(self.folder / name)
        self.files[name]["after"] = fixes.sha256(self.folder / name)

        def replace(_):
            self.assets[self.files[name]["tag"]][name] = CAPTURE["mbb"]["sha256"].removeprefix("sha256:")

        self.sleep.side_effect = replace
        with self.assertRaisesRegex(SystemExit, "missing or replaced before upload"):
            self.publish()
        self.upload.assert_called_once()
