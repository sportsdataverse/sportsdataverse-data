"""Offline checks against the released team boxes and the two captured builds."""

import io
import json
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest.mock import patch

import polars as pl

import fix_plays as fixes
import review
from games import GAMES, TABLES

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
