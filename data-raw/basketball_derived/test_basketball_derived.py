"""Tests on published games: python -m unittest discover -s data-raw/basketball_derived   (needs network)."""

import tempfile
import unittest
from pathlib import Path
from unittest import mock

import polars as pl

import build
import checks
import publish


class Officials(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.built = build.official_seasons("wnba", 2025)["official_seasons"]

    def test_a_real_season_passes(self):
        self.assertEqual(checks.problems("official_seasons", "wnba", 2025, self.built), [])
        # ESPN names three officials a game
        self.assertAlmostEqual(self.built.facts["officials_per_game"], 3, delta=0.1)

    def test_an_official_under_two_ids_is_refused(self):
        twice = pl.concat([self.built.frame, self.built.frame.head(1).with_columns(pl.col("official_id") + 1)])
        found = checks.problems("official_seasons", "wnba", 2025, build.Built(twice, self.built.facts))
        self.assertIn("one WNBA official on two rows", found[0])

    def test_a_season_with_few_named_officials_is_refused(self):
        built = build.official_seasons("wnba", 2003)["official_seasons"]
        found = checks.problems("official_seasons", "wnba", 2003, built)
        self.assertTrue(any("named_share" in f for f in found), found)

    def test_wrong_season_and_no_rows(self):
        self.assertIn("rows of other seasons", checks.problems("official_seasons", "wnba", 2024, self.built)[0])
        empty = build.Built(self.built.frame.clear(), self.built.facts)
        self.assertEqual(checks.problems("official_seasons", "wnba", 2025, empty), ["official_seasons: no rows"])


class Splits(unittest.TestCase):
    """Four games of the 2025 WNBA season, against the final scores and the box scores."""

    @classmethod
    def setUpClass(cls):
        load = build._load
        cls.games = load("wnba", "schedule", 2025).filter(pl.col("status_type_completed") == True)["game_id"].sort()[:4]  # noqa: E712

        def four(league, name, season):
            return load(league, name, season).filter(pl.col("game_id").is_in(cls.games.implode()))

        cls.four = staticmethod(four)
        with mock.patch.object(build, "_load", four):
            cls.built = build.game_splits("wnba", 2025, workers=2)

    def test_points_are_the_official_ones(self):
        self.assertEqual(self.built["game_team_splits"].frame.height, 8)
        self.assertEqual(self.built["game_team_splits"].facts["final_score_share"], 1)
        self.assertEqual(self.built["game_player_splits"].facts["box_points_share"], 1)
        for name, built in self.built.items():
            self.assertEqual(checks.problems(name, "wnba", 2025, built), [])

    def test_a_game_that_cannot_be_split_is_counted_and_refused(self):
        def one_broken(league, name, season):
            df = self.four(league, name, season)
            if name != "pbp":
                return df
            return df.with_columns(pl.when(pl.col("game_id") != self.games[0]).then("home_team_id").alias("home_team_id"))

        with mock.patch.object(build, "_load", one_broken):
            built = build.game_splits("wnba", 2025, workers=2)["game_team_splits"]
        self.assertEqual(list(built.facts["failed"]), [str(self.games[0])])
        self.assertIn("1 of 4 games failed", checks.problems("game_team_splits", "wnba", 2025, built)[0])

    def test_unnamed_players_who_sat_out_are_left_out(self):
        # ESPN lists three players of team 197 without an id in this 2014 game
        load = build._load

        def one(league, name, season):
            return load(league, name, season).filter(pl.col("game_id") == 400503830)

        with mock.patch.object(build, "_load", one):
            built = build.game_splits("wbb", 2014, workers=1)["game_player_splits"]
        self.assertEqual(built.frame["athlete_id"].null_count(), 0)
        self.assertGreater(built.frame.height, 10)
        found = checks.problems("game_player_splits", "wbb", 2014, built)
        self.assertFalse([f for f in found if "rows share" in f], found)
        # one with a stat is kept, not lost
        box = one("wbb", "player_boxscore", 2014)
        scored = box.with_columns(pl.when(pl.col("athlete_id").is_null()).then(2).otherwise("points").alias("points"))
        self.assertEqual(box.height - build._without_unnamed(box).height, 3)
        self.assertEqual(build._without_unnamed(scored).height, box.height)

    def test_wrong_points_are_refused(self):
        built = self.built["game_team_splits"]
        schedule = self.four("wnba", "schedule", 2025)
        off = built.frame.with_columns(pl.col("points") + 1)
        found = checks.problems("game_team_splits", "wnba", 2025, build.Built(off, build._scores(off, schedule)))
        self.assertIn("final_score_share is 0.0", found[0])


class ShotLineups(unittest.TestCase):
    def test_a_real_season_passes(self):
        built = build.shot_lineups("wnba", 2025)["shot_lineups"]
        self.assertEqual(checks.problems("shot_lineups", "wnba", 2025, built), [])
        self.assertGreater(built.frame.height, 40_000)


class Publishing(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.built = build.official_seasons("wnba", 2025)["official_seasons"]

    def test_seasons(self):
        with mock.patch.object(publish, "current_season", return_value=2026):
            self.assertEqual(publish.parse_seasons([], "official_seasons", "wnba"), [2026])
            self.assertEqual(publish.parse_seasons(["2015-2017", "2014"], "official_seasons", "wnba"), [2014, 2015, 2016, 2017])
            self.assertEqual(publish.parse_seasons(["all"], "official_seasons", "wnba"), list(range(2013, 2027)))
            with self.assertRaises(ValueError):
                publish.parse_seasons(["2008-2011"], "official_seasons", "mbb")

    def test_lost_rows_columns_and_values(self):
        df = self.built.frame
        self.assertEqual(checks.lost("t", df, df), [])
        self.assertIn("rows", checks.lost("t", df.head(20), df)[0])
        self.assertIn("columns are gone", checks.lost("t", df.drop("pace"), df)[0])
        self.assertIn("now empty", checks.lost("t", df.with_columns(pl.lit(None, dtype=pl.Float64).alias("pace")), df)[0])
        self.assertIn("changed type", checks.lost("t", df.with_columns(pl.col("season").cast(pl.String)), df)[0])

    def test_a_column_that_was_already_empty_is_not_lost(self):
        # NBA 2027: every shot has a location, so the rates on shots without one are empty from the first game on
        never = self.built.frame.with_columns(pl.lit(None, dtype=pl.Float64).alias("fg2_unlocated_fg_pct"))
        self.assertEqual(checks.lost("t", never, never.head(never.height - 1)), [])
        one_left = never.with_columns(pl.when(pl.int_range(pl.len()) == 0).then(0.5).alias("fg2_unlocated_fg_pct"))
        self.assertIn("now empty", checks.lost("t", never.head(never.height - 1), one_left)[0])

    def test_an_unchanged_season_is_not_sent_again(self):
        with tempfile.TemporaryDirectory() as tmp:
            files = publish.one_table("official_seasons", "wnba", 2025, self.built, Path(tmp), None, False)
            self.assertEqual([f.suffix for f in files], [".csv", ".rds", ".parquet"])
            live = {f.name: publish.sha256(f) for f in files}
            self.assertEqual(publish.one_table("official_seasons", "wnba", 2025, self.built, Path(tmp), live, False), [])
            # a run that stopped before the parquet leaves the release without it, so the season is sent whole
            live.pop(files[-1].name)
            self.assertEqual(len(publish.one_table("official_seasons", "wnba", 2025, self.built, Path(tmp), live, False)), 3)

    def test_the_daily_run_does_not_make_a_release(self):
        with (
            tempfile.TemporaryDirectory() as tmp,
            mock.patch.object(publish, "live_assets", return_value=None),
            mock.patch.object(publish, "upload") as upload,
        ):
            self.assertEqual(publish.run("official_seasons", "wnba", [2025], Path(tmp), True, False, False), [])
            upload.assert_not_called()
            self.assertEqual(publish.run("official_seasons", "wnba", [2025], Path(tmp), True, True, False), [])
            upload.assert_called_once()

    def test_one_failed_season_fails_the_run_and_not_the_others(self):
        def flaky(league, season):
            if season == 2024:
                raise RuntimeError("no answer")
            return {"official_seasons": self.built}

        with (
            tempfile.TemporaryDirectory() as tmp,
            mock.patch.object(publish, "live_assets", return_value=None),
            mock.patch.object(publish, "upload") as upload,
            mock.patch.dict(publish.BUILDERS, official_seasons=flaky),
        ):
            failed = publish.run("official_seasons", "wnba", [2024, 2025], Path(tmp), True, True, False)
        self.assertEqual(len(failed), 1)
        self.assertEqual(list(upload.call_args.args[4]), ["2025"])


if __name__ == "__main__":
    unittest.main()
