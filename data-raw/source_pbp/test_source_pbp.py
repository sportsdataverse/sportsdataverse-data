"""Tests on real data: the PWHL 2026-27 season as it stood at one raw commit, which is what was published first.

python -m unittest discover -s data-raw/source_pbp
"""

import json
import pathlib
import shutil
import subprocess
import tempfile
import unittest
from unittest import mock

import pyarrow as pa
import pyarrow.compute as pc
import pyarrow.parquet as pq

import refresh
from build import build_season, compare

REPO, COMMIT = "fastRhockey-pwhl-raw", "c42213723618109fca6d5378f82d6b1f297071cf"
FIRST_PUBLISHED = "4ead0d0e349d80cf4ed6af23c3f8cacde828fe1b22a2991e252b28ead7f76cb3"
SOURCE, SEASON = "hockeytech_pwhl", 2027
# the manifest as first published: the live one changes with every refresh
MANIFEST = pathlib.Path(__file__).with_name("test_manifest_pwhl.json")


class Stopped(Exception):
    pass


class FakeRelease:
    """The release calls `replace_asset` makes, able to stop before the nth change."""

    def __init__(self, assets, stop_before=None):
        self.assets, self.stop_before, self.changes = assets, stop_before, 0

    def change(self):
        self.changes += 1
        if self.changes == self.stop_before:
            raise Stopped

    def live_release(self, tag):
        return {}, {name: {"id": name, "name": name, "digest": f"sha256:{sha}"} for name, sha in self.assets.items()}

    def run(self, *cmd, **_):
        assert cmd[:3] == ("gh", "release", "upload")
        self.change()
        self.assets[pathlib.Path(cmd[4]).name] = refresh.sha256(cmd[4])

    def gh_api(self, path, *args):
        self.change()
        sha = self.assets.pop(path.rsplit("/", 1)[1])
        if args[1] == "PATCH":
            self.assets[args[3].removeprefix("name=")] = sha

    def patched(self):
        return mock.patch.multiple(refresh, run=self.run, gh_api=self.gh_api, live_release=self.live_release)


class Swap(unittest.TestCase):
    def test_a_stopped_swap_never_loses_the_file(self):
        with tempfile.TemporaryDirectory() as folder:
            path = pathlib.Path(folder, "f.parquet")
            path.write_bytes(b"new")
            new = refresh.sha256(path)
            for stop, expected in [(None, new), (1, "old"), (2, "old"), (3, new)]:
                with self.subTest(stop_before_change=stop):
                    release = FakeRelease({"f.parquet": "old"}, stop)
                    with release.patched():
                        try:
                            refresh.replace_asset("tag", str(path))
                        except Stopped:
                            release.stop_before = None
                        refresh.finish_swaps(release.live_release("tag")[1])
                    self.assertEqual(release.assets, {"f.parquet": expected})


class SourcePbp(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        folder = tempfile.TemporaryDirectory()
        cls.addClassCleanup(folder.cleanup)
        cls.dir = folder.name
        clone = f"{cls.dir}/clone"
        refresh.run("git", "init", "-q", clone)
        refresh.run("git", "-C", clone, "fetch", "-q", "--depth=1", "--filter=blob:none", f"https://github.com/sportsdataverse/{REPO}", COMMIT)
        listing = refresh.run("git", "-C", clone, "ls-tree", "-r", COMMIT).decode().splitlines()
        cls.tree = {line.split("\t")[1]: line.split()[2] for line in listing}
        cls.raw = f"{cls.dir}/raw"
        cls.seasons, cls.unscheduled = refresh.seasons_of(SOURCE, COMMIT, cls.tree, cls.raw)
        cls.files = cls.seasons[SEASON]
        refresh.download(REPO, COMMIT, cls.files, cls.tree, cls.raw)
        cls.path = f"{cls.dir}/season.parquet"
        cls.manifest = json.loads(MANIFEST.read_text())
        cls.report = build_season(SOURCE, SEASON, cls.files, cls.raw, cls.path, cls.manifest["column_types"])
        cls.table = pq.read_table(cls.path)

    def differences(self, table):
        path = f"{self.dir}/damaged.parquet"
        pq.write_table(table, path)
        return compare(SOURCE, self.files, self.raw, path)[0]

    def with_column(self, name, change):
        values = self.table[name].to_pylist()
        change(values)
        field = self.table.schema.field(name)
        return self.table.set_column(self.table.schema.get_field_index(name), field, pa.array(values, field.type))

    def test_rebuilds_the_first_published_file(self):
        self.assertEqual((self.report["games"], self.report["plays"], self.report["differences"]), (25, 4682, 0))
        self.assertEqual(self.unscheduled, [])
        self.assertEqual(refresh.sha256(self.path), FIRST_PUBLISHED)
        refresh.second_reader(self.path, self.report)

    def test_check_catches_damage(self):
        self.assertEqual(self.differences(self.table), 0)
        event = self.table["event"].to_pylist()
        filled = event.index("shot")
        sparse = next(f.name for f in self.table.schema if self.table[f.name].null_count and pa.types.is_string(f.type))
        gap = self.table[sparse].to_pylist().index(None)
        rows = self.table.num_rows
        damaged = {
            "changed": self.with_column("event", lambda v: v.__setitem__(filled, "goal")),
            "blanked": self.with_column("event", lambda v: v.__setitem__(filled, None)),
            "invented": self.with_column(sparse, lambda v: v.__setitem__(gap, "x")),
            "dropped row": self.table.slice(0, rows - 1),
            "repeated row": pa.concat_tables([self.table, self.table.slice(rows - 1)]),
            "swapped rows": self.table.take([1, 0, *range(2, rows)]),
            "dropped column": self.table.drop_columns(["event"]),
        }
        for name, table in damaged.items():
            with self.subTest(name):
                self.assertGreater(self.differences(table), 0)

    def test_download_refuses_a_file_that_is_not_the_one_in_git(self):
        path = f"{self.raw}/{self.files[0]}"
        blob = self.tree[self.files[0]]
        self.assertTrue(refresh.matches_git(path, blob))
        cut = pathlib.Path(self.dir, "cut.json")
        cut.write_bytes(pathlib.Path(path).read_bytes()[:-1])
        self.assertFalse(refresh.matches_git(cut, blob))

    def download_with(self, curl, files, at_once=2):
        """Download into an empty folder with `curl` in place of the real program. Returns what arrived."""
        with (
            tempfile.TemporaryDirectory() as folder,
            mock.patch.object(refresh.subprocess, "run", curl),
            mock.patch.object(refresh.time, "sleep"),
            mock.patch.object(refresh, "FILES_PER_CURL", at_once),
        ):
            refresh.download(REPO, COMMIT, files, self.tree, folder)
            return [f for f in files if pathlib.Path(folder, f).exists()]

    def test_download_goes_on_after_a_stuck_curl(self):
        real, limits = subprocess.run, []

        def stuck_once(command, **kw):
            limits.append(kw["timeout"])
            if len(limits) == 1:
                raise subprocess.TimeoutExpired(command, kw["timeout"])
            return real(command, **kw)

        self.assertEqual(self.download_with(stuck_once, self.files[:3]), self.files[:3])
        self.assertGreaterEqual(len(limits), 3)  # the stuck batch, the other one, and the first one again
        self.assertEqual(set(limits), {refresh.CURL_SECONDS})

    def test_download_gives_up_only_when_nothing_arrives(self):
        calls = []

        def one_file_a_call(command, input, **kw):
            """Bring the first file asked for, then get stuck, so 16 files take 16 rounds."""
            calls.append(1)
            part = pathlib.Path(input.decode().splitlines()[1].split('"')[1])
            shutil.copyfile(next(p for p in map(pathlib.Path, (f"{self.raw}/{f}" for f in self.files)) if p.name == part.stem), part)
            raise subprocess.TimeoutExpired(command, kw["timeout"])

        files = self.files[:16]
        self.assertEqual(self.download_with(one_file_a_call, files, at_once=16), files)
        self.assertEqual(len(calls), 16)

        def nothing(command, **kw):
            calls.append(1)
            return subprocess.CompletedProcess(command, 22, b"", b"curl: (22) 404")

        calls.clear()
        with self.assertRaisesRegex(RuntimeError, "2 of 2 files .* did not download.*404"):
            self.download_with(nothing, files[:2])
        self.assertEqual(len(calls), 5)

    def test_guard_names_games_that_vanish_or_shrink(self):
        old = refresh.plays_per_game(self.path)
        ids = self.table["source_game_id"]
        first, second = sorted(old)[:2]
        path = f"{self.dir}/smaller.parquet"
        pq.write_table(self.table.filter(pc.not_equal(ids, first)), path)
        self.assertEqual(refresh.lost_plays(old, old), [])
        self.assertEqual([x.split()[0] for x in refresh.lost_plays(old, refresh.plays_per_game(path))], [first])
        self.assertEqual(refresh.lost_plays(old, old | {second: old[second] + 5}), [])
        self.assertEqual(len(refresh.lost_plays(old, old | {second: old[second] // 2})), 1)
        self.assertEqual(refresh.lost_plays(old, old | {second: old[second] - 2}), [])

    def test_never_falls_back_to_an_older_season(self):
        older = {f: b for f, b in self.tree.items() if f not in self.files}
        release = mock.patch.multiple(
            refresh,
            list_raw=lambda repo, work: (COMMIT, older),
            live_release=lambda tag: ({}, {"manifest.json": {}}),
            fetch_asset=lambda asset, path: shutil.copyfile(MANIFEST, path),
        )
        with release, tempfile.TemporaryDirectory() as work:
            with self.assertRaisesRegex(refresh.Refused, "no game files for 2027"):
                refresh.refresh(SOURCE, work, work)

    def test_fingerprint_follows_the_raw_files(self):
        first = refresh.fingerprint(self.files, self.tree)
        self.assertEqual(first, refresh.fingerprint(self.files[::-1], self.tree))
        self.assertNotEqual(first, refresh.fingerprint(self.files[1:], self.tree))
        self.assertNotEqual(first, refresh.fingerprint(self.files, self.tree | {self.files[0]: "0" * 40}))

    def test_manifest_keeps_other_seasons_and_widens_types(self):
        entry = {"season": SEASON, "plays": 1, "games_without_plays": []}
        column = next(k for k, v in self.manifest["column_types"].items() if v == "int64")
        merged = refresh.merged_manifest(self.manifest, entry, {column: "double", "new": "string"})
        others = [f for f in self.manifest["files"] if f["season"] != SEASON]
        self.assertEqual([f for f in merged["files"] if f["season"] != SEASON], others)
        self.assertEqual(merged["files"][-1], entry)
        self.assertEqual((merged["column_types"][column], merged["column_types"]["new"]), ("double", "string"))
        self.assertEqual(merged["mixed_columns"][column], ["double", "int64"])
        self.assertIn("Seasons 2024 to 2027", refresh.release_notes(SOURCE, merged))


if __name__ == "__main__":
    unittest.main()
