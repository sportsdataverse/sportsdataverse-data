"""Correct the swapped scores in the released NCAA basketball matchup stints.

A stint starts and ends with the posted score, so `ncaa_{mbb,wbb}_matchup_stints` had the same games the wrong way
round as the play-by-play that `fix_scores.py` corrected. The released stints of 2010 to 2026 come from an earlier
reading of the pages than the play-by-play does, so they are corrected in place and not built again: a stint's last
score is looked up in the corrected play-by-play at the second the stint ends, and takes the order it has there.

Checked and published as in `fix_scores.py`, against the same `manifest.json`:

    python fix_stints.py mbb 2015 --build corrected      # uploads nothing
    python fix_stints.py mbb 2015 --publish corrected
    python fix_stints.py mbb --stamp                     # after the last season: refresh the releases' timestamps
"""

import sys
import tempfile
from pathlib import Path

import polars as pl
from fix_scores import download, expected_files, main, sha256, tag_of, write_files

KINDS = ("matchup_stints",)
ENDS = ["end_home_score", "end_away_score"]
CHANGED = (*ENDS, "start_home_score", "start_away_score", "home_pts", "away_pts")


def corrected_stints(stints: pl.DataFrame, pbp: pl.DataFrame) -> pl.DataFrame:
    """The stints with each end score in the order of the play-by-play, and the starts and points that follow from it."""
    at = ["contest_id", "period", "end_seconds"]
    h, a = pl.col("home_score"), pl.col("away_score")
    pair = [pl.min_horizontal(h, a).alias("low"), pl.max_horizontal(h, a).alias("high")]
    posted = (
        pbp.select("contest_id", "period", h, a, end_seconds="game_seconds")
        .drop_nulls()
        .group_by(*at, *pair)
        .agg(home_first=(h > a).any(), away_first=(h < a).any())
    )
    assert not posted.select((pl.col("home_first") & pl.col("away_first")).any()).item(), "a score is posted both ways"
    eh, ea = (pl.col(c) for c in ENDS)
    exchange = pl.col("away_first") & (eh > ea) | pl.col("home_first") & (eh < ea)
    new = (
        stints.with_columns(low=pl.min_horizontal(eh, ea), high=pl.max_horizontal(eh, ea))
        .join(posted, on=[*at, "low", "high"], how="left", maintain_order="left")
        .with_columns(exchange=exchange.fill_null(False))
        .with_columns(
            end_home_score=pl.when("exchange").then(ea).otherwise(eh),
            end_away_score=pl.when("exchange").then(eh).otherwise(ea),
        )
    )
    swapped = pl.col("contest_id").is_in(new.filter("exchange")["contest_id"].unique().implode())

    def then(value: pl.Expr, column: str) -> pl.Expr:
        return pl.when(swapped).then(value).otherwise(column).alias(column)

    starts = [
        then(pl.col(f"end_{s}_score").shift(1, fill_value=0).over("contest_id"), f"start_{s}_score")
        for s in ("home", "away")
    ]
    points = [then(pl.col(f"end_{s}_score") - pl.col(f"start_{s}_score"), f"{s}_pts") for s in ("home", "away")]
    # one chunk: the parquet bytes follow the chunks, and a join leaves as many as the machine has threads for
    return new.with_columns(starts).with_columns(points).select(stints.columns).rechunk()


def check_only_scores_changed(old: pl.DataFrame, new: pl.DataFrame) -> dict[str, int]:
    """How many cells differ in each column. Raises when another column differs."""
    assert old.schema == new.schema and old.height == new.height
    counts = {c: int(old[c].ne_missing(new[c]).sum()) for c in old.columns}
    counts = {c: n for c, n in counts.items() if n}
    assert set(counts) <= set(CHANGED), f"changed: {sorted(counts)}"
    return counts


def build(league: str, season: int, out: Path) -> None:
    """Leave the corrected files in ``out``, each with the sha256 the manifest gives. Files already corrected are left out."""
    expected = expected_files(league, season, KINDS)
    out.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory() as tmp:
        src = Path(tmp)
        for n in expected:
            download(tag_of(n), n, src)
        have = {n: sha256(src / n) for n in expected}
        unknown = [n for n, v in expected.items() if have[n] not in (v["before"], v["after"])]
        if unknown:
            sys.exit(f"published since the check, so not touched: {unknown}")
        todo = {n for n, v in expected.items() if have[n] != v["after"]}
        if not todo:
            return print("every file is already corrected")
        plays = f"ncaa_{league}_pbp_{season}.parquet"
        download(tag_of(plays), plays, src)
        name = f"ncaa_{league}_matchup_stints_{season}"
        old = pl.read_parquet(src / f"{name}.parquet")
        new = corrected_stints(old, pl.read_parquet(src / plays))
        print(f"{league} {season}: {check_only_scores_changed(old, new)}", flush=True)
        write_files(out, todo, name, old, new, src, CHANGED)
        wrong = sorted(n for n in todo if sha256(out / n) != expected[n]["after"])
        if wrong:
            sys.exit(f"not the checked bytes: {wrong}")
        print(f"{len(todo)} files are the checked bytes", flush=True)


if __name__ == "__main__":
    main(__doc__, KINDS, build)
