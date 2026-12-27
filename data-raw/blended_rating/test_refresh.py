"""The weekly refresh's checks, on the released tables. Run from a sportsdataverse-py checkout, which this needs::

PYTHONPATH=. uv run python -m pytest -q PATH/data-raw/blended_rating/test_refresh.py
"""

from datetime import date
from pathlib import Path
import sys

import polars as pl
import pytest

sys.path.insert(0, str(Path(__file__).resolve().parent))
import publish  # noqa: E402

TODAY, THROUGH = date(2026, 12, 29), date(2026, 12, 27)


@pytest.fixture(scope="module")
def released() -> "dict[int, pl.DataFrame]":
    return {s: publish.published("ncaa_wbb_blended_rating", s) for s in (2025, 2026, 2027)}


def test_the_released_tables_pass_against_themselves_and_through_rounding(released):
    publish.check_refresh(released, released, THROUGH, TODAY)
    rounded = {s: t.with_columns(pl.col("rating") + 0.0004) for s, t in released.items()}
    publish.check_refresh(rounded, released, THROUGH, TODAY)


@pytest.mark.parametrize(
    "change",
    [
        lambda t: t.with_columns(pl.col("rating") + 0.01),
        lambda t: t.head(t.height - 1),
        lambda t: t.with_columns(~pl.col("has_rating")),
    ],
)
def test_a_finished_season_that_moved_stops_the_refresh(released, change):
    with pytest.raises(SystemExit, match="2026"):
        publish.check_refresh({**released, 2026: change(released[2026])}, released, THROUGH, TODAY)
    with pytest.raises(SystemExit, match="2026: not on the release"):
        publish.check_refresh(released, {**released, 2026: None}, THROUGH, TODAY)


def test_the_newest_season(released):
    publish.check_refresh(released, {**released, 2027: None}, THROUGH, TODAY)  # its first refresh
    fewer = released[2027].with_columns(pl.col("has_rating") & (pl.int_range(pl.len()) % 2 == 0))
    with pytest.raises(SystemExit, match="rated players"):
        publish.check_refresh({**released, 2027: fewer}, released, THROUGH, TODAY)
    with pytest.raises(SystemExit, match="have stopped"):
        publish.check_refresh(released, released, date(2026, 12, 20), TODAY)
    publish.check_refresh(released, released, date(2027, 4, 5), date(2027, 4, 27))  # the season is over


def test_a_season_the_release_lacks_is_none():
    assert publish.published("ncaa_wbb_blended_rating", 1999) is None
