"""Check the season tables of the blended college rating and publish them as a release.

Run from a sportsdataverse-py checkout, after its rating step wrote the tables (see the workflow)::

    python publish.py --league mens --tables FOLDER --inputs FOLDER --out FOLDER            # check and write only
    python publish.py --league mens --tables FOLDER --inputs FOLDER --out FOLDER --publish
    python publish.py --league mens --tables FOLDER --inputs FOLDER --out FOLDER --publish --newest-only

Nothing is uploaded unless every season passes :func:`check`. ``--newest-only``, the weekly refresh in season, uploads
the season in progress alone, and only when the release's finished seasons are still what today's code and inputs give
(:func:`check_refresh`): the newest season starts from them.
"""

from __future__ import annotations

import argparse
import hashlib
import io
import json
from datetime import date
from pathlib import Path
from urllib.error import HTTPError
from urllib.request import urlopen

import polars as pl
from sportsdataverse._rds import write_rds
from sportsdataverse.release import DEFAULT_REPO, _GhCliError, _invoke_gh, sportsdataverse_upload

from tools.models.cbb_blended_rating.rate import ENOUGH, SCHEMA

HERE = Path(__file__).resolve().parent
TAGS = {"mens": "ncaa_mbb_blended_rating", "womens": "ncaa_wbb_blended_rating"}
FIRST_SEASON = 2013
#: A finished season rates 2,210 players or more, the 2027 one 1,243 before Christmas 2026.
MIN_RATED = 2000
#: Two machines' builds of the same season differ by up to 0.0004 in a rating (solver rounding).
SAME_RATING = 0.005
#: In December to March a week without a game means that the inputs stopped.
MAX_AGE_DAYS = 8


def check(table: pl.DataFrame, season: int, finished: bool) -> None:
    """Raise when a season's table is not one to publish."""
    rated = table.filter(pl.col("has_rating"))
    poss = pl.col("off_poss") + pl.col("def_poss")
    problems = {
        "columns": table.schema != pl.Schema(SCHEMA),
        "another season's rows": table["season"].unique().to_list() != [season],
        "a person listed twice": table["person_id"].is_duplicated().any() or table["person_id"].null_count() > 0,
        "a row without a team": table["team_id"].null_count() > 0,
        "the possession floor": not table.select((pl.col("has_rating") == (poss >= ENOUGH)).all()).item(),
        "a rated player without a finite rating": not rated.select(
            pl.all_horizontal(pl.col("offense", "defense", "rating").is_finite().fill_null(False)).all()
        ).item(),
        "a rating on an unrated player": table.filter(~pl.col("has_rating"))["rating"].count() > 0,
        "offense plus defense": rated.filter(
            (pl.col("offense") + pl.col("defense") - pl.col("rating")).abs() > 1e-9
        ).height
        > 0,
        "too few rated players": rated.height < (MIN_RATED if finished else 1),
    }
    failed = [name for name, bad in problems.items() if bad]
    if failed:
        raise SystemExit(f"{season}: not published, failed on {', '.join(failed)}")


def published(tag: str, season: int) -> pl.DataFrame | None:
    """The season's table as the release holds it, or None when it has none."""
    url = f"https://github.com/{DEFAULT_REPO}/releases/download/{tag}/{tag}_{season}.parquet"
    try:
        with urlopen(url, timeout=60) as answer:
            return pl.read_parquet(io.BytesIO(answer.read()))
    except HTTPError as exc:
        if exc.code != 404:
            raise
        return None


def moved(new: pl.DataFrame, old: pl.DataFrame | None) -> str | None:
    """What sets two builds of one finished season apart, or None when they are the same but for rounding."""
    if old is None:
        return "not on the release"
    both = new.join(old, on="person_id", how="inner", suffix="_old")
    if not (new.height == old.height == both.height):
        return f"{old.height} players became {new.height}, {both.height} in both"
    if both.filter(pl.col("has_rating") != pl.col("has_rating_old")).height:
        return "other players are rated"
    gap = both.select((pl.col("rating") - pl.col("rating_old")).abs().max()).item() or 0.0
    return f"a rating moved by {gap:.4f}" if gap > SAME_RATING else None


def check_refresh(
    tables: dict[int, pl.DataFrame], old: dict[int, pl.DataFrame | None], through: date, today: date
) -> None:
    """Raise when the newest season's table must not replace the released one by itself."""
    newest = max(tables)
    problems = [
        f"{season}: {what}"
        for season in sorted(tables)
        if season < newest
        if (what := moved(tables[season], old[season]))
    ]
    if problems:
        raise SystemExit(f"finished seasons differ from the release, publish every season first: {'; '.join(problems)}")
    if today.month in (12, 1, 2, 3) and (today - through).days > MAX_AGE_DAYS:
        raise SystemExit(f"{newest}: the last game is from {through}, the inputs have stopped")
    # A season's possessions only add up, so a rated player stays rated (a few leave with a corrected game).
    # The first refresh of a season has nothing to compare with.
    if (released := old[newest]) is not None:
        now, before = tables[newest]["has_rating"].sum(), released["has_rating"].sum()
        if now < 0.98 * before:
            raise SystemExit(f"{newest}: {now} rated players, {before} on the release")


def write(table: pl.DataFrame, stem: Path, kind: str) -> list[Path]:
    """The table as parquet, csv.gz and rds; ``season`` is an R integer in all three."""
    table = table.with_columns(pl.col("season").cast(pl.Int32))
    files = [Path(f"{stem}.{ext}") for ext in ("parquet", "csv.gz", "rds")]
    table.write_parquet(files[0], metadata={"sportsdataverse_type": kind})
    table.write_csv(files[1], compression="gzip")
    write_rds(table, files[2], attributes={"sportsdataverse_type": kind})
    return files


def last_game(inputs: Path, season: int) -> date:
    """The day of the last game the season's ratings know."""
    games = pl.read_parquet(inputs / f"possessions_{season}.parquet", columns=["contest_id"]).unique()
    days = pl.read_parquet(inputs / f"schedule_{season}.parquet", columns=["contest_id", "game_date"])
    last = days.join(games, on="contest_id", how="semi")["game_date"].str.to_date("%m/%d/%Y").max()
    assert isinstance(last, date)
    return last


def upload(files: list[Path], tag: str, notes: Path) -> None:
    """Create the release or refresh its notes, replace its files, and compare the hashes GitHub holds with ours."""
    try:
        release = json.loads(_invoke_gh(["api", f"repos/{DEFAULT_REPO}/releases/tags/{tag}"]))
    except _GhCliError as exc:
        if "HTTP 404" not in exc.stderr:
            raise
        create = ["release", "create", tag, "-R", DEFAULT_REPO, "--title", tag, "--latest=false"]
        _invoke_gh([*create, "--notes-file", str(notes)])
    else:
        _invoke_gh(["api", "-X", "PATCH", f"repos/{DEFAULT_REPO}/releases/{release['id']}", "-F", f"body=@{notes}"])
    sportsdataverse_upload(files, tag)
    release_id = json.loads(_invoke_gh(["api", f"repos/{DEFAULT_REPO}/releases/tags/{tag}"]))["id"]
    held = json.loads(_invoke_gh(["api", f"repos/{DEFAULT_REPO}/releases/{release_id}/assets?per_page=100"]))
    digests = {asset["name"]: asset["digest"] for asset in held}
    wrong = [f.name for f in files if digests.get(f.name) != f"sha256:{hashlib.sha256(f.read_bytes()).hexdigest()}"]
    if wrong:
        raise SystemExit(f"{tag}: {len(wrong)} files are missing or differ on the release: {', '.join(wrong)}")


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--league", choices=tuple(TAGS), required=True)
    ap.add_argument("--tables", type=Path, required=True, help="folder the rating step wrote")
    ap.add_argument("--inputs", type=Path, required=True, help="folder of release files it read")
    ap.add_argument("--out", type=Path, required=True)
    ap.add_argument("--publish", action="store_true")
    ap.add_argument("--newest-only", action="store_true", help="check every season, upload the newest one")
    a = ap.parse_args()

    tag = TAGS[a.league]
    seasons = sorted(int(f.stem.rsplit("_", 1)[1]) for f in a.tables.glob(f"blended_rating_{a.league}_*.parquet"))
    if not seasons or seasons != list(range(FIRST_SEASON, seasons[-1] + 1)):
        raise SystemExit(f"seasons are missing: {seasons}")
    through = last_game(a.inputs, seasons[-1])

    a.out.mkdir(parents=True, exist_ok=True)
    files: list[Path] = []
    tables = {s: pl.read_parquet(a.tables / f"blended_rating_{a.league}_{s}.parquet") for s in seasons}
    for season, table in tables.items():
        check(table, season, finished=season < seasons[-1])
    if a.newest_only:
        check_refresh(tables, {s: published(tag, s) for s in seasons}, through, date.today())
        tables = {seasons[-1]: tables[seasons[-1]]}
    for season, table in tables.items():
        files += write(
            table, a.out / f"{tag}_{season}", f"Blended college player rating, NCAA {a.league[:-1]}'s basketball"
        )
    notes = a.out / "notes.md"
    text = (HERE / f"{tag}.md").read_text(encoding="utf-8")
    notes.write_text(text.replace("{through}", f"{through:%B} {through.day}, {through.year}"), encoding="utf-8")
    print(f"{tag}: {len(files)} files, seasons {min(tables)} to {max(tables)}, games through {through}")
    if a.publish:
        upload(files, tag, notes)
        print("published")


if __name__ == "__main__":
    main()
