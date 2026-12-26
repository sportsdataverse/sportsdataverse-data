"""Check the season tables of the blended college rating and publish them as a release.

Run from a sportsdataverse-py checkout, after its rating step wrote the tables (see the workflow)::

    python publish.py --league mens --tables FOLDER --inputs FOLDER --out FOLDER            # check and write only
    python publish.py --league mens --tables FOLDER --inputs FOLDER --out FOLDER --publish

Nothing is uploaded unless every season passes :func:`check`.
"""

from __future__ import annotations

import argparse
import hashlib
import json
from datetime import date
from pathlib import Path

import polars as pl
from sportsdataverse._rds import write_rds
from sportsdataverse.release import DEFAULT_REPO, _GhCliError, _invoke_gh, sportsdataverse_upload

from tools.models.cbb_blended_rating.rate import ENOUGH, SCHEMA

HERE = Path(__file__).resolve().parent
TAGS = {"mens": "ncaa_mbb_blended_rating", "womens": "ncaa_wbb_blended_rating"}
FIRST_SEASON = 2013
#: A finished season rates 2,210 players or more, the 2027 one 1,243 before Christmas 2026.
MIN_RATED = 2000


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
    a = ap.parse_args()

    tag = TAGS[a.league]
    seasons = sorted(int(f.stem.rsplit("_", 1)[1]) for f in a.tables.glob(f"blended_rating_{a.league}_*.parquet"))
    if not seasons or seasons != list(range(FIRST_SEASON, seasons[-1] + 1)):
        raise SystemExit(f"seasons are missing: {seasons}")
    through = last_game(a.inputs, seasons[-1])

    a.out.mkdir(parents=True, exist_ok=True)
    files: list[Path] = []
    for season in seasons:
        table = pl.read_parquet(a.tables / f"blended_rating_{a.league}_{season}.parquet")
        check(table, season, finished=season < seasons[-1])
        files += write(
            table, a.out / f"{tag}_{season}", f"Blended college player rating, NCAA {a.league[:-1]}'s basketball"
        )
    notes = a.out / "notes.md"
    text = (HERE / f"{tag}.md").read_text(encoding="utf-8")
    notes.write_text(text.replace("{through}", f"{through:%B} {through.day}, {through.year}"), encoding="utf-8")
    print(f"{tag}: {len(files)} files, seasons {seasons[0]} to {seasons[-1]}, games through {through}")
    if a.publish:
        upload(files, tag, notes)
        print("published")


if __name__ == "__main__":
    main()
