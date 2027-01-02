"""College basketball recruiting classes as ESPN lists them, one row per recruit.

ESPN has one address per class and one per recruit: about 42,800 requests for both leagues. The records fill gaps with
numbers that read like values, so this empties them:

* a grade of 40 or less is ESPN's mark for a player nobody graded (40 alone is on 7,300 men; the next grade up is 50);
* ranks are kept for graded high school players only, and where two share a rank with different grades, for the better
  one: ungraded players often share a rank such as 1 or 3;
* ``alternateId`` is the player's ESPN id as a college player only from the class in ``LINKED`` on. Older ones match
  nobody in the box scores.

Street addresses, zip codes and ESPN's written scouting reports are left out. So are classes still in high school.
"""

from __future__ import annotations

import gzip
import http.client
import json
import os
import re
import time
import urllib.error
import urllib.request
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

import polars as pl

#: The classes: the year is the fall the class starts college. The last one is in college already.
SEASONS = {"mbb": range(2007, 2027), "wbb": range(2008, 2027)}
#: The first class whose ``alternateId`` is the id in ESPN's college box scores.
LINKED = {"mbb": 2014, "wbb": 2013}
ESPN = {"mbb": "mens-college-basketball", "wbb": "womens-college-basketball"}
URL = "https://sports.core.api.espn.com/v2/sports/basketball/leagues/{}/seasons/{}/recruits?limit=1000&page={}"
UNGRADED = 40
TEAM = re.compile(r"/teams/(\d+)")
RANKS = {"rank": "rank", "positionRank": "position_rank", "stateRank": "state_rank"}
SCHEMA = {
    "season": pl.Int32,
    "recruit_id": pl.String,
    "espn_athlete_id": pl.String,
    "player": pl.String,
    "first_name": pl.String,
    "last_name": pl.String,
    "position": pl.String,
    "height": pl.Int32,
    "weight": pl.Int32,
    "high_school": pl.String,
    "high_school_city": pl.String,
    "high_school_state": pl.String,
    "home_city": pl.String,
    "home_state": pl.String,
    "junior_college": pl.Boolean,
    "status": pl.String,
    "team_id": pl.String,
    "schools_listed": pl.Int32,
    "grade": pl.Int32,
    "rank": pl.Int32,
    "position_rank": pl.Int32,
    "state_rank": pl.Int32,
}


def get(url: str) -> dict:
    """One ESPN answer; five tries."""
    request = urllib.request.Request(url.replace("http://", "https://"), headers={"User-Agent": "Mozilla/5.0"})
    for attempt in range(5):
        try:
            with urllib.request.urlopen(request, timeout=30) as answer:
                return json.load(answer)
        except (urllib.error.URLError, http.client.HTTPException, TimeoutError, ConnectionError, json.JSONDecodeError):
            if attempt == 4:
                raise
            time.sleep(2**attempt)
    raise AssertionError


def capture(league: str, season: int) -> list[dict]:
    """Every record of a class. Raises unless there are as many as ESPN says."""
    first = get(URL.format(ESPN[league], season, 1))
    pages = [first, *(get(URL.format(ESPN[league], season, p)) for p in range(2, first["pageCount"] + 1))]
    urls = {item["$ref"] for page in pages for item in page["items"]}
    with ThreadPoolExecutor(10) as pool:
        records = list(pool.map(get, sorted(urls)))
    if len(records) != first["count"]:
        raise SystemExit(f"{league} recruits {season}: {len(records)} records, ESPN counts {first['count']}")
    return records


def read(league: str, season: int) -> list[dict]:
    """The class from the folder in ``RECRUITS_RAW`` when it is set (gzip JSON lines), else from ESPN."""
    if folder := os.environ.get("RECRUITS_RAW"):
        with gzip.open(Path(folder) / f"{league}_{season}.jsonl.gz", "rt", encoding="utf-8") as lines:
            return [json.loads(line) for line in lines]
    return capture(league, season)


def text(value: str | None) -> str | None:
    return " ".join(value.split()) or None if value else None


def whole(value: float | None, low: int, high: int) -> int | None:
    """``value`` as a whole number, or None when it can't be a player's height or weight."""
    return round(value) if value and low <= value <= high else None


def row(record: dict, league: str) -> dict:
    """One recruit. Ranks are still ESPN's; :func:`table` cleans them, because that takes the whole class."""
    athlete, season = record["athlete"], record["recruitingClass"]
    school, home = athlete.get("highSchool") or {}, athlete.get("hometown") or {}
    place = school.get("address") or {}
    schools = [s for s in record.get("schools") or [] if (s.get("status") or {}).get("id") is not None]
    chosen = [s for s in schools if s["status"]["id"] != 0]
    # five schools can be marked signed at once: then none is known
    team = TEAM.search((chosen[0].get("team") or {}).get("$ref", "")) if len(chosen) == 1 else None
    college = record.get("gradeDisplayValue") == "JC"
    graded = record["grade"] > UNGRADED
    ranks = {a["name"]: int(a["value"]) for a in record.get("attributes") or []} if graded and not college else {}
    return {
        "season": season,
        "recruit_id": str(athlete["id"]),
        "espn_athlete_id": str(athlete["alternateId"])
        if athlete.get("alternateId") and season >= LINKED[league]
        else None,
        "player": text(athlete["fullName"]),
        "first_name": text(athlete["firstName"]),
        "last_name": text(athlete["lastName"]),
        "position": (athlete.get("position") or {}).get("abbreviation"),
        "height": whole(athlete.get("height"), 58, 92),
        "weight": whole(athlete.get("weight"), 90, 400),
        "high_school": text(school.get("name")),
        "high_school_city": text(place.get("city")),
        "high_school_state": text(place.get("stateAbbreviation")),
        "home_city": text(home.get("city")),
        "home_state": text(home.get("stateAbbreviation")),
        "junior_college": college,
        "status": (record.get("status") or {}).get("description"),
        "team_id": team and team[1],
        "schools_listed": len(schools),
        "grade": record["grade"] if graded else None,
        **{ours: ranks.get(theirs) for theirs, ours in RANKS.items()},
    }


def table(records: list[dict], league: str) -> pl.DataFrame:
    """A class as released, best rank first."""
    out = pl.DataFrame([row(r, league) for r in records], schema=SCHEMA)
    for name, group in (("position_rank", ["position"]), ("state_rank", ["home_state"]), ("rank", [])):
        best = pl.col("grade").max().over([*group, name])
        # women's classes from 2023 on are not ranked, apart from one player left over from before
        ranked = pl.col("rank").count() >= 100
        out = out.with_columns(pl.when(ranked, pl.col("grade") == best).then(pl.col(name)).alias(name))
    return out.sort("rank", "grade", "recruit_id", descending=[False, True, False], nulls_last=True)


def build(league: str) -> pl.DataFrame:
    """Every class of ``league`` (``mbb`` or ``wbb``)."""
    return pl.concat([table(read(league, season), league) for season in SEASONS[league]])
