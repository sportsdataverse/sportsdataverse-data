"""Read the assistant coaches of every Division I basketball team from Wikipedia's season articles.

    python assistants.py index --cache DIR      # find the articles in the dump's index (286 MB download)
    python assistants.py pages --cache DIR      # read them, one block at a time (about 25 minutes)
    python assistants.py table --cache DIR      # write assistant_coaches.csv.gz beside this file

The articles come from Wikipedia's public database dump, over one connection, never from the live site: the live site
turns away machines like the ones this runs on. A team's article lists its staff in the infobox (`assoc_coach`,
`asst_coach1` to `asst_coach5`). Nothing is filled in: a team whose article names nobody has no rows.

Wikipedia's text is licensed CC BY-SA 4.0, and so is the table: every row carries the license and a link to the exact
revision it was read from.
"""

from __future__ import annotations

import argparse
import bisect
import bz2
import gzip
import html
import io
import json
import re
import time
import unicodedata
import urllib.request
from collections import defaultdict
from pathlib import Path

import polars as pl

HERE = Path(__file__).resolve().parent
DUMP = "20261201"
BASE = f"https://dumps.wikimedia.org/enwiki/{DUMP}/enwiki-{DUMP}-pages-articles-multistream"
AGENT = {"User-Agent": "college-basketball-staff-table/1.0"}
RELEASES = "https://github.com/sportsdataverse/sportsdataverse-data/releases/download"
#: First season (ending year) in which nearly every team's article names an assistant.
FIRST = {"mbb": 2013, "wbb": 2024}
LAST = 2026
LICENSE = "CC BY-SA 4.0"
FIELDS = ("assoc_coach", "asst_coach", *(f"asst_coach{i}" for i in range(1, 6)))
SCHEMA = {
    "season": pl.Int64,
    "team_id": pl.Int64,
    "team": pl.String,
    "coach_order": pl.Int64,
    "coach_name": pl.String,
    "title": pl.String,
    "note": pl.String,
    "coach_article": pl.String,
    "source_article": pl.String,
    "source_url": pl.String,
    "license": pl.String,
}

# ESPN team id -> other names the season articles use for the school, when ESPN's name for the season is not one of them
ALIASES = {
    44: ["American Eagles"],
    45: ["George Washington Colonials"],
    48: ["Delaware Fightin' Blue Hens"],
    50: ["Florida A&M Lady Rattlers"],
    62: ["Hawaii Rainbow Wahine"],
    85: ["IUPUI Jaguars", "IU Indy Jaguars", "IU Indianapolis Jaguars"],
    113: ["UMass Minutemen", "UMass Minutewomen"],
    140: ["UMKC Kangaroos", "UMKC Roos"],
    155: ["North Dakota Fighting Sioux", "North Dakota"],
    193: ["Miami RedHawks"],
    219: ["Penn Quakers"],
    292: ["Texas–Rio Grande Valley Vaqueros", "UTRGV Vaqueros", "Texas–Pan American Broncs"],
    299: ["Long Beach State 49ers"],
    399: ["Albany Great Danes"],
    2010: ["Alabama A&M Lady Bulldogs"],
    2016: ["Alcorn State Braves", "Alcorn State Lady Braves"],
    2026: ["Appalachian State Mountaineers"],
    2031: ["Arkansas–Little Rock Trojans"],
    2110: ["Central Arkansas Sugar Bears"],
    2174: ["Detroit Titans"],
    2193: ["East Tennessee State Buccaneers", "ETSU Buccaneers"],
    2229: ["FIU Panthers", "FIU Golden Panthers"],
    2253: ["Grand Canyon Antelopes"],
    2277: ["Houston Baptist Huskies"],
    2296: ["Jackson State Tigers"],
    2320: ["Lamar Lady Cardinals"],
    2335: ["Liberty Lady Flames"],
    2350: ["Loyola Ramblers", "Loyola–Chicago Ramblers"],
    2352: ["Loyola Greyhounds"],
    2377: ["McNeese State Cowboys", "McNeese State Cowgirls"],
    2400: ["Mississippi Valley State Delta Devils"],
    2433: ["Louisiana–Monroe Warhawks"],
    2439: ["UNLV Runnin' Rebels", "UNLV Lady Rebels"],
    2443: ["New Orleans Privateers"],
    2447: ["Nicholls State Colonels"],
    2466: ["Northwestern State Demons"],
    2504: ["Prairie View A&M Panthers"],
    2511: ["Queens Royals"],
    2534: ["Sam Houston State Bearkats"],
    2545: ["Southeastern Louisiana Lions", "Southeastern Louisiana Lady Lions"],
    2547: ["Seattle Redhawks"],
    2582: ["Southern Lady Jaguars"],
    2598: ["Saint Francis Red Flash"],
    2634: ["Tennessee State Tigers"],
    2640: ["Texas Southern Lady Tigers"],
    2674: ["Valparaiso Crusaders"],
    2755: ["Grambling State Tigers", "Grambling State Lady Tigers"],
    2837: ["Texas A&M–Commerce Lions"],
    2870: ["Fort Wayne Mastodons", "IPFW Mastodons"],
    2900: ["St. Thomas (Minnesota) Tommies", "St. Thomas Tommies (Minnesota)"],
    2908: ["USC Upstate Spartans"],
    3101: ["Dixie State Trailblazers"],
    112358: ["LIU Brooklyn Blackbirds", "LIU Sharks", "Long Island Blackbirds"],
}
TITLE = re.compile(r"^(\d{4})–\d{2} (.+?)( men's| women's|) basketball (?:team|season)$")


def fold(name: str) -> str:
    """A school name for matching: accents, case and punctuation dropped."""
    s = unicodedata.normalize("NFKD", name).encode("ascii", "ignore").decode().lower().replace("&", " and ")
    return re.sub(r"[^a-z0-9]", "", re.sub(r"\bst\.? ", "saint ", s))


def get(url: str) -> bytes:
    with urllib.request.urlopen(urllib.request.Request(url, headers=AGENT), timeout=120) as r:
        return r.read()


def division_one(league: str) -> pl.DataFrame:
    """Every Division I team of every season: season, team_id, team_name."""
    d = pl.read_parquet(io.BytesIO(get(f"{RELEASES}/{league}_groups/{league}_team_group_seasons.parquet")))
    return (
        d.filter(pl.col("season").is_between(FIRST[league], LAST) & (pl.col("subdivision_id") == f"{league}:d1"))
        .select("season", pl.col("team_id").cast(pl.Int64), "team_name")
        .unique(["season", "team_id"])
        .sort("season", "team_id")
    )


def build_index(cache: Path) -> None:
    """Keep the dump index's basketball season articles, and where every block of the dump starts."""
    raw = bz2.open(io.BytesIO(get(f"{BASE}-index.txt.bz2")), "rt", encoding="utf-8")
    starts: list[int] = []
    with (cache / "articles.txt").open("w", encoding="utf-8") as out:
        for line in raw:
            offset, _, title = line.rstrip("\n").split(":", 2)
            if not starts or starts[-1] != int(offset):
                starts.append(int(offset))
            if " basketball " in title and TITLE.match(html.unescape(title)):
                out.write(f"{offset}:{html.unescape(title)}\n")
    (cache / "blocks.txt").write_text("\n".join(map(str, starts)))


def articles(cache: Path) -> dict[str, int]:
    pairs = (line.split(":", 1) for line in (cache / "articles.txt").read_text(encoding="utf-8").splitlines())
    return {title: int(offset) for offset, title in pairs}


def candidates(cache: Path) -> dict[tuple[str, int, int], list[str]]:
    """The article titles that may be each team's season, best first."""
    named: dict[tuple[int, str], list[tuple[str, str]]] = defaultdict(list)
    for title in articles(cache):
        if m := TITLE.match(title):
            named[(int(m[1]) + 1, fold(m[2]))].append((m[3].strip(), title))
    out = {}
    for league, gender in (("mbb", "men's"), ("wbb", "women's")):
        for season, team, name in division_one(league).iter_rows():
            found = [x for n in (name, *ALIASES.get(team, [])) for x in named.get((season, fold(n)), [])]
            # a title without either word is the men's team, or a women's team with a nickname of its own (Lady Bulldogs)
            found = [x for x in found if x[0] in (gender, "")]
            found.sort(key=lambda x: (x[0] != gender, not x[1].endswith("team")))
            out[(league, season, team)] = list(dict.fromkeys(t for _, t in found))
    return out


def read_pages(cache: Path) -> dict[str, dict]:
    path = cache / "pages.jsonl"
    if not path.exists():
        return {}
    return {p["title"]: p for p in map(json.loads, path.read_text(encoding="utf-8").splitlines())}


def fetch(cache: Path) -> None:
    """Read every candidate article, then the articles they redirect to."""
    where, starts = articles(cache), [int(x) for x in (cache / "blocks.txt").read_text().split()]
    want = {t for titles in candidates(cache).values() for t in titles}
    for _ in range(3):
        have = read_pages(cache)
        want |= {p["redirect"] for p in have.values() if p["redirect"] and p["title"] in want}
        blocks: dict[int, set[str]] = defaultdict(set)
        for title in want - have.keys():
            if title in where:
                blocks[where[title]].add(title)
        print(f"{len(blocks)} blocks to read", flush=True)
        with (cache / "pages.jsonl").open("a", encoding="utf-8") as out:
            for offset, titles in sorted(blocks.items()):
                end = starts[bisect.bisect_right(starts, offset)] - 1
                for page in read_block(offset, end):
                    if page["title"] in titles:
                        out.write(json.dumps(page, ensure_ascii=False) + "\n")


def read_block(offset: int, end: int) -> list[dict]:
    request = urllib.request.Request(f"{BASE}.xml.bz2", headers={**AGENT, "Range": f"bytes={offset}-{end}"})
    for attempt in range(5):
        try:
            with urllib.request.urlopen(request, timeout=60) as r:
                text = bz2.decompress(r.read()).decode()
            break
        except OSError:
            if attempt == 4:
                raise
            time.sleep(15 * (attempt + 1))
    pages = []
    for page in re.findall(r"<page>(.*?)</page>", text, re.S):
        redirect = re.search(r'<redirect title="(.*?)"', page)
        body = re.search(r"<text[^>]*>(.*?)</text>", page, re.S)
        pages.append(
            {
                "title": html.unescape(re.search(r"<title>(.*?)</title>", page)[1]),
                "rev": int(re.search(r"<revision>\s*<id>(\d+)</id>", page)[1]),
                "redirect": html.unescape(redirect[1]) if redirect else None,
                "text": html.unescape(body[1])[:15000] if body and not redirect else None,
            }
        )
    return pages


def infobox(text: str) -> dict[str, str]:
    """The infobox's fields. A `|` inside a link or a template does not end a field."""
    start = re.search(r"\{\{\s*Infobox", text, re.I)
    if not start:
        return {}
    fields, depth, piece, i = [], 0, "", start.start()
    while i < len(text):
        two = text[i : i + 2]
        if two in ("{{", "[["):
            depth, piece, i = depth + 1, piece + two, i + 2
        elif two in ("}}", "]]"):
            depth, piece, i = depth - 1, piece + two, i + 2
            if depth == 0:
                break
        elif text[i] == "|" and depth == 1:
            fields.append(piece)
            piece, i = "", i + 1
        else:
            piece, i = piece + text[i], i + 1
    fields.append(piece.removesuffix("}}"))
    out: dict[str, str] = {}
    for field in fields[1:]:
        key, eq, value = field.partition("=")
        if eq and value.strip():
            out.setdefault(key.strip().lower(), value.strip())
    return out


def clean(value: str) -> str:
    value = re.sub(r"<!--.*?-->|<ref[^>]*/>|<ref.*?(?:</ref>|$)", "", value, flags=re.S | re.I)
    value = re.sub(r"\{\{\s*(?:nowrap|small|nobold)\s*\|([^{}]*)\}\}", r"\1", value, flags=re.I)
    value = re.sub(r"\{\{\s*(?:plainlist|unbulleted list|ubl)\s*\|", "\n", value, flags=re.I)
    return re.sub(r"\{\{[^{}]*\}\}", "", value).replace("}}", "").replace("'''", "").replace("''", "")


def people(value: str) -> list[tuple[str, str | None, str | None]]:
    """(name, note, article) for each person in one infobox field."""
    out = []
    for part in re.split(r"<br\s*/?\s*>|\n\s*\*?|(?<=\]\])\s*,\s*(?=\[\[)", clean(value), flags=re.I):
        part = re.sub(r"</?[a-z][^>]*>", "", part, flags=re.I).strip(" *•,;")
        link = re.search(r"\[\[([^|\]]+)(?:\|([^\]]*))?\]\]", part)
        text = re.sub(r"\[\[(?:[^|\]]*\|)?([^\]]*)\]\]", r"\1", part)
        notes = re.findall(r"\(([^()]*)\)", text)
        name = re.sub(r"\s+", " ", re.sub(r"\([^()]*\)?", " ", text)).strip(" ,;-–0123456789")
        if name.lower() in ("vacant", "tba", "tbd", "n/a", "none"):
            continue
        if not name:
            # a line that only qualifies the person before it
            if notes and out:
                out[-1] = (out[-1][0], "; ".join(filter(None, [out[-1][1], *notes])), out[-1][2])
            continue
        out.append((name, "; ".join(n.strip() for n in notes) or None, link[1].strip() if link else None))
    return out


def article_for(titles: list[str], pages: dict[str, dict], womens: bool) -> dict | None:
    """The first candidate that is an article about the right team, following redirects."""
    for title in titles:
        for _ in range(3):
            page = pages.get(title)
            if page is None or not page["redirect"]:
                break
            title = page["redirect"]
        if page and page["text"] and is_womens(page["text"]) == womens:
            return page
    return None


def is_womens(text: str) -> bool:
    """Whether a season article is about a women's team, by which of the two words it uses more."""
    women = len(re.findall(r"\bwomen's", text, re.I))
    return women > len(re.findall(r"\bmen's", text, re.I))


def table(cache: Path) -> pl.DataFrame:
    pages, titles = read_pages(cache), candidates(cache)
    rows = []
    for league in FIRST:
        for season, team_id, team in division_one(league).iter_rows():
            page = article_for(titles[(league, season, team_id)], pages, league == "wbb")
            box = infobox(page["text"]) if page else {}
            seen: set[str] = set()
            for field in FIELDS:
                for name, note, link in people(box.get(field, "")):
                    if fold(name) in seen:
                        continue
                    seen.add(fold(name))
                    rows.append(
                        {
                            "league": league,
                            "season": season,
                            "team_id": team_id,
                            "team": team,
                            "coach_order": len(seen),
                            "coach_name": name,
                            "title": "associate head coach" if field == "assoc_coach" else "assistant coach",
                            "note": note,
                            "coach_article": link,
                            "source_article": page["title"],
                            "source_url": f"https://en.wikipedia.org/w/index.php?oldid={page['rev']}",
                            "license": LICENSE,
                        }
                    )
    return pl.DataFrame(rows, schema={"league": pl.String, **SCHEMA})


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("step", choices=("index", "pages", "table"))
    ap.add_argument("--cache", type=Path, required=True)
    a = ap.parse_args()
    a.cache.mkdir(parents=True, exist_ok=True)
    if a.step == "index":
        build_index(a.cache)
    elif a.step == "pages":
        fetch(a.cache)
    else:
        t = table(a.cache)
        # mtime=0: the same table is always the same file
        (HERE / "assistant_coaches.csv.gz").write_bytes(gzip.compress(t.write_csv().encode(), mtime=0))
        print(t.group_by("league", "season").agg(pl.n_unique("team_id"), pl.len()).sort("league", "season").rows())


if __name__ == "__main__":
    main()
