"""College baseball pitching lines added up from the plays, for the seasons whose NCAA box pages give no numbers.

``ncaa_baseball_player_stats`` lists each game's pitchers in 2013 and 2015 to 2023, but not what they did. The page's
pitching table is in order of appearance: the first name is the starter, and each "X to p for Y" play moves to X. Every
play is then charged to the man on the mound.

``build`` returns one season's table. ``against_official`` and ``against_splits`` measure it: the first against the
official lines of the seasons that have them, the second against the hits allowed in the NCAA's situational splits,
which cover every season.
"""

from __future__ import annotations

import difflib
import io
import re
import unicodedata
import urllib.request
from pathlib import Path

import polars as pl

SEASONS = (2013, *range(2015, 2024))
#: Seasons with official pitching lines, to measure the method on. 2012's pitching table is empty too.
OFFICIAL = (2014, 2024, 2025, 2026)
COUNTS = ("outs", "bf", "h", "hr_a", "bb", "so", "hb", "wp")
WHO = ("contest_id", "game_date", "team", "team_id", "player_id", "number", "name", "position")
HITS = {"single", "double", "triple", "home_run"}
#: Play types that don't end a plate appearance.
NOT_A_BATTER = {
    *("stolen_base", "caught_stealing", "pickoff", "wild_pitch", "passed_ball", "balk", "runner_advance"),
    *("substitution", "other", "unknown", "out"),
}
CHANGE = re.compile(r"^(.*?) to p(?:itcher)?\b(?: for (.*))?\s*\.?$", re.I)
NEW_PITCHER = re.compile(r"pitching change:\s*(.+?) replaces (.*)$", re.I)
TO_P = re.compile(r"\bto p(?:itcher)?\s*(?:\.|$|\bfor\b)", re.I)


def read(tag: str, season: int, inputs: Path | None = None) -> pl.DataFrame:
    """A season's file of a published release, from ``inputs`` when it is there."""
    name = f"{tag}_{season}.parquet"
    if inputs is not None and (inputs / name).exists():
        return pl.read_parquet(inputs / name)
    url = f"https://github.com/sportsdataverse/sportsdataverse-data/releases/download/{tag}/{name}"
    with urllib.request.urlopen(url, timeout=120) as r:
        return pl.read_parquet(io.BytesIO(r.read()))


# --- names --------------------------------------------------------------------------------------------------------


def words(name: str | None) -> list[str]:
    """A name's words, first name first, without accents, punctuation or suffixes."""
    s = unicodedata.normalize("NFKD", name or "").encode("ascii", "ignore").decode().lower()
    last, comma, first = s.partition(",")
    if comma:
        s = f"{first} {last}"
    s = re.sub(r"[^a-z\- ]", " ", s.replace("'", "").replace(".", " "))
    return [w for w in s.replace("-", " ").split() if w not in {"jr", "sr", "ii", "iii", "iv"}]


def score(play: str, listed: str) -> int:
    """How well a play's name fits a listed "First Last": 0 is not at all."""
    a, b = words(play), words(listed)
    if not a or not b:
        return 0
    if a == b:
        return 4
    if len(a) == 1:
        return 2 if a[0] in b[1:] else 0
    if a[-1] in b[1:] and b[0].startswith(a[0][0]):
        return 3
    return 1 if len(a[-1]) > 3 and "".join(b).endswith("".join(a[1:])) and b[0][0] == a[0][0] else 0


def only_best(scores: list[int]) -> int | None:
    top = max(scores, default=0)
    return scores.index(top) if top and scores.count(top) == 1 else None


def find(play: str, listed: list[str]) -> int | None:
    """The one listed name a play means, or None. Plays cut names short and misspell them."""
    scores = [score(play, n) for n in listed]
    if any(scores):  # two men it fits equally well: don't guess
        return only_best(scores)
    a, forms = "".join(words(play)), []  # nobody by that name: cut short or misspelled
    if len(a) < 4:
        return None
    for n in listed:
        w = words(n)
        last = "".join(w[1:])
        forms.append(["".join(w), (w[0][:1] if w else "") + last, last])
    cut = only_best([int(any(f.startswith(a) for f in fs)) for fs in forms])
    if cut is not None:
        return cut
    near = [max(difflib.SequenceMatcher(None, a, f).ratio() for f in fs) for fs in forms]
    top = max(near, default=0)
    return near.index(top) if top >= 0.8 and sum(x > top - 0.05 for x in near) == 1 else None


# --- the lines ----------------------------------------------------------------------------------------------------


def pitchers(stats: pl.DataFrame) -> dict[tuple[str, str], list[dict]]:
    """(contest, team) -> the men of the page's pitching table, in order of appearance."""
    s = stats.with_row_index("i")
    if "ip" in stats.columns and stats.filter(pl.col("category") == "pitching").height:
        s = s.filter(pl.col("category") == "pitching")
    else:  # batting, pitching and fielding follow each other, each ending in the team's own total row
        total = (pl.col("name") == pl.col("team")).cast(pl.Int32)
        s = s.with_columns((total.cum_sum().over("contest_id", "team") - total).alias("table"))
        s = s.filter(pl.col("table") == 1)
    s = s.filter(pl.col("name").is_not_null() & (pl.col("name") != pl.col("team"))).sort("i")
    out: dict[tuple[str, str], list[dict]] = {}
    for row in s.select(WHO).iter_rows(named=True):
        out.setdefault((row["contest_id"], row["team"]), []).append(row)
    return out


def charge(plays: pl.DataFrame, listed: dict[tuple[str, str], list[dict]]) -> tuple[dict, dict]:
    """Every play charged to the man on the mound, and each team-game's pitching changes that name nobody listed."""
    rows: dict[tuple[str, str, int], dict[str, int]] = {}
    unmatched: dict[tuple[str, str], int] = {}
    names = {k: [p["name"] for p in v] for k, v in listed.items()}
    contest, now = None, {}
    cols = ("contest_id", "batting", "fielding", "play_type", "outs_on_play", "description")
    for c, bat, fld, kind, outs, text in plays.select(cols).iter_rows():
        if c != contest:
            contest, now = c, {}
        for t in (bat, fld):
            now.setdefault(t, 0)
            unmatched.setdefault((c, t), 0)
        text = text or ""
        if kind == "substitution":
            other = NEW_PITCHER.search(text)
            if other or TO_P.search(text):
                m = other or CHANGE.match(text.strip())
                new = m.group(1) if m else ""
                hit = [(t, find(new, names.get((c, t), []))) for t in (fld, bat)]
                hit = [(score(new, names[c, t][i]), t, i) for t, i in hit if i is not None]
                if hit:  # now and then the change is written in the other half-inning; the fielding team wins a tie
                    _, t, i = max(hit, key=lambda h: h[0])
                    now[t] = i
                else:  # the next man in the table who has not pitched
                    unmatched[c, fld] += 1
                    after = range(now[fld] + 1, len(names.get((c, fld), [])))
                    now[fld] = next((i for i in after if (c, fld, i) not in rows), now[fld])
            continue
        r = rows.setdefault((c, fld, now[fld]), dict.fromkeys(COUNTS, 0))
        low = text.lower()
        r["outs"] += outs or 0
        r["bf"] += kind not in NOT_A_BATTER
        r["h"] += kind in HITS
        r["hr_a"] += kind == "home_run"
        r["bb"] += kind == "walk" or "intentionally walked" in low
        r["so"] += "struck out" in low
        r["hb"] += kind == "hit_by_pitch"
        r["wp"] += kind == "wild_pitch" or "wild pitch" in low
    return rows, unmatched


def build(season: int, inputs: Path | None = None) -> pl.DataFrame:
    """One row per pitcher and game with a play against him."""
    stats = read("ncaa_baseball_player_stats", season, inputs)
    listed = pitchers(stats)
    plays = read("ncaa_baseball_pbp", season, inputs)
    # from 2017 on the plays also have games that are not on the player pages
    plays = plays.filter(pl.col("contest_id").is_in(stats["contest_id"].unique().implode()))
    page, play = {}, {}
    for c, t in listed:
        page.setdefault(c, set()).add(t)
    for c, a, b in plays.select("contest_id", "batting", "fielding").unique().iter_rows():
        play.setdefault(c, set()).update((a, b))
    for c, teams in play.items():  # one team named differently on the two pages
        lone, other = teams - page.get(c, set()), page.get(c, set()) - teams
        if len(lone) == 1 and len(other) == 1:
            listed[c, lone.pop()] = listed[c, other.pop()]
    rows, unmatched = charge(plays, listed)
    out = []
    for (c, t, i), counts in rows.items():
        men = listed.get((c, t), [])
        if i < len(men):
            innings = f"{counts['outs'] // 3}.{counts['outs'] % 3}"
            line = {"app_order": i + 1, "ip": innings, **counts, "changes_unmatched": unmatched[c, t]}
            out.append({**men[i], **line, "season": season})
    order = pl.col("contest_id").cast(pl.Int64)
    return pl.DataFrame(out, infer_schema_length=None).sort(order, "team", "app_order", maintain_order=True)


# --- how good it is -----------------------------------------------------------------------------------------------


def against_official(table: pl.DataFrame, stats: pl.DataFrame) -> dict[str, float]:
    """Percent of the official lines of the games with plays that are found, and that agree."""
    ip = pl.col("ip").cast(pl.Float64, strict=False)
    lines = stats.filter((pl.col("category") == "pitching") & (pl.col("name") != pl.col("team")) & ip.is_not_null())
    lines = lines.filter(pl.col("contest_id").is_in(table["contest_id"].unique().implode())).select(
        *("contest_id", "player_id", "name"),
        (ip.floor() * 3 + ((ip - ip.floor()) * 10).round()).cast(pl.Int64).alias("outs_o"),
        *(pl.col(c).cast(pl.Int64, strict=False).fill_null(0).alias(f"{c}_o") for c in COUNTS if c != "outs"),
    )
    both = lines.join(table, on=["contest_id", "player_id", "name"])
    same = {c: pl.col(c) == pl.col(f"{c}_o") for c in COUNTS}
    exact = both.select(
        pl.all_horizontal(same[c] for c in ("outs", "h", "bb", "so")).mean().alias("four"),
        *(e.mean().alias(c) for c, e in same.items()),
    ).row(0, named=True)
    return {"found": 100 * both.height / lines.height, **{c: 100 * v for c, v in exact.items()}}


def against_splits(table: pl.DataFrame, splits: pl.DataFrame) -> dict[str, float]:
    """Percent of lines with the hits allowed of the NCAA's splits (with runners on, bases empty; ``emtpy`` is theirs)."""

    def by_name(frame: pl.DataFrame, name: str) -> pl.DataFrame:
        key = pl.col(name).map_elements(lambda n: " ".join(sorted(words(n))), return_dtype=pl.String)
        frame = frame.with_columns(key.alias("key")).filter(pl.col("key") != "")
        return frame.filter(pl.len().over("contest_id", "key") == 1)

    halves = ("runners", "emtpy")
    known = splits.filter(
        (pl.col("category") == "pitching") & pl.any_horizontal(pl.col(c).is_not_null() for c in halves)
    ).with_columns(
        pl.sum_horizontal(pl.col(c).str.extract(r"^(\d+)-\d+$").cast(pl.Int64) for c in halves).alias("hits")
    )
    both = by_name(table, "name").join(
        by_name(known, "player").select("contest_id", "key", "hits"), on=["contest_id", "key"]
    )
    return {"found": 100 * both.height / table.height, "h": 100 * (both["h"] == both["hits"]).mean()}
