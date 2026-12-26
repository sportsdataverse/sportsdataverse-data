"""Read the play-by-play section of a saved stats.ncaa.org page: one dict per row, in page order.

Every cell keeps the page's own text. Only the spaces around it are trimmed; nothing is parsed out of it or
corrected. Markup outside the shapes below raises `Layout`, so a changed page stops a build instead of losing plays.
The page must also be whole and hold no table the reader doesn't know.
"""

import re

from lxml import html

BASKETBALL, BASEBALL, FOOTBALL = "basketball", "baseball", "football"
DRIVE = ("drive.class", "drive.team", "drive.result", "drive.detail", "drive.score")
# the page names two columns after the teams, so the first one listed is `team_1` and the second `team_2`
COLUMNS = {
    BASKETBALL: (
        *("period", "section", "Time", "team_1", "team_1_text", "team_1_bold", "Score", "team_2", "team_2_text", "team_2_bold"),
        *("both_text", "both_bold"),
    ),
    BASEBALL: ("period", "section", "team_1", "team_1_text", "Score", "team_2", "team_2_text"),
    FOOTBALL: ("period", "situation", "text", *DRIVE),
}


class Layout(ValueError):
    """The page is not laid out the way this reader knows."""


def text(element):
    return element.text_content().strip() or None


def bold(element):
    """The part of a cell the page prints in bold: the player's name, since 2019."""
    return "".join(b.text_content() for b in element.iter("b")).strip() or None


def only_elements(*parents):
    """Raise when text sits directly in one of these elements, between the parts that are read."""
    for parent in parents:
        for found in (parent.text, *(child.tail for child in parent)):
            if found and found.strip():
                raise Layout(f"text outside the known cells: {found.strip()!r:.80}")


def whole_page(page):
    """The parsed page. One that is cut short, is something else (an error page), or has an unknown table raises."""
    if not page.rstrip().endswith("</html>"):
        raise Layout("the page is cut short")
    root = html.fromstring(page)
    if len(others := root.xpath('//table[not(@class="table")]')) != 3:
        raise Layout(f"{len(others)} tables beside the plays")
    return root


def missing_periods(sport, page):
    """How many periods have a score at the top of the page but no play section below: a gap on the site itself."""
    root = whole_page(page)
    names, *teams = root.xpath('//table[@style="border-collapse: collapse"]/tr')[:3] or [[]]
    scored = sum(
        bool(re.fullmatch(r"\d+(OT)?", text(name) or "")) and any(i < len(team) and text(team[i]) for team in teams) for i, name in enumerate(names)
    )
    if sport == FOOTBALL:  # every overtime of a game is printed under one `1st OT` heading
        return max(min(scored, 5) - len(root.xpath('//div[@class="drives"]')), 0)
    return max(scored - len(root.xpath('//table[@class="table"]')), 0)


def tables(page, timed):
    """Basketball (`timed`) and baseball: one table per period or inning."""
    root = whole_page(page)
    cards = root.xpath('//div[@class="card table-responsive"]')
    if len(cards) != len(root.xpath('//table[@class="table"]')):
        raise Layout("play tables and their cards don't match")
    for card in cards:
        titles = card.xpath('./div[@class="card-header"]')
        found = card.xpath('./div[@class="card-body"]/table[@class="table"]')
        if len(titles) != 1 or len(found) != 1:
            raise Layout("a card without one title and one table")
        head, *parts = found[0]
        if head.tag != "thead" or any(p.tag not in ("tbody", "tfoot") for p in parts):
            raise Layout("table parts")
        only_elements(card, found[0].getparent(), found[0], head, *parts, *(tr for part in parts for tr in part))
        names = [text(c) for c in head.xpath("./tr/th")]
        if len(names) != (4 if timed else 3) or names[-2] != "Score" or (timed and names[0] != "Time"):
            raise Layout(f"table header {names}")
        for part in parts:
            for tr in part:
                cells = list(tr)
                if tr.tag != "tr" or any(c.tag != "td" for c in cells):
                    raise Layout("a table row that is not td cells")
                row = {"period": text(titles[0]), "section": part.tag, "team_1": names[-3], "team_2": names[-1]}
                spans = [int(c.get("colspan", 1)) for c in cells]
                if spans == [1] * len(names):
                    row |= {"team_1_text": text(cells[-3]), "Score": text(cells[-2]), "team_2_text": text(cells[-1])}
                    if timed:
                        row |= {"Time": text(cells[0]), "team_1_bold": bold(cells[1]), "team_2_bold": bold(cells[3])}
                elif timed and spans in ([1, 3], [4]):
                    row |= {"Time": text(cells[0]) if len(cells) == 2 else None, "both_text": text(cells[-1]), "both_bold": bold(cells[-1])}
                else:
                    raise Layout(f"row spans {spans}")
                yield row


def drives(page):
    """Football: quarters, then drives, then plays."""
    root = whole_page(page)
    blocks = root.xpath('//div[@class="drives"]')
    if not blocks or len(blocks) != len(root.xpath("//h1")):
        raise Layout("quarters and their titles don't match")
    if len(root.xpath("//h5")) != sum(len(b.xpath("./h5")) for b in blocks):
        raise Layout("a drive is outside the known quarters")
    for block in blocks:
        title = block.getprevious()
        if title is None or title.xpath("count(./h1)") != 1:
            raise Layout("a quarter without a title")
        parts = list(block)
        if [p.tag for p in parts] != ["h5", "div"] * (len(parts) // 2):
            raise Layout("drives are not header and body pairs")
        for header, body in zip(parts[::2], parts[1::2], strict=True):
            kind = header.get("class")
            if kind != body.get("class") or kind not in ("scoring_play", "non_scoring_play") or len(header) != 1:
                raise Layout("drive class")
            cells = list(header[0])
            if [c.get("class") for c in cells] != ["headerLeft", "headerLeft", "headerRight"] or len(cells[1].xpath("./span")) != 1:
                raise Layout("drive header")
            only_elements(block, header, header[0], body, *body)
            if any(c.tail and c.tail.strip() for c in cells[1]):
                raise Layout("text after the drive's detail")
            result, detail = (cells[1].text or "").strip() or None, text(cells[1].xpath("./span")[0])
            drive = dict(zip(DRIVE, (kind, text(cells[0]), result, detail, text(cells[2])), strict=True))
            for play in body:
                if play.tag == "br":
                    continue
                if play.tag != "div" or [s.tag for s in play] != ["span", "span"]:
                    raise Layout("a play that is not two spans")
                yield {"period": text(title), "situation": text(play[0]), "text": text(play[1])} | drive


def rows(sport, page):
    return drives(page) if sport == FOOTBALL else tables(page, sport == BASKETBALL)


def is_play(row):
    """False for the closing rows of a table (`End of 1st Half`, an inning's totals)."""
    return row.get("section") != "tfoot"
