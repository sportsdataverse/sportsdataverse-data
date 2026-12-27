"""A second reader for the saved NCAA pages, used only to check a finished table.

It is built on Python's own html.parser and shares no code with `ncaa_pages.py`, so a mistake there shows up as a
difference. `differences` compares the rows stored in a parquet file with what this reader finds on the page.
"""

from html.parser import HTMLParser

VOID = {"br", "img", "input", "meta", "link", "hr"}


class Tables(HTMLParser):
    """Rows as (title, table part, first team, second team, [(cell text, bold text, columns spanned)])."""

    def __init__(self):
        super().__init__(convert_charrefs=True)
        self.out, self.title, self.part, self.head, self.row, self.cell = [], "", None, [], [], None
        self.in_title = self.in_table = False
        self.bold = 0

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if tag == "div" and attrs.get("class") == "card-header":
            self.in_title, self.title = True, ""
        elif tag == "table":
            self.in_table = attrs.get("class") == "table"
        elif self.in_table:
            if tag in ("thead", "tbody", "tfoot"):
                self.part = tag
            elif tag == "tr":
                self.row = []
            elif tag in ("td", "th"):
                self.cell = ["", "", int(attrs.get("colspan", 1))]
            elif tag == "b":
                self.bold += 1

    def handle_data(self, data):
        if self.in_title:
            self.title += data
        elif self.in_table and self.cell is not None:
            self.cell[0] += data
            if self.bold:
                self.cell[1] += data

    def handle_endtag(self, tag):
        if tag == "div":
            self.in_title = False
        elif tag == "table":
            self.in_table = False
        elif self.in_table and tag == "b":
            self.bold -= 1
        elif self.in_table and tag in ("td", "th", "tr"):
            if self.cell is not None:  # the page leaves the cell of `End of 1st Half` open
                self.row.append((self.cell[0].strip(), self.cell[1].strip(), self.cell[2]))
                self.cell = None
            if tag == "tr" and self.part == "thead":
                self.head = [c[0] for c in self.row]
            elif tag == "tr":
                self.out.append((self.title.strip(), self.part, self.head[-3], self.head[-1], self.row))


class Drives(HTMLParser):
    """Rows as (quarter, drive class, [team, result, detail, score], situation, play text)."""

    def __init__(self):
        super().__init__(convert_charrefs=True)
        self.out, self.quarter, self.drive, self.situation = [], None, None, None
        self.in_quarter = self.in_header = False
        self.span = None

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if tag == "h1":
            self.in_quarter, self.quarter, self.drive = True, "", None
        elif tag == "h5":
            self.in_header, self.drive, self.situation = True, (attrs.get("class"), []), None
        elif self.in_header:
            # the second header cell is the drive's result, and the span inside it the detail
            in_result = tag == "span" and len(self.drive[1]) == 2
            if in_result or (tag == "div" and attrs.get("class") in ("headerLeft", "headerRight")):
                self.drive[1].append("")
        elif tag == "span" and self.drive:
            self.span = ["style" in attrs, ""]

    def handle_data(self, data):
        if self.in_quarter:
            self.quarter += data
        elif self.in_header and self.drive[1]:
            self.drive[1][-1] += data
        elif self.span:
            self.span[1] += data

    def handle_endtag(self, tag):
        if tag == "h1":
            self.in_quarter = False
        elif tag == "h5":
            self.in_header = False
        elif tag == "span" and self.span:
            (is_situation, value), self.span = self.span, None
            if is_situation:
                self.situation = value.strip()
            elif self.situation is not None:
                kind, cells = self.drive
                self.out.append((self.quarter.strip(), kind, [c.strip() for c in cells], self.situation, value.strip()))
                self.situation = None


def second_reading(football, page):
    parser = Drives() if football else Tables()
    # HTML has one line break: a carriage return, alone or before a line feed, is read as a line feed. lxml does so itself.
    parser.feed(page.replace("\r\n", "\n").replace("\r", "\n"))
    parser.close()
    return parser.out


def as_read(football, row):
    """A stored row in the second reader's form."""
    cell = {k: v or "" for k, v in row.items()}
    if football:
        header = [cell[f"drive.{part}"] for part in ("team", "result", "detail", "score")]
        return cell["period"], cell["drive.class"], header, cell["situation"], cell["text"]
    timed = "Time" in row
    if timed and row["both_text"] is not None:
        cells = [(cell["Time"], "", 1), (cell["both_text"], cell["both_bold"], 3)] if row["Time"] else [(cell["both_text"], cell["both_bold"], 4)]
        unused = ("team_1_text", "team_1_bold", "Score", "team_2_text", "team_2_bold")
    else:
        cells = [(cell["Time"], "", 1)] if timed else []
        cells += [
            (cell["team_1_text"], cell.get("team_1_bold", ""), 1),
            (cell["Score"], "", 1),
            (cell["team_2_text"], cell.get("team_2_bold", ""), 1),
        ]
        unused = ("both_bold",)
    if any(cell.get(name) for name in unused):
        return "a value in a cell the row doesn't have"
    return cell["period"], cell["section"], cell["team_1"], cell["team_2"], cells


def differences(football, stored, page):
    """[description of each stored row that isn't the page's row in that place]."""
    want, got = second_reading(football, page), [as_read(football, row) for row in stored]
    found = [f"row {i}: page {w!r:.200}, stored {g!r:.200}" for i, (w, g) in enumerate(zip(want, got, strict=False)) if w != g]
    return found + ([f"{len(want)} rows on the page, {len(got)} stored"] if len(want) != len(got) else [])
