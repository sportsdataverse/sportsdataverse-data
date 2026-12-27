"""Print the workflow's job list from LEAGUE (a league or `all`) and SEASONS (`all`, `ends`, or a list of seasons)."""

import json
import os
import sys

from seasons import SEASONS

leagues = list(SEASONS) if os.environ["LEAGUE"] == "all" else [os.environ["LEAGUE"]]
asked = os.environ["SEASONS"].split()
runs = []
for league in leagues:
    known = SEASONS[league]
    if asked == ["all"]:
        seasons = known
    elif asked == ["ends"]:
        seasons = (known[0], known[-1])
    else:
        seasons = sorted({int(s) for s in asked} & set(known))
    runs += [{"league": league, "season": s} for s in seasons]
if not runs:
    sys.exit(f"no unsigned season among {asked}")
print("leagues=" + json.dumps(sorted({r["league"] for r in runs})))
print("runs=" + json.dumps(runs))
