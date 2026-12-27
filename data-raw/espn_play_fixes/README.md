# Two faults in 27 ESPN basketball games

[sportsdataverse-py #2081](https://github.com/sportsdataverse/sportsdataverse-py/pull/2081) reads these games
correctly. The released files were built before it. `games.py` lists the games.

- **Wrong team, 14 games** (men 2006, 2012 and 2013, women 2013, WNBA 2003). ESPN logged a player, or a whole club, under
  a team that isn't in the game. Those plays counted for neither club. Now each goes to the club it belongs to, and
  the score, the possessions and the win probability follow. 11 of the 14 games end on the official score, up from 4.
  253510006 and 260692440 come within four points of it, and ESPN's log of 313342565 is incomplete.
- **Technical fouls, 13 games** (men 2008 and 2009, women 2008 and 2009). 27 made free throws of a technical foul counted as
  second-chance points.

| Files | Columns that change |
|:--|:--|
| plays | the team, the score, the possession and second-chance columns, win probability |
| shots | `team_id`, and the team's name where it was the other club's |
| team boxes, player boxes | the second-chance columns (`sc_*`, `opp_sc_*`) |

`cells.parquet` holds every value: the table, the game, the row's place in the game, the column, and the value before and
after, as JSON. Both sides are builds of the same saved ESPN pages, by sportsdataverse-py 83f1bcbc and by d105cc57
(#2081). A value listed as the same before and after only says which row it is.

`fix_plays.py` writes the new values into the released files:

- It stops if a listed cell holds anything but the value before (numbers with decimals to six places), and leaves a
  table alone that holds every new value.
- **parquet:** exactly the listed cells may differ from the released file.
- **csv:** the released rows, written again, must give the released bytes. Then the new ones are written.
- **rds:** every column in the released file must be what the parquet gives. Changed columns are replaced, and every other
  byte stays.

## Check the release before scheduling work

Run the following in this directory, with the dependencies in
[`requirements.txt`](../ncaa_swapped_scores/requirements.txt) and authenticated GitHub CLI access.

```sh
python fix_plays.py mbb --audit > mbb.jsonl
python fix_plays.py wbb --audit > wbb.jsonl
python fix_plays.py wnba --audit > wnba.jsonl
```

This reads the public asset list and the parquet files. It never builds, uploads, or stamps a release.
To check just one season from a producer checkout, use for example
`python fix_plays.py mbb 2013 --audit --local /path/to/hoopR-mbb-data/mbb`. Local files under
`TABLE/parquet/` must have GitHub's current SHA-256. A missing local file never falls back to a download.

The report has one JSON line per table and the command exits nonzero if any table is blocked.
A passing parquet audit still requires the full CSV and RDS comparisons before publication.

| State | Action |
|:--|:--|
| `before` | All edits match the captured baseline. Eligible for a later dry run. |
| `after` | All edits match the captured fix. Verify companion files and leave the table alone. |
| `partial` | Old and new values coexist. Recover the consistent source before trying again. |
| `conflict` | At least one value matches neither capture. Compare the example for each game and field with the source. |
| `stale` | The file does not match the release digest. Refresh the local copy or repeat the audit. |
| `insufficient`, `duplicate`, `malformed` | Check missing assets, game row counts, keys, schema and formats. |

Older possessions and second-chance counts can differ even when the teams and play IDs match. In that case
wait for a compatible upstream release (83f1bcbc or later), then repeat the audit. Never substitute the current
values into the before column or infer points for a truncated game. Each table must match one complete side.
If the source actually changed, review both builds, the plan checksum in `review.py`, and the affected game
counts in `rows.json` together. The counts come from the corresponding SHA-verified release parquets.
Shots can have repeated free throws at the same clock, so their row positions and identity cells matter.

## Operator checks

Run [the manual workflow](../../.github/workflows/espn-play-fixes.yml) only when ready. It defaults to a dry run.
Each season requires a fresh output folder. Nothing uploads until all nine seasons have been built and checked.
The plan records the parquet, CSV (plain or gzip) and RDS digests even for already-correct tables. Before the
first upload of a season, every file must still match its recorded source or result. If one moved, stop and
repeat the checks. Release updates are separate operations, so keep competing publishers idle throughout.

Corrected files and replaced parquets are kept for 90 days. If an upload breaks off between deletion and
replacement, re-run the failed publish job with its original artifact. Only a retry (`--resume` from the CLI)
may restore a missing changed file, and only if the failed job recorded that exact file and manifest digest
in `pending-upload.json`. A missing marker, an unrelated deletion or a missing unchanged companion blocks recovery.
Files already at their checked result are skipped on retry.

Run `python -m unittest test_fix_plays` for offline checks. `team_boxes.json` contains column projections,
types and source SHA-256s for the released MBB 2013, WBB 2009 and WNBA 2003 team boxes, plus release digests
for the WNBA retry tests. The tests use the two builds in `cells.parquet` and never contact GitHub.
