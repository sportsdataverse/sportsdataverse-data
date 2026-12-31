# Two faults in past ESPN basketball games

[sportsdataverse-py #2081](https://github.com/sportsdataverse/sportsdataverse-py/pull/2081) reads these games
correctly. The released files were built before it. There are two plans, chosen with `--plan`: `games` (the default, 27 games that
`games.py` lists, published in December 2026) and `free_throws` ([below](#the-other-technical-free-throws)).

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

## The other technical free throws

The `free_throws` plan corrects the second fault everywhere else: 786 free throws, 627 made and 159 missed, in 549 games
of 77 seasons (NBA and WNBA from 2002, college from 2008). A team that has just scored keeps the ball only through the
other side's technical, so its free throws there aren't second-chance plays. Its values are in `free_throws.parquet`, its
row counts in `free_throw_rows.json`.

The 335 NBA and WNBA plays are typed as technical free throws. ESPN types every college free throw alike, so there the
package takes each one at a technical foul's clock (`_after_basket` in `nba_second_chance.py`). A personal foul's free throw
at that clock goes with it: about 15 of the 451 college plays look like the scorer's own and-one, such as Tyaunna
Marshall's in women's game 323640059. They stay in, so these files hold what a new build would.

- **plays:** `is_second_chance_play` turns false on those free throws, and `sc_play_pts` turns 0 on the made ones. Nothing
  else changes.
- **boxes:** the second-chance attempts, points, percentages and points per possession (`sc_*`, `opp_sc_*`) follow, by the same rule.

The value before is the released one. Built again with sportsdataverse-py 83f1bcbc, the second-chance columns of these boxes
came out as released, value for value; the value after is the same build with the rule of d105cc57.

Three things are left out:

- **WNBA 2002 team boxes.** The release starts in 2003, so games 220807005 and 220713016 get only plays and player boxes.
- **Seasons in progress.** Women's college 2027 is right already. The NBA's daily job runs older code, so it would undo a
  correction of 2027.
- **Three-pointers worth 2.** 24 plays of four NBA games (2002, 2022, 2023) hold 2 in `sc_play_pts`. That is another fault.

Publish one league a day; the workflow refuses `all` for this plan. A league can use up GitHub's 1,000 requests an hour (the
NBA has 225 files, about five requests each). The job then waits for the next hour, so a long pause is normal.

## Check the release before scheduling work

Run the following in this directory, with the dependencies in
[`requirements.txt`](../ncaa_swapped_scores/requirements.txt) and authenticated GitHub CLI access.

```sh
python fix_plays.py mbb --audit > mbb.jsonl
python fix_plays.py wbb --audit > wbb.jsonl
python fix_plays.py wnba --audit > wnba.jsonl
for league in nba wnba mbb wbb; do
  python fix_plays.py "$league" --plan free_throws --audit > "$league-free-throws.jsonl"
done
```

The first three check the default plan, `games`, which has no NBA season. The loop checks `free_throws`. Audit the plan
you are about to run.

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
If the source actually changed, review both builds, the plan checksum in `games.py`, and the affected game
counts in the plan's row file (`rows.json` or `free_throw_rows.json`) together. The counts come from the corresponding SHA-verified release parquets.
Shots can have repeated free throws at the same clock, so their row positions and identity cells matter.

## Operator checks

Run [the manual workflow](../../.github/workflows/espn-play-fixes.yml) only when ready. It takes the plan and one league or
all, and defaults to a dry run of `games`.
Each season requires a fresh output folder. Nothing uploads until every season of the run has been built and checked.
The plan records the parquet, CSV (plain or gzip) and RDS digests even for already-correct tables. Before the
first upload of a season, every file must still match its recorded source or result. If one moved, stop and
repeat the checks. Release updates are separate operations, so keep competing publishers idle throughout.

Corrected files and replaced parquets are kept for 90 days. If an upload breaks off between deletion and
replacement, use **Re-run failed jobs** on the same run, so the publish job gets its original artifact. Don't use **Re-run
all jobs** or start a new run: those build again from half-replaced files and stop. Only a retry (`--resume` from the CLI)
may restore a missing changed file, and only if the failed job recorded that exact file and manifest digest
in `pending-upload.json`. A missing marker, an unrelated deletion or a missing unchanged companion blocks recovery.
Files already at their checked result are skipped on retry.

Run `python -m unittest test_fix_plays` for offline checks. `team_boxes.json` contains column projections,
types and source SHA-256s for the released MBB 2013, WBB 2009 and WNBA 2003 team boxes, plus release digests
for the WNBA retry tests, and the released NBA 2005 boxes for `free_throws`. The tests use the values in `cells.parquet`
and `free_throws.parquet`, and never contact GitHub.
