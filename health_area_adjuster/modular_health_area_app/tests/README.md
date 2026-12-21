# Tests

Checks for the health area app, run on copies of the November 2026 maps. They were written before the rewrite so each stage has a clear target: the problems we know about must go away, and nothing that works now may break.

## Running them

From the app folder:

```sh
Rscript tests/fetch_data.R             # once: copy the maps (needs the SSH tunnel and .env; read-only)
Rscript tests/run_tests.R              # everyday run
Rscript tests/run_tests.R maps         # one group: maps, replay or rules
Rscript tests/run_tests.R --full       # also replays the large districts; run at the end of each stage
```

The copies and results stay in `tests/data/`, which git ignores. This repository is public, so never commit them.

## Reading the results

| Status | Meaning |
|---|---|
| pass | Works |
| KNOWN | A problem recorded when the rewrite started, still to be fixed |
| FIXED | Was a known problem and now passes |
| FAIL | Newly broken. The run ends with an error |
| NOT RUN | Could not run, for example without the database tunnel |

`--baseline` records the current failures as known. Only use it when the list itself has to change, because it hides new failures.

The `stage` column is the rewrite stage that has to make the check pass: 2 boundary clean-up, 3 editor, 4 drafts, 5 publishing, 6 outputs and November data.

## What is checked

- **maps**: the stored health area and team maps. Gaps, overlaps, spill, areas in several pieces, sites outside their own area, painting against outline, team numbering and names, population totals.
- **replay**: what the app would save today. The painted cells go through the app's own browser code (`www/paint-app.js`) and save step, and refined maps are refined again with no edits. Also measures the drafts users saved before any clean-up script.
- **rules**: past bugs that must stay fixed, and the publishing rules. The publishing checks use temporary copies of the tables that exist only for that session, so nothing real is written.

`PLANNED` in `checks_rules.R` lists agreed behaviour that has no code yet. Each entry becomes a real check in its stage.

These checks do not click through the screens. That still has to be done in a browser.
