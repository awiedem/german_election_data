---
name: verify
description: Check GERDA data after a change. Use after editing anything in code/ that builds a dataset, after rebuilding files in data/**/final/, before handing a patch to the integrator, before a release, and when asked to verify, audit or test the election data. Picks the checks for the pipeline that changed, runs them, compares the rebuilt files with the committed version, and reports what passed, failed or could not run.
---

# Verify a GERDA change

A change is verified when the checks for its pipeline ran on the rebuilt data and passed, and the cells that differ from the committed version are the ones you meant to change. The checks read the built files in `data/**/final/`, so rebuild first: a check on old files says nothing about new code.

## 1. Pick the pipeline

| Changed | Run |
|---|---|
| `code/federal_elections/municipality_level/`, `code/shared/federal_*.R` | `federal-muni` |
| `code/federal_elections_wahlkreis/` | `federal-wahlkreis` |
| `code/state_elections/`, `code/shared/state_*.R` | `state` |
| `code/state_elections_wahlkreis/` | `state-wahlkreis` |
| `code/municipality_elections/` | `municipal` |
| `code/county_elections/` | `county` |
| `code/european_elections/` | `european` |
| `code/mayoral_elections/`, `code/landrat_elections/`, `code/shared/mayoral_mapping*`, `party_family.R`, `bb_own_name_label.R`, `restricted_losers_2026.R` | `mayoral` |
| `code/shared/mailin_raking.R` | `federal-muni european` |
| `code/shared/ags_remaps.R` | `municipal county` |
| `code/crosswalks/`, `code/shared/harmonization_audit.R` | `crosswalks`, after rebuilding every harmonized dataset |
| Any published table, or `code/export_excel.py` | also `excel`, after `python3 code/export_excel.py` |

## 2. Run the checks

From the repository root:

```sh
python3 .claude/skills/verify/run_checks.py state
python3 .claude/skills/verify/run_checks.py --list   # which scripts each pipeline runs
```

Single checks take up to two minutes. Run `all`, `crosswalks` and `excel` in the background.

- **PASS**: the script ran and exited 0. Read its log for warnings if the change could affect them.
- **FAIL**: read the log. Find out whether the data or the check is wrong before changing either. Do not loosen a check to make it pass; if its expectation is out of date, say so and propose the new one.
- **NOT RUN**: an input is missing, so there is no result. Many checkouts are sparse or hold Git LFS placeholders. A script that reads a placeholder can fail as if the data were wrong. Never report NOT RUN as a pass.

To get missing tracked inputs, check the size first (`git lfs ls-files --size --include "<path>"`), then `git lfs pull --include "<path>"`. In a sparse checkout, add the folder with `git sparse-checkout add <folder>` before pulling. Two kinds of input are never in git:

- `data/data_checks/harmonization/state_harm_*` ledgers: written by `02b_state_harm_21.R`, `04_state_harm_23.R` and `05_state_harm_25.R`.
- Files with names of losing candidates (`*_restricted.csv`, `st_stala_parsed.csv`, the full 2026 mayoral tables and others in `.gitignore`): absent from most checkouts. Never copy them into a patch, a log or a message.

The runner lists tracked files that the checks rewrote. Do not include those in the patch unless the change is meant to update them.

## 3. Compare with the committed version

The checks cannot tell an intended change from an accidental one. For each rebuilt `.rds`, get the committed version and compare it by key:

```sh
git show HEAD:data/state_elections/final/state_unharm.rds | git -c lfs.fetchinclude= lfs smudge > /tmp/before.rds
```

The empty `lfs.fetchinclude` matters: with a limited include list, the command silently returns a placeholder.

Report rows added and removed, and for every changed column the number of changed cells by state and year. Explain each state-year on the list. If one is unexpected, the change is not verified. If more than 20% of rows or municipalities drop out, give the counts before and after.

Keys: `ags` + `election_year` for most municipality files, plus `wkr_nr` for first votes and the date or round for mayoral files. Confirm the key is unique before merging.

## 4. What the checks do not cover

- **County federal results, county council elections and European elections** have no audit of their own. `county` only compares council results with other datasets and checks the historical tables (1969-1990), and `european` only tests the mail-in allocation. Compare state totals with the official result by hand.
- **A new election or state** is not in any pinned expectation. Compare at least the state totals and two or three municipalities with the source.
- **Other scripts in `code/checks/`** (`checks_mayor_panel.R`, `checks_mayoral_*.R`, `checks_federal_muni_25.R` and others) only print. They exit 0 even when they print `FAIL`, so read their output. `rebuild_*.R` builds data and is not a check.

A bug that no check caught needs a new check that fails on the old data and passes on the new. Add it to `code/checks/README.md` and to `CHECKS` in `run_checks.py`.

## 5. Known failures

None as of 2026-12-25 (c1a695e). If a check fails for a reason that cannot be fixed now, list it here with the exact FAIL lines, the cause and the date, and remove it once it is fixed.

## 6. Report

Give the verdict first: verified, not verified, or partly verified. Then list the commit or patch checked, the pipelines run, each FAIL with its cause, each NOT RUN with the missing input, and the changed cells from step 3. Follow "How we work" in `TODO.md` for who may change `main`.
