# Codex review brief, round 2: the fixes to round 1 only

Read-only. Do not open data files (`*.rds`, `*.csv`, `*.xlsx`). Read only:

- `review/muni_harm_share_weights_2026-12-02/codex_round1.md`, now part of `codex_review.md` (your round-1
  findings and the answers);
- `code/checks/check_muni_harm_pooled_shares.R` (untracked; changed since round
  1: header, test 0 "coverage", `miss_c` in test 1, new test 1b "fallback
  rows", and the `na_t` / `map` / `drop_u` block before test 2);
- `git diff -- docs/codebook.qmd` (only the first sentence of "Party shares of
  merged municipalities (December 2026)" and the sentence starting "Every
  party's statewide share" changed since round 1);
- `code/municipality_elections/pool_party_shares.R` lines 1-25 (comment only).

For context, the build rules the check mirrors: `02_municipal_harm.R` lines
605-640 (counts summed with `na.rm = TRUE`; `number_voters` NA when a
predecessor has votes but a withheld count) and `pool_party_shares.R` (one
weight base per target: number_voters, else eligible_voters, else population,
else the crosswalk weight alone; population comes from the crosswalk).

Measured (not shareable data): on the old build tests 1, 1b and 2 fail; on the
rebuild all 8 tests pass (1b: 47 rows per file, all population-based). Mutation
tests are described in `codex_round1.md`.

Question: do the changes resolve round-1 findings 1, 2, 3, 5 and 6 without
introducing new false failures, vacuous passes or wrong statements? Report only
problems in the changed parts. Format: one list, each finding tagged
Important / Nit / Pre-existing with file:line, evidence and a failure scenario.
Say explicitly if there is nothing Important.
