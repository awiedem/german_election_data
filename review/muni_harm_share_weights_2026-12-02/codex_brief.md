# Codex review brief: party-share weighting in the municipal council harmonisation

Read-only review. Work only from the files listed here; do not explore the rest
of the repository and do not open data files (`*.rds`, `*.csv`, `*.xlsx` are
LFS pointer stubs in this worktree anyway).

## What changed

GERDA's municipal council harmonisation maps council election results onto
2021 (`municipal_harm`) and 2025 (`municipal_harm_25`) municipal boundaries.
Counts (`eligible_voters`, `number_voters`, `valid_votes`) were and are summed
with weight `pop_cw` (share of the source unit's population that lies in the
target). Party shares were averaged with `weighted.mean(share, w = pop_cw)`.
`pop_cw` is 1 for every whole municipality that merged, so each merged village
counted as much as the town it joined. The fix pools shares over voters:

    share_T = sum_i(share_i * pop_cw_i * number_voters_i) / sum_i(pop_cw_i * number_voters_i)

with a per-target fallback when a contributing predecessor has no voter count
(eligible_voters, then population, then pop_cw alone), NA shares counted as 0
in the pool, pooled 0 -> NA as before, and single-contributor targets computed
with the old arithmetic (x * w / w) so they stay bit-identical.

Files to read:
- `git diff -- code/ docs/` (02_municipal_harm.R, 03_municipal_harm_25.R, codebook.qmd/.md)
- `code/municipality_elections/pool_party_shares.R` (new, untracked)
- `code/checks/check_muni_harm_pooled_shares.R` (new, untracked)
- for context only: `code/municipality_elections/02_municipal_harm.R` lines 600-870,
  `code/municipality_elections/03_municipal_harm_25.R` lines 470-560,
  `code/municipality_elections/st_2009_same_territory.R`,
  `code/municipality_elections/harm_joint_list_credits.R`,
  `gerda_flag_max` in `code/shared/harmonization_audit.R`.

## Project rules that matter here (from the project CLAUDE.md, not in this worktree)

- AGS codes are 8-character strings, never numeric. Raw data is read-only.
- "Municipal elections: hybrid, weighted sum for voter counts, weighted mean for
  party shares. Do NOT change this to the federal counts pattern without careful
  consideration": in Kumulieren states (BW, HE, ...) `valid_votes` counts cast
  votes, not ballots. Measured `valid_votes / number_voters` in
  municipal_unharm: BW median 13 (p95 24, max 56), HE median 23 (max 88), TH up
  to 10.6, SH up to 7; BY, NRW, RP, SL about 1 (ballots or gewichtete Stimmen);
  BB, MV, NI, SN, ST about 2.8 (three votes each).
- `flag_majority_vote = 1` (RP, TH only): all party shares NA, `other` = 1.
- `replaced_0_with_na_*`: the source printed 0 for a party; share set to NA.
  In harm a flag is the max over predecessors; NA share = no predecessor had a list.
- Withheld voter counts (15 rows, `voter_count_corrections.csv`): `number_voters`
  NA while votes exist; in harm the target's `number_voters` is NA if any
  predecessor with votes has it withheld.
- Sachsen-Anhalt 2009: territory that voted twice is counted once
  (`st_2009_same_territory.R`); joint-list credits in harm only.

## Measured (scratch rebuild; data not shared)

- Unchanged scripts reproduce the committed outputs exactly (identical()).
- Rebuild: rows (68,085 / 79,317), keys, all 44 non-share columns and the NA
  pattern of all 14 share columns are identical to the previous build; every
  target with one contributing predecessor (63,794 / 73,449) and every
  pass-through row is bit-identical. Only targets with >= 2 contributors change:
  harm 2,930 (2,836 changed), harm_25 2,996 (2,902 changed). Median change of the
  most-affected party 11 pp, p90 34 pp, max 76 pp.
- Weight base used: number_voters for all targets except 47 merged targets
  using population (BB 1993 x46, MV 1994 x1: predecessors without any counts)
  and 9/13 single-contributor targets using eligible_voters (withheld counts;
  no effect on their shares).
- Land-level voter-weighted shares, harm minus unharm (after the ST 2009 and
  joint-list adjustments): before up to 21.1 pp ("other", ST 1994; BB 1993/98
  +19.8, SN 1994 +16.4, TH 1994 +14.5); after max 0.07 pp (BB 1993).
- New check: fails on the old build (row test: ~2,480 of ~2,570 tested merged
  rows off; Land test 21.1 pp), passes on the new one (0 off; 0.07 pp).
  Existing checks (Sachsen-Anhalt council, plausibility, Excel exports for all
  47 workbooks) pass.
- The GERDA paper (Scientific Data 2025) describes a population-weighted mean
  (p_i = population). Ballots vs population differ by median 0.8 pp, p90 3 pp,
  max 19 pp across merged rows.

## Questions

1. Does `pool_party_shares()` compute exactly the formula above in all three
   call sites (02 pre-2021 with `pop_cw`, 02 post-2021 with `final_pop_cw`,
   03 pre-2025 with `pop_cw`)? Check grouping keys, the fallback logic, the
   single-contributor branch, NA/0 handling, types (tibble vs data.table input),
   dplyr data-mask pitfalls (e.g. `.data` inside `across()` lambdas, column
   names that could partially match arguments), and the output shape the
   downstream `left_join_check_obs(means, by = c("ags", "year"))` expects.
2. Is `pop_cw * number_voters` the right weight? Look for cases where it
   misweights: majority-vote rows, gewichtete Stimmen sources, split
   predecessors (pop_cw < 1), the 2025 -> 2021 backward chain (`final_pop_cw`),
   predecessors with `number_voters` but unreliable values, withheld counts.
   Is the per-target fallback sound, and is mixing bases within a target
   avoided?
3. Does the fix change the meaning of NA shares, the 0 -> NA recode, the
   `replaced_0_with_na_*` flags or `flag_majority_vote`?
4. Is the new check independent of the build's arithmetic, calibrated, and
   unable to pass vacuously? Any false failures likely on future data?
5. Is the codebook text accurate and consistent with the code?

## Report format

One list of findings. Each finding: tag (Important / Nit / Pre-existing),
file:line, the evidence, and a concrete failure scenario. Keep nits to a few.
If you find nothing Important, say so explicitly.
