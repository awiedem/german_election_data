# Codex review (2 December 2026)

## Round 1

`codex-sandbox --tier deep exec -s read-only` (gpt-6-astra, xhigh), brief in
`codex_brief.md`. No data files were shared. 982,006 input tokens (864,904
cached), 13,365 output, about $3.00. Codex could not run R (the read-only
sandbox blocks R's temporary directory), so it checked its counterexamples by
hand. Line numbers refer to the files as they were in round 1.

### Report (verbatim)

Static inspection found no arithmetic error in the pooling helper: the three calls, grouping, fallback selection and output shape match the brief. I found three Important issues in the validation.

1. Important: [check_muni_harm_pooled_shares.R:95](../../code/checks/check_muni_harm_pooled_shares.R:95) — **Fallback shares can escape both checks.** The row check requires positive voter counts for every predecessor; the Land check also excludes missing or zero voter totals at line 126. For two predecessors without counts, populations 100/900 and party shares 100%/0%, population pooling should return 10%. An erroneous crosswalk-only result of 50% would pass unnoticed. Add direct tests for each fallback, including partially missing counts; statewide conservation does not cover these cases.

2. Important: [check_muni_harm_pooled_shares.R:126](../../code/checks/check_muni_harm_pooled_shares.R:126) — **A correct withheld-count merger can fail the Land check.** The build makes the entire target’s voter count missing when one contributing predecessor has withheld counts. The check consequently drops that target but retains its known-count predecessors in `u`. For example, A has 100 voters and 100% CDU, B has withheld voters and 0% CDU, and an unchanged C has 100 voters and 0% CDU. After merging A+B, the check compares 50% in `u` against 0% in `h`, despite correct fallback pooling. Compare equivalent geographic coverage on both sides and test withheld-count targets separately; increasing the tolerance would not solve this.

3. Important: [check_muni_harm_pooled_shares.R:132](../../code/checks/check_muni_harm_pooled_shares.R:132) — **Missing state-years disappear from validation.** Both this merge and the row comparison at line 100 are inner joins. Dropping an entire state-year from a harmonized file removes it from both comparisons; the script still passes if at least 2,000 other eligible merged rows remain. Assert expected state-year coverage before comparing shares, and report missing candidate targets explicitly.

4. Pre-existing: [02_municipal_harm.R:713](../../code/municipality_elections/02_municipal_harm.R:713) — **The backward chain can mix territories unnecessarily.** If A and B retain their 2021 boundaries through a 2024 election but merge into M by 2025, joining through M routes both sources to both 2021 targets. With 100/900 voters, party shares 100%/0%, and reverse population weights 0.1/0.9, the new formula produces 10% in both A and B. The statewide share remains correctly 10%, so the Land check cannot detect the municipal error; the row check excludes post-2021 rows. Preserve direct source-to-2021 mappings where available, with a synthetic test for this merger sequence.

5. Nit: [pool_party_shares.R:5](../../code/municipality_elections/pool_party_shares.R:5) — **The interpretation overstates what the formula measures.** It computes a voter-weighted mean of source vote shares, not the fraction of voters who voted for a party. Under Panaschieren, every voter could split votes equally between two parties: each party’s vote share is 50%, although every voter supported both. Use “voter-weighted mean of vote shares” and explicitly distinguish this estimand from the paper’s population-weighted mean.

6. Nit: [codebook.qmd:706](../../docs/codebook.qmd:706) — **The statewide agreement claim omits the adjustments to its comparator.** The check modifies `municipal_unharm` with the ST 2009 exclusions and joint-list credits at lines 59–61. A reader using the released unharmonized file retains those additional elections and joint lists in `other`, so the stated agreement need not reproduce. Qualify the claim with both adjustments in the `.qmd` and `.md`.

No data files were opened or files changed. Counterexample arithmetic was checked independently; R execution was blocked because the read-only sandbox could not create its temporary directory.

### Answers

1. **Fixed.** New test 1b checks the 47 merged rows per file whose
   predecessors lack a voter count (all Brandenburg 1993 / Mecklenburg-Vorpommern
   1994, all pooled by population). It recomputes the expected shares over
   `eligible_voters`, else crosswalk population, else equal weights, and tests
   completeness on the summed electorate and valid votes. On ea5b8c3 it fails
   (46 of 47 off, up to 65 points); on the rebuild it passes (0 off).
2. **Fixed.** Before the Land comparison, the check drops from
   `municipal_unharm` every predecessor of a harmonised row whose voter count
   is unknown: through the crosswalk up to the file's last harmonised year, by
   AGS after it. Mutation test: withholding the count of a 504-voter Gemeinde
   in the Magdeburg 1994 merger. The earlier check would have been off by 1.68
   points in Sachsen-Anhalt 1994 and failed; the new one drops both
   predecessors and passes. Test 1b flags the mutated target (0.04 points),
   correctly: its shares were not re-pooled over `eligible_voters`, which a
   real build does. Today no merged row has a withheld count (0 in both files).
3. **Fixed.** New test 0 requires every state-year of `municipal_unharm` from
   1990 on to be present in the file (128 state-years in each), and tests 1
   and 1b fail on any candidate target missing from the file. Mutation test:
   dropping Thüringen 2009 from `municipal_harm` fails test 0 (1 state-year
   missing) and test 1 (93 candidate targets missing).
4. **Pre-existing, no rows affected; left as a follow-up.** The 2022-2024
   chain maps a source to its 2025 unit and back to 2021. Codex's case needs a
   source whose AGS changed between the election and 2025. In the current
   build none of the 7,526 source rows for 2023-2026 has `ags_25 != ags`. The
   7 merged post-2021 targets come from boundary changes between 2021 and the
   election, which the chain is meant to undo: BB 2024 (two Gemeinden
   exchanging 0.7 % and 1.0 % of their population), SN 2024 (0.03 % and 0.09 %),
   TH 2024 (16064014, 16064055 and 16064073, which no longer existed at the
   2024 election; their territory is now in 16061118 and two neighbouring
   Gemeinden). The fix changes only how those
   sources are weighted. A guard in 02 that stops when a 2022+ source's AGS
   differs from its 2025 unit would catch the case if it ever occurs; it is
   listed as a follow-up for the release.
5. **Fixed (wording).** `pool_party_shares.R` now calls the result the mean of
   the predecessors' shares weighted by their voters, and says it is not the
   share of voters who voted for a party, because under Panaschieren a ballot
   can be split. Comment lines only; the code that built the outputs is
   unchanged (checked with a diff that ignores comment lines). The codebook
   paragraph says the same in one sentence. The helper and the README set it
   against the paper's population-weighted mean.
6. **Fixed.** The codebook sentence now says the statewide agreement holds once
   `municipal_unharm` gets the two adjustments of the harmonised files
   (Sachsen-Anhalt 2009 territory counted once; joint lists credited to a
   party), in both `.qmd` and `.md`.

## Round 2

`codex-sandbox --tier quick` (gpt-6-luna), brief in `codex_brief_round2.md`:
the changed parts only. About $0.02.

### Report (verbatim)

- **Important — Round 1 #3 is only partially resolved:** The new coverage
  check catches a state-year with no rows in `h`, but it counts rows even when
  none have usable voter counts (`code/checks/check_muni_harm_pooled_shares.R:109-116`).
  The Land-level check then drops rows with missing or zero `number_voters` and
  inner-joins the remaining state-years (`:204-216`). If a state-year's
  harmonized rows have no positive voter counts, it can disappear from that
  comparison while still passing coverage; the check should assert that every
  expected state-year is actually represented in the Land-level comparison.
  Round-1 findings #1, #2, #5, and #6 otherwise appear resolved.

### Answer

**Fixed.** Test 2 now fails when a state-year with voters in
`municipal_unharm` (1990 on) is missing from the comparison. Mutation test:
blanking every `number_voters` of Thüringen 2009 in `municipal_harm` passes test
0 and fails test 2, naming 16 2009.

## Round 3

`codex-sandbox --tier quick`, inline brief on the round-2 fix only. About $0.02.

### Report (verbatim)

- **Important** — `code/checks/check_muni_harm_pooled_shares.R:220`: `miss_l`
  uses `lu`, which is built after `drop_u`. If every voter-positive
  `municipal_unharm` predecessor in a post-1990 state-year maps to a
  harmonised row with missing voters and positive `valid_votes`, `drop_u` can
  remove them all. Then that state-year is absent from both `lu` and `lh`, so
  `miss_l` cannot flag it and the inner-join comparison omits it. The reported
  Thüringen mutation test catches its tested case, but this fully mapped case
  could still slip through. The pre-1990 exclusion itself avoids requiring
  coverage for years outside harmonised coverage.

### Answer

**Fixed.** The required state-years are now taken from `municipal_unharm`
before `drop_u`. The finding was right: in the Thüringen mutation 950 of the
state-year's 955 rows were dropped, and the earlier version caught it only
through the 5 rows the crosswalk does not map at the election year. With the
fix the state-year is required whatever is dropped. This was the third and
last round, so the fix was verified by rerunning the mutation tests, not by a
fourth review: the rebuild passes all 8 tests, the build of ea5b8c3 fails 6 of
8 (tests 1, 1b and 2 in both files), and the three mutations (Thüringen 2009
dropped; its voter counts blanked; a withheld count in the Magdeburg 1994
merger) fail or pass as described above.
