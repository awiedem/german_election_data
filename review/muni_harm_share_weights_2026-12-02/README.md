# Municipal council harm: party shares of merged municipalities (2 December 2026)

Branch `claude/modest-lamarr-30847b`, cut from the Sachsen-Anhalt council branch
(`claude/st-council-2009-75bcbd`, ea5b8c3). Commits 3ef122c (code, check,
codebook, this folder) and bed097c (rebuilt outputs). Not merged, not pushed.
Vincent signed off on the numbers below on 2 December 2026.

## The defect

`02_municipal_harm.R` and `03_municipal_harm_25.R` averaged the predecessors'
party shares with `weighted.mean(share, w = pop_cw)` in all three places that
compute shares (02 before 2021, 02 for 2022+ via the 2025 chain, 03 before 2025).
`pop_cw` is the part of a predecessor that lies in the target, so it is 1 for
every whole municipality that merged, and every predecessor counted the same
whatever its size. Counts and turnout were summed correctly. It has been this
way since the script was written (2e10acf, August 2024), although the script
already built a `weights = pop_cw * population` column and the GERDA paper
(Scientific Data 2025, "Harmonization to 2021 boundaries") describes a
population-weighted mean.

Example, Nordhausen 1999 (2021 boundaries): the town (18,427 voters; CDU 37.2 %,
SPD 36.3 %) and four villages of 149 to 217 voters each, which elected only local
lists or by majority vote (`other` = 100 %). Published: CDU 7.4 %, SPD 7.3 %,
other 80.0 %. Pooled over voters: CDU 35.8 %, SPD 34.9 %, other 3.8 %.

## The fix and the weight

Shares are now the mean of the predecessors' shares weighted by their voters:
`share = sum(share_i * pop_cw_i * number_voters_i) / sum(pop_cw_i * number_voters_i)`
(new helper `code/municipality_elections/pool_party_shares.R`, called from the
three places).

- **Ballots (`number_voters`), not `valid_votes`:** under Kumulieren and
  Panaschieren a voter has as many votes as the council has seats. In
  `municipal_unharm`, `valid_votes / number_voters` has a median of 13 in
  Baden-Württemberg (up to 56) and 23 in Hessen (up to 88), about 2.8 in the
  three-vote states and about 1 in Bayern, NRW, Rheinland-Pfalz and Saarland.
  Pooling valid votes would give a town's voters many times the weight of a
  village's. This is the reason CLAUDE.md warns against the federal counts
  pattern; ballots avoid it.
- **Ballots, not population** (the paper's wording): the ballots are counted
  at the election; population is the crosswalk year's estimate and includes
  children and non-citizens. The two differ by 0.8 pp in the median merged row
  (p90 3 pp, max 19 pp).
- **The row's own denominator:** the harm row's `number_voters` is
  `sum(pop_cw_i * number_voters_i)`, so the shares now describe exactly the
  voters the row counts. Consequence: statewide voter-weighted shares of the
  harm files equal those of `municipal_unharm`.
- **Fallback:** if a contributing predecessor has no voter count, the whole
  target uses the next base all its predecessors have (`eligible_voters`, then
  population, then `pop_cw` alone), so weights are never mixed. This matters
  for 47 merged rows (Brandenburg 1993 x46, Mecklenburg-Vorpommern 1994 x1,
  predecessors without any counts; all by population). The withheld voter
  counts (`voter_count_corrections.csv`) fall back to `eligible_voters`, but
  all of them are single-predecessor targets, whose shares do not change.
- **Meaning unchanged:** NA shares count as zero votes in the pool and a pooled
  0 becomes NA again, as before (same NA pattern in every cell). Majority-vote
  predecessors (`other` = 1) pool with their voters. `replaced_0_with_na_*`,
  `flag_majority_vote` and all other flags are untouched. Targets with one
  predecessor use the old arithmetic and stay bit-identical.

## What changed (2021 boundaries, `municipal_harm`)

2,930 rows are built from more than one predecessor (4 % of the file); 2,835
change (a 2,836th, 13076167 in 2014, differs by 1e-16, a rounding difference
of the arithmetic). In the median such row the most affected party moves by 11.0 pp (p90
34 pp, max 76 pp; 1,558 rows by more than 10 pp). 94 % are in East Germany and
almost all before 2015. `municipal_harm_25` is the same picture (2,996 merged
rows, 2,902 changed). Per state-year (pp; "other before/after" = statewide
voter-weighted `other` in harm minus `municipal_unharm`; CDU/SPD the same,
before the fix):

| Land | Year | Merged rows | Median change | Max change | other before | other after | CDU before | SPD before |
|---|---|--:|--:|--:|--:|--:|--:|--:|
| NI | 1991 | 32 | 3.4 | 26.9 | +0.2 | +0.0 | -0.1 | +0.0 |
| NI | 1996 | 32 | 4.4 | 22.5 | +0.2 | +0.0 | +0.0 | +0.0 |
| NI | 2001 | 29 | 3.9 | 33.7 | +0.3 | +0.0 | -0.1 | -0.1 |
| NI | 2006 | 29 | 5.5 | 35.1 | +0.2 | +0.0 | +0.0 | -0.1 |
| NI | 2011 | 24 | 5.2 | 23.4 | +0.1 | +0.0 | -0.1 | +0.0 |
| NI | 2016 | 3 | 6.7 | 9.2 | +0.0 | +0.0 | +0.0 | +0.0 |
| HE | 1993 | 2 | 3.7 | 5.4 | +0.0 | +0.0 | +0.0 | +0.0 |
| HE | 1997 | 2 | 3.8 | 4.6 | +0.0 | +0.0 | +0.0 | +0.0 |
| HE | 2001 | 2 | 4.1 | 5.7 | +0.0 | +0.0 | +0.0 | +0.0 |
| HE | 2006 | 2 | 5.4 | 8.3 | +0.0 | +0.0 | +0.0 | +0.0 |
| HE | 2011 | 2 | 4.1 | 5.4 | +0.0 | +0.0 | +0.0 | +0.0 |
| HE | 2016 | 2 | 4.7 | 6.8 | +0.0 | +0.0 | +0.0 | +0.0 |
| BW | 1994 | 3 | 12.9 | 14.2 | +0.0 | +0.0 | +0.0 | +0.0 |
| BW | 1999 | 3 | 12.2 | 13.6 | +0.0 | +0.0 | +0.0 | +0.0 |
| BW | 2004 | 3 | 14.8 | 18.5 | +0.0 | +0.0 | +0.0 | +0.0 |
| BB | 1993 | 287 | 11.4 | 67.0 | +19.8 | +0.1 | -2.5 | -8.9 |
| BB | 1998 | 259 | 10.2 | 61.4 | +19.8 | +0.0 | -3.2 | -9.2 |
| BB | 2003 | 6 | 18.0 | 40.9 | +1.3 | +0.0 | -0.4 | -0.4 |
| BB | 2008 | 5 | 14.9 | 39.0 | +0.8 | +0.0 | -0.3 | -0.1 |
| BB | 2014 | 3 | 13.7 | 42.7 | +0.5 | +0.0 | -0.2 | -0.1 |
| BB | 2019 | 2 | 20.9 | 41.7 | +0.4 | +0.0 | -0.1 | -0.2 |
| BB | 2024 | 2 | 0.0 | 0.0 | +0.0 | +0.0 | +0.0 | +0.0 |
| MV | 1994 | 198 | 6.8 | 53.7 | +4.4 | +0.0 | -1.2 | -1.3 |
| MV | 1999 | 174 | 6.3 | 51.4 | +3.8 | +0.0 | -1.5 | -1.3 |
| MV | 2004 | 92 | 8.5 | 52.8 | +2.5 | +0.0 | -1.4 | -0.6 |
| MV | 2009 | 66 | 11.8 | 52.4 | +1.9 | +0.0 | -0.7 | -0.5 |
| MV | 2014 | 24 | 3.5 | 42.9 | +0.6 | +0.0 | -0.3 | -0.2 |
| SN | 1994 | 234 | 12.6 | 53.9 | +16.4 | +0.0 | -0.1 | -6.8 |
| SN | 1999 | 92 | 6.8 | 27.0 | +2.0 | +0.0 | -0.5 | -0.5 |
| SN | 2004 | 76 | 6.2 | 38.5 | +1.3 | +0.0 | -0.3 | -0.3 |
| SN | 2009 | 57 | 6.5 | 31.4 | +1.2 | +0.0 | -0.4 | -0.2 |
| SN | 2014 | 13 | 8.5 | 18.8 | +0.4 | +0.0 | -0.1 | +0.0 |
| SN | 2024 | 2 | 0.1 | 0.1 | +0.0 | +0.0 | +0.0 | +0.0 |
| ST | 1994 | 175 | 13.7 | 50.3 | +21.1 | +0.0 | -3.5 | -9.1 |
| ST | 1999 | 175 | 12.9 | 52.3 | +20.5 | +0.0 | -5.4 | -7.8 |
| ST | 2004 | 161 | 13.2 | 63.0 | +16.5 | +0.0 | -4.4 | -4.3 |
| ST | 2009 | 104 | 17.3 | 57.2 | +14.0 | +0.0 | -4.1 | -3.7 |
| TH | 1994 | 144 | 15.1 | 60.8 | +14.5 | +0.0 | -4.7 | -5.1 |
| TH | 1999 | 113 | 15.8 | 76.2 | +9.2 | +0.0 | -3.8 | -2.9 |
| TH | 2004 | 109 | 14.4 | 64.0 | +9.0 | +0.0 | -3.7 | -1.8 |
| TH | 2009 | 97 | 16.6 | 55.6 | +9.6 | +0.0 | -3.1 | -2.1 |
| TH | 2014 | 71 | 21.6 | 49.1 | +8.6 | +0.0 | -3.1 | -1.9 |
| TH | 2019 | 16 | 19.7 | 37.9 | +1.3 | +0.0 | -0.2 | -0.4 |
| TH | 2024 | 3 | 3.7 | 10.6 | +0.0 | +0.0 | +0.0 | +0.0 |

The table shows CDU and SPD only. PDS/Die Linke was about as far off as
those two: up to 6.4 pp too low statewide (Sachsen-Anhalt 1994), against
SPD 9.2 and CDU 5.4.

`municipal_harm_25`: `state_year_before_after.csv` (block `harm25_pre`); the
statewide gaps before the fix are within 0.7 pp of these, and after it at most 0.1 pp.

## Verification

- Unchanged scripts in a scratch clone reproduce the committed `municipal_harm`
  and `_25` exactly (`identical()`), so every difference below is the fix.
- Rebuilt files: rows (68,085 / 79,317), keys, `ags` as 8-character strings,
  all 44 non-share columns and the NA pattern of all 14 share columns are
  identical to ea5b8c3. Single-predecessor targets (63,794 / 73,449) and
  pass-through rows (2021 / 2025+) are bit-identical. Only merged rows change.
  Shares add up to 1 in every row.
- My reconstruction of the old shares from the joined tables matched the
  script's to 0 difference; the new shares were computed independently in the
  measurement script and by the new check.
- New check `code/checks/check_muni_harm_pooled_shares.R`, four tests per file:
  (0) every state-year of `municipal_unharm` from 1990 on is in the file;
  (1) rows built from 2+ whole predecessors whose counts add up to the row's
  carry the voter-pooled share (2,569 / 2,599 rows tested); (1b) the same for
  the 47 merged rows whose predecessors lack voter counts, pooled by
  electorate, else population; (2) statewide voter-weighted shares equal
  `municipal_unharm`'s within 0.25 pp, with no state-year left out. On ea5b8c3
  tests 1, 1b and 2 fail in both files (row level: 2,477 / 2,507 rows off, up
  to 76.2 pp; fallback rows: 46 of 47 off, up to 65 pp; statewide 21.1 pp); on
  the rebuild all 8 pass (0 rows off; largest statewide gap 0.07 pp, BB 1993).
  Mutation tests: dropping Thüringen 2009 from `municipal_harm` fails tests 0,
  1 and 2; blanking its voter counts fails test 2; a withheld voter count
  inside the Magdeburg 1994 merger passes test 2 (the version before the Codex
  review would have failed it falsely, off by 1.68 pp).
- Existing checks pass on the rebuild: `check_st_council_elections.R`,
  `checks_muni_plausibility.R`, and `check_excel_exports.py` (all 47 workbooks,
  after `export_excel.py --only municipal_harm municipal_harm_25`).

## Codex review

Three rounds, record in `codex_review.md`: deep tier (gpt-6-astra, $3.00), then
two quick rounds on the changes ($0.02 each). No data files were shared.

- Codex found no arithmetic error in `pool_party_shares.R`, its three call sites,
  the grouping, the fallback choice or the output shape.
- Its Important findings were all about the new check, and all are fixed. The
  check now tests the fallback rows directly (1b), drops the predecessors of a
  row with a withheld voter count from both sides of the statewide comparison,
  and fails on a missing state-year or a missing candidate row. The two quick
  rounds found that a state-year whose voter counts all go missing could still
  slip out of the statewide comparison; fixed and verified with a mutation test.
- Two wording points, fixed: the pooled share is a voter-weighted mean of vote
  shares, not the share of voters who chose a party (under Panaschieren a
  ballot can be split); the statewide agreement holds once `municipal_unharm`
  gets the Sachsen-Anhalt 2009 and joint-list adjustments.
- One pre-existing point, left open: for 2022-2024 elections, 02 maps each
  source to its 2025 unit and back to 2021. A source whose AGS changed between
  the election and 2025 would mix its territory with its merger partner's. No
  source in the current data does this (0 of 7,526 source rows); see the
  follow-up below.

## For Vincent and the release

- **Sign-off: given.** Vincent signed off on the before/after numbers of
  3ef122c/bed097c on 2 December 2026, together with the Sachsen-Anhalt council
  numbers of ea5b8c3 ("Yes, sign off both", in the parent session, relayed by
  it). The parent session checked bed097c independently: only the shares of
  2,835 merged rows change, and Raguhn-Jeßnitz 2009 equals its pooled members.
  The sign-off covers this version of the code; a later change to 02, 03 or
  `pool_party_shares.R` needs the check and a new sign-off.
- **Paper:** the Scientific Data paper describes a population-weighted mean;
  the data never did that and now pools by voters. The paper cannot change, so
  the release note should say this in one sentence.
- **CLAUDE.md** (main, untracked) says municipal harm uses "weighted mean for
  party vote shares". Suggested replacement: "Municipal elections: weighted
  sums for voter counts; party shares pooled over the predecessors' voters
  (`pop_cw * number_voters`, `pool_party_shares.R`). Do not pool `valid_votes`:
  under Kumulieren it counts votes, not ballots."
- **Release checklist:** row "Pre-existing, found 2026-12-02: municipal harm
  averages party shares ..." can point here.
- **Order:** this branch sits on the Sachsen-Anhalt branch; merge it after
  that one and before `council-seats-total`, which rebuilds the municipal files
  again (seats do not depend on shares).
- **Codebook PDF** not rendered here (release step, as on the Sachsen-Anhalt
  branch). The `Files:` row counts in the municipal section are stale since the
  Sachsen-Anhalt branch (release step 3).
- Users who compare old and new harm shares will see large moves in East German
  merged municipalities before 2015; the website note could say so in one line.
- **Follow-up (pre-existing, no rows affected now):** a stop in
  `02_municipal_harm.R` when a 2022+ election source's AGS differs from its
  2025 unit, so the 2025-to-2021 chain never mixes two municipalities that
  were separate at the election (Codex round 1, finding 4).

## Files

- `state_year_before_after.csv`: all state-years with merged rows, both files.
- `codex_brief.md`, `codex_brief_round2.md`, `codex_review.md`: the review.
