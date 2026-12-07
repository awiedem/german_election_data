# Codex review of the PolPaL party IDs, 2026-12-04

Round 1: `codex-sandbox --tier deep exec -s read-only` (gpt-6-astra, about $4.03).
The brief covered the script, pinned inputs, output, review table, codebook section
and package patch. It asked five questions: wrong IDs, the link check, coverage
arithmetic, codebook claims and package behaviour. No ID was found wrong, and the
coverage arithmetic was confirmed.

| # | Finding (Codex's tag) | Answer |
|---|---|---|
| 1 | Important: the year-only rule gives `gruene` 1990 the ID 10, but in the unharmonized and harmonized files that column also holds the East German list (865) in the East and in Berlin. | Fixed in the documentation. No one-row-per-column table can express this, so the codebook (right after the rule) and the package help now state the exception and point to `federal_muni_raw`, where `grune` and `b90_gr` are separate. Checked: in 1990 the five East German states have only `b90_gr` votes, and Berlin is a single row with both (79,192 and 66,294). |
| 2 | Important: the link check can pass while whole aliases go unchecked. It counted checks per ParlGov ID, and the codebook claimed every year was checked. | Fixed. The script now prints checked/total years per column (167 of 195 party-years) and asserts that exactly `familie`, `bfb` and `die_tierschutzpartei` have no checked year. The codebook gives the 167 of 195 and lists the 28 unchecked party-years. |
| 3 | Important: the link_start/link_end filter could drop a row with a valid dated election link before `coalesce()` applied. Nothing dropped with the current pinned data. | Fixed. Party links valid in a year are now found in a separate table and left-joined, and an assertion requires one row per party-year. Mutation test: with the PDS party link's end moved from 2007 to 2005, `die_linke` 2005 is still checked through its dated election link (6 of 6 years). A wrong switch year (Greens 1998 instead of 1994) stops the script. |
| 4 | Pre-existing: `die_grauen` returns ParlGov 292 (Graue Panther) for its 2017 and 2021 votes as well. | Kept, documented. The 2024 crosswalk already had 292, and Vincent approved adding it for `graue`. ParlGov 292 has no positions (family "special issue", `left_right` NA). The codebook and package help say its attributes do not apply to 2017 and 2021. Vincent can still decide to drop 292 from both columns. |
| 5 | Nit: the codebook said `party_crosswalk()` returns the table; it returns one column for a vector of names. | Fixed. |

The rebuilt `party_crosswalk.rds` is byte-identical before and after these fixes;
only checks and text changed.

Round 2: `codex-sandbox --tier quick exec -s read-only` (gpt-6-luna, about $0.05).
The brief asked only whether the round-1 fixes are correct and complete. Codex also
ran its own check: where PolPaL links both a ParlGov election result and the ParlGov
party valid in that year, the two IDs agree in all 100 pairs from 1980 to 2025.

| # | Finding (Codex's tag) | Answer |
|---|---|---|
| 1 | Important: no party-year drops out now, but `coalesce()` tests only the dated election link when one exists, so a party link that disagrees would pass. | Fixed. Both links are now tested where both exist. Mutation test: with the PDS-era party link of ParlGov 791 set to 9999, the old check passes and the new one stops the script. With the pinned data nothing disagrees, and the check still covers 167 of 195 party-years. |
| 2 | Important: "all 2025 party-years" are not unchecked. CDU and CSU have PolPaL links at the party level, so their 2025 years are checked. | Fixed in the codebook and the script comment. Correct statement: 2025 is unchecked for `afd`, `spd`, `ssw`, `grune` and `gruene` (and for two Tierschutzpartei columns, listed separately). ParlGov 2024 has no 2025 election, and PolPaL links these five ParlGov parties only through their election results. The count of 28 and the 167 of 195 were right; only the description was wrong. The 195 comes from the script's party-years with votes, with `graue` and `die_grauen` after 2016 excluded. |
| 3 | Nit: the package help says `gruene` 1990 also holds `b90_gr` in Berlin but not that Berlin is one row with both lists. | Fixed in `R/party_crosswalk.R` and `man/party_crosswalk.Rd`. The Rd matches roxygen output, `checkRd` is clean, and the regenerated patch applies to gerda `4fedbcf`. |

The rebuilt `party_crosswalk.rds` is byte-identical after the round-2 fixes.
