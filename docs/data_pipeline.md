# Data Processing Pipeline Reference

This document provides an exhaustive reference for the data processing pipelines in the GERDA (German Election Database) repository. It covers the general architecture, the crosswalk system, per-election-type walkthroughs, and a cross-pipeline comparison.

**Last updated:** April 2026

---

## Table of Contents

1. [Overview: The Three-Stage Pattern](#1-overview-the-three-stage-pattern)
2. [The Crosswalk System](#2-the-crosswalk-system)
3. [Federal Elections — Municipality Level (reference pipeline)](#3-federal-elections--municipality-level-reference-pipeline)
4. [Federal Elections — County Level](#4-federal-elections--county-level)
5. [State Elections](#5-state-elections)
6. [Municipal Elections](#6-municipal-elections)
7. [Mayoral Elections](#7-mayoral-elections)
8. [County Elections (Kreistagswahlen)](#8-county-elections-kreistagswahlen)
9. [European Elections](#9-european-elections)
10. [Cross-Pipeline Comparison Table](#10-cross-pipeline-comparison-table)

---

## 1. Overview: The Three-Stage Pattern

Every election type in GERDA follows a common three-stage pipeline, implemented as numbered R scripts:

### Stage 0 — Raw ingestion (`00_*_raw`)

Reads source-format data (ballot-district CSVs, state-specific Excels, API downloads) and aggregates it to the desired geographic unit. Not all pipelines have a separate Stage 0; some fold ingestion into Stage 1.

**Key operations:**
- Parse heterogeneous source formats (encoding, delimiter, header layout)
- Construct standardized identifiers (8-digit AGS for municipalities, 5-digit codes for counties)
- Aggregate ballot districts up to municipality or county level
- Flag special cases (joint mail-in voting districts, unassignable absentee votes)

### Stage 1 — Standardization (`01_*_unharm`)

Produces a clean, rectangular dataset where each row is one geographic unit in one election year, using the **original** administrative boundaries of that year.

**Key operations:**
- Harmonize column names across election years (German party names, umlauts, encoding artifacts)
- Allocate mail-in votes to municipalities (federal only)
- Compute vote shares and turnout
- Recode zeros to `NA` for parties that did not contest a given election
- Add election dates, state identifiers, and quality flags
- Output: `*_unharm.rds` / `*_unharm.csv`

### Stage 2 — Boundary harmonization (`02_*_harm`)

Maps all election results onto a **fixed** set of administrative boundaries (typically 2021 or 2025) so that results are comparable across time despite municipal mergers and splits.

**Key operations:**
- Merge election data with population-weighted crosswalks
- Handle unsuccessful merges (manual AGS corrections, year-shifting)
- Aggregate via weighted sums (for vote counts) or weighted means (for shares)
- Recompute vote shares and turnout from harmonized counts
- Output: `*_harm.rds` / `*_harm.csv`

---

## 2. The Crosswalk System

Crosswalks are the foundation of all boundary harmonization. They map each historical municipality/county code to its corresponding code in a target boundary year, with population-based weights to handle splits and mergers.

### 2.1 Municipality crosswalks

**Script:** `code/crosswalks/01_ags_crosswalk.R`
**Source:** Official BBSR (Bundesinstitut für Bau-, Stadt- und Raumforschung) crosswalk Excel files in `data/crosswalks/raw/`.

**Structure of `ags_crosswalks.csv`:**

| Column | Description |
|---|---|
| `ags` | Historical municipality code (8-digit, character) |
| `year` | Year of the historical boundary |
| `ags_21` | Target municipality code in 2021 boundaries |
| `municipality_name` | Name in historical year |
| `municipality_name_21` | Name in 2021 |
| `pop_cw` | Population-based crosswalk weight |
| `area_cw` | Area-based crosswalk weight |
| `emp_cw` | Employment-based crosswalk weight |
| `population` | Population in the historical year |
| `area` | Area in km² |
| `employees` | Number of employees |

**How weights work:**
- If municipality A (pop 3000) splits into A1 (pop 2000) and A2 (pop 1000) in the target year, A gets two rows: one with `ags_21 = A1, pop_cw = 2/3` and one with `ags_21 = A2, pop_cw = 1/3`.
- If municipalities B and C merge into D, both get `pop_cw = 1.0` mapping to D.
- Municipalities with unchanged boundaries get a single row with `pop_cw = 1.0`.

**Coverage:** Annual crosswalks from 1990 through 2021.

### 2.2 Chaining crosswalks for later target years

**2021 → 2023:** `code/crosswalks/04_build_21_23_ags_crosswalks.R`
- Chains 2021→2022 and 2022→2023 boundary changes
- Weight multiplication: `pop_cw_1990_23 = pop_cw_1990_21 × pop_cw_21_23`
- Output: `ags_1990_to_2023_crosswalk.rds`

**2023 → 2025:** `code/crosswalks/05_build_23_25_ags_crosswalks.R`
- Uses Statistisches Bundesamt (StatBA) boundary change notices for 2024 and 2025
- Chains: `pop_cw_1990_25 = pop_cw_1990_23 × pop_cw_23_25`
- Year-2024 rows take population and area of 31.12.2024 from BBSR's `ref-gemeinden-2020-2024.xlsx` ([source](https://www.bbsr.bund.de/BBSR/DE/forschung/raumbeobachtung/Raumabgrenzungen/umstiegsschluessel/umsteigeschluessel.html)); the weights stay hand-built
- Output: `ags_1990_to_2025_crosswalk.rds`

**Covariates through 2024:** `code/crosswalks/06_extend_ags_area_pop_21.R`
- Adds 2022–2024 to `ags_area_pop_emp` on 2021 boundaries; runs after the crosswalks above

### 2.3 County crosswalks

**Script:** `code/crosswalks/02_cty_crosswalk.R`
**Source:** BBSR county-level crosswalk Excels. The 2022–2024 rows of `cty_area_pop_emp` come from BBSR's `ref-kreise-1990-2024.xlsx` ([source](https://www.bbsr.bund.de/BBSR/DE/forschung/raumbeobachtung/Raumabgrenzungen/umstiegsschluessel/umsteigeschluessel.html)).

**Structure of `cty_crosswalks.csv`:**

| Column | Description |
|---|---|
| `county_code` | Historical 5-digit county code |
| `year` | Year of the historical boundary |
| `county_code_21` | Target county code in 2021 boundaries |
| `pop_cw` | Population-based weight |
| `area_cw` | Area-based weight |
| `population` | County population |
| `area` | County area |

**Coverage:** Annual from 1990 through 2021. Notable case: Eisenach (16056) merged into Wartburgkreis (16063) in 2021.

### 2.4 Party code mapping

**Script:** `code/crosswalks/03_partycodes.R`
**Sources:** `data/crosswalks/raw/parlgov_2024/view_party_germany.csv` (German rows of the ParlGov 2024 release) and `data/crosswalks/raw/polpal_2026-12-04/` (German entities of a PolPaL snapshot and PolPaL's links of ParlGov parties). `code/crosswalks/03a_pin_party_sources.R` writes both subsets from the full downloads.
**Output:** `data/crosswalks/party_crosswalk.rds`, one row per party column of the federal municipality files, with ParlGov party attributes and PolPaL party IDs. The `gerda` package ships the same table as `party_crosswalk()`. See the "Party crosswalk" section of the codebook.

---

## 3. Federal Elections — Municipality Level (reference pipeline)

This is the most developed and complex pipeline. It serves as the reference implementation for the other pipelines.

### 3.1 Raw ingestion

**Script:** `code/federal_elections/municipality_level/00_federal_muni_raw.R` (1633 lines)
**Raw data:** `data/federal_elections/municipality_level/raw/BTW{80..25}/` — CSVs and TXTs per election cycle.

**What it does:**

1. **Reads source files** for each election (1980–2025). Format varies across years:
   - Pre-2002: fixed-width or semicolon-delimited with German encoding (Latin-1)
   - 2002–2017: CSV with varying header structures
   - 2021, 2025: Modern CSV format

2. **Constructs 8-digit AGS** from component columns (Land, Regierungsbezirk, Kreis, Gemeinde). The exact column positions and names vary by election year, requiring year-specific parsing logic.

3. **Aggregates ballot districts to municipality level** via `group_by(ags) |> summarise_at(vars, sum, na.rm = TRUE)`. Each municipality may contain dozens of ballot districts (Wahlbezirke).

4. **Identifies joint mail-in voting districts** — absentee ballots that span multiple municipalities within a county. These are flagged by AGS patterns:
   - Older elections: AGS ending in `"999"` or `"9xx"` patterns
   - Later elections: 3rd-to-last digit is `"9"` (Bezirksart == 5)

5. **Computes population weights** for distributing mail-in votes: each municipality's share of the county's mail-in-eligible population.

6. **Defines party groupings:**
   - `far_right`: AfD, NPD, REP, DVU, Die Rechte, III. Weg, and others
   - `far_left`: DKP, KPD, MLPD, SGP, and others
   - `far_left_wLinke`: far_left + Linke/PDS
   - `cdu_csu`: CDU in non-Bavaria, CSU in Bavaria

**Output:** `federal_muni_raw.rds` / `federal_muni_raw.csv`

### 3.2 Unharmonized

**Script:** `code/federal_elections/municipality_level/01_federal_muni_unharm.R` (~2700 lines)

**Mail-in vote allocation algorithm:**

This is the most technically complex part of the entire repository. Joint mail-in voting districts report aggregate absentee votes for multiple municipalities that cannot be directly attributed. The algorithm distributes these votes proportionally:

1. **Identify mail-in districts** by `Bezirksart == 5` (or AGS ending patterns in older elections).
2. **Compute `blocked_weight`** for each municipality within a county:
   ```
   blocked_weight = (A2 + A3) / county_blocked
   ```
   where `A2` = Briefwähler mit Wahlschein (mail voters with polling card), `A3` = additional mail voters, and `county_blocked` = county-level sum of (A2 + A3) across non-mail-in districts.
3. **Pivot to long format** → join mail-in data → compute `weighted_value = round(mailin_value * blocked_weight)` → pivot back to wide.
4. **Add weighted mail-in votes** to each municipality's original (polling-station) totals, but only if the municipality had `unique_mailin == 0` (i.e., did not already have a dedicated mail-in district).
5. **Split the members' mail-in votes across parties** (`apply_mailin_raking()` in `code/shared/mailin_raking.R`). By default (since December 2026) they are raked: each member's party votes add up to its mail-in votes and each party's votes to the district's, starting from the member's in-person party shares. With `GERDA_MAILIN_METHOD=proportional` every member gets the district's party shares instead, and the outputs carry the suffix `_proportional`. Under both rules votes are rounded with `round_two_margins()` and invalid votes are split by largest remainder.

**Voter count adjustment:**
- `number_voters_orig = ifelse(Bezirksart == 5, 0, B)` — mail-in district rows are zeroed out in the original count, as their votes are distributed to the constituent municipalities.
- `eligible_voters_orig` similarly excludes mail-in-only rows.

**Vote shares and turnout:**
- Vote shares: `party / number_voters` (denominator is total voters including allocated mail-in)
- Turnout: `number_voters / eligible_voters_orig`

**Special cases:**
- Berlin and Hamburg: aggregated to single AGS (11000000 and 02000000)
- Parties that received zero votes nationwide in a given year: recoded from 0 to `NA`
- Election dates assigned via `case_when()` lookup

**Output:** `federal_muni_unharm.rds` / `federal_muni_unharm.csv`

### 3.3 Harmonization to 2021 boundaries

**Script:** `code/federal_elections/municipality_level/02_federal_muni_harm_21.R` (942 lines)

**Step-by-step process:**

1. **Convert vote shares back to counts:** `across(cdu:far_left_w_linke, ~ .x * number_voters)` — this is necessary because harmonization aggregates raw counts, not proportions.

2. **Merge with crosswalks:** `left_join_check_obs(cw, by = c("ags", "election_year" = "year"))` using `ags_crosswalks.csv`. The crosswalks start in 1990, so the 1980, 1983 and 1987 elections use the 1990 rows of their codes (`code/shared/federal_pre1990.R`). The few codes that changed before 1990 are pinned in `data/federal_elections/municipality_level/metadata/pre1990_code_changes.csv`: two Gemeinden absorbed by a neighbour; eight Gemeinden divided before 1990 (seven lost territory to a re-established Gemeinde, and Wieslautern was dissolved), whose results are split by the 1990 population of the successors; and two Kreis rows without voters, which are dropped.

3. **Handle unsuccessful merges** — municipalities whose AGS changed between the election year and the crosswalk reference year. Three-step fallback:
   - If election year is 1990: try crosswalk year 1991
   - If election year > 1990: try year − 1
   - Remaining unmerged Berlin districts: remap to 11000000

4. **Manual AGS corrections** (~17 cases) for municipalities where mechanical merging fails:
   - Moorgrund (16067045 → 16063045)
   - Krumbach (09774137 → 09774151)
   - Naunhof (14383260 → 14729310)
   - And ~14 others, each documented with the specific AGS remapping

5. **Weighted sum aggregation:**
   ```r
   group_by(ags_21, election_year) |>
     summarise(across(eligible_voters:far_left_w_linke, ~ sum(.x * pop_cw, na.rm = TRUE)))
   ```
   This computes the population-weighted sum of all vote counts for each target-year municipality.

6. **Handle 2025 election data** (which postdates the 2021 target boundaries):
   - Build a reverse crosswalk: `cw_25_to_21 = cw_25_to_23 × cw_23_to_21`
   - Map 2025 AGS codes back to 2021 boundaries

7. **Recompute vote shares:**
   - `total_votes` = row sum of all individual party vote columns
   - Vote shares: `party / total_votes`
   - Turnout: `number_voters / eligible_voters_orig`

8. **Quality flags:**
   - `flag_unsuccessful_naive_merge`: 1 if the AGS required the year-shifting fallback
   - `flag_total_votes_incongruent`: 1 if `total_votes ≠ valid_votes`
   - `flag_naive_turnout_above_1`: 1 if raw turnout exceeded 100% before harmonization

**Output:** `federal_muni_harm_21.rds` / `federal_muni_harm_21.csv`

### 3.4 Harmonization to 2025 boundaries

**Script:** `code/federal_elections/municipality_level/03_federal_muni_harm_25.R` (702 lines)

Follows the same approach as `02_federal_muni_harm_21.R` but:
- Uses `ags_1990_to_2025_crosswalk.rds` instead of `ags_crosswalks.csv`
- Target column is `ags_25` instead of `ags_21`
- For 2025 election data: no reverse crosswalk needed (data is already in 2025 boundaries)
- For pre-2021 data: uses the chained 1990→2025 crosswalk directly

**Output:** `federal_muni_harm_25.rds` / `federal_muni_harm_25.csv`

### 3.5 First votes

**Scripts:** `code/federal_elections/municipality_level/01b_federal_muni_unharm_first.R`, `02b_federal_muni_harm_first.R`; helpers `code/shared/federal_first_votes_read.R` (readers) and `code/shared/federal_harm_map.R` (the crosswalk rules of `02` and `03`).

First votes (Erststimmen), 1980, 1983 and 1990–2025 (no first-vote file for 1987), one row per municipality × constituency (`wkr_nr`), so that (`election_year`, `wkr_nr`, party) identifies one direct candidate (`other`, the Wählergruppen and independents, can pool several). Joint mail-in districts are allocated with the pools, weights and rounding of `01`, split by constituency. For 1983–1998, where the first-vote files do not say whether a municipality's postal votes are in its own row, its ballot-box row or a joint district, each municipality's voters are compared with the second-vote polling-district file. Lower Saxony 1994 takes its polling-card counts from that file. `02b` harmonizes with the population weights of `02`/`03` and moves municipalities, not constituencies. Shares are proportions of `valid_votes`. Checks: `code/checks/check_federal_first_votes.R` (second-vote file, official constituency and county results, candidate links, harmonized files).

**Output:** `federal_muni_unharm_first`, `federal_muni_harm_21_first`, `federal_muni_harm_25_first` (`.rds` / `.csv`), and the same three with `_proportional` from a run with `GERDA_MAILIN_METHOD=proportional`

---

## 4. Federal Elections — County Level

### 4.1 Unharmonized

**Script:** `code/federal_elections/county_level/01_federal_cty_unharm.R` (432 lines)
**Raw data:** `data/federal_elections/county_level/raw/btw{1953..2021}kreis.csv`

**How it differs from the municipality pipeline:**
- **Simpler ingestion:** Data arrives already at county level, so there is no ballot-district aggregation step.
- **No mail-in complexity:** County-level data already includes absentee votes in each county's totals.
- **Longer time span:** Covers 1953–2021 (vs. 1980–2025 for municipality level).
- **5-digit AGS:** Counties use 5-digit codes (first 2 = state, remaining 3 = county).

**Processing steps:**
1. `process_election_data()` function reads each CSV, finds the header row containing "Lfd. Nr." or "Statistische Kennziffer", strips Erststimmen columns, retains Zweitstimmen only.
2. Constructs 5-digit AGS from `land` + `lfd_nr` columns, with fallback to `statistische_kennziffer`.
3. Applies the same party name harmonization (`renames` vector) as the municipality pipeline.
4. Aggregates Berlin districts (11100 + 11200 → 11000).
5. Vote shares: `party / number_voters`; turnout: `number_voters / eligible_voters`.
6. Parties with zero votes nationwide in a year: recoded to `NA`.

**Output:** `federal_cty_unharm.rds` / `federal_cty_unharm.csv`

### 4.2 Harmonized

**Script:** `code/federal_elections/county_level/02_federal_cty_harm.R` (414 lines)

**Key steps:**
1. Reads unharmonized data, filters to 1990+ (crosswalks only available from 1990).
2. Converts vote shares back to counts: `across(cdu:far_left_w_linke, ~ .x * number_voters)`.
3. Merges with `cty_crosswalks.csv` — same three-step fallback for unsuccessful merges:
   - 1990 elections → try crosswalk year 1991
   - Other years → try year − 1
   - Berlin districts → remap to 11000
4. Weighted sum: `sum(.x * pop_cw)` for all vote and voter count columns.
5. Retrieves 2021 population and area from `04_KreiseVorjahr.xlsx`.
6. Recomputes vote shares: `party / total_votes`; turnout: `number_voters / eligible_voters`.
7. AfD set to `NA` for years prior to 2013.

**Output:** `federal_cty_harm.rds` / `federal_cty_harm.csv`

---

## 5. State Elections

### 5.1 Unharmonized

**Script:** `code/state_elections/01b_state_unharm_raw.R`
**Sources:** Raw files from each state's statistical office in `data/state_elections/raw/Landtagswahlen/`. Formats include XLSX, XLS, CSV, and OCR-extracted CSVs from scanned PDFs.

This unified script processes all 16 German states (1946–2026), replacing the earlier `01_state_unharm.R` (GENESIS API) + `03_state_2022-24.R` (manual collection) approach. Each state has dedicated parsing logic handling heterogeneous source formats.

**Why the pipeline was replaced:** The GENESIS Regionalstatistik API does not properly allocate Briefwahl (mail-in) votes from shared/pooled districts to individual municipalities. A systematic comparison of 27,503 overlapping municipality-year observations (2006–2019) found massive valid_votes undercounts in 5 eastern German states: SN (+10–17% recovery), MV (+7–19%), BB (+0.1–20%), TH (+4–6%), ST (+0–8%). In the worst cases, individual municipalities were missing up to 195% of their valid votes. See `data/state_elections/final/README.md` and `docs/state_pipeline_audit.md` for the full comparison.

**Key features:**
- **Party harmonization:** `normalise_party()` function maps 90+ raw party name patterns to standardized snake_case names aligned with the federal pipeline.
- **~440 individual party columns:** All parties that ever ran in any state election are preserved as separate columns (vs only 8 major party groups in the old pipeline).
- **Vote shares from source:** Computed as `party_votes / valid_votes` (not `number_voters`).
- **Briefwahl:** Most state sources assign postal votes to the municipality. Where a source counts them in a Briefwahlbezirk serving several municipalities (Kreis, Amt, Samtgemeinde, Wahlkreis or Land), `allocate_pooled_counts()` distributes them over the municipalities the pool serves and sets `flag_postal_allocated` (see the state README and the codebook for weights and the exceptions).
- **Bayern Gesamtstimmen:** BY uses combined Erst+Zweitstimme (both count for seat allocation). `valid_votes ≈ 2 × number_voters` for BY 1950+.
- **Baden-Württemberg 2026 (two-vote):** BW's first Landtagswahl under the new Erst-/Zweitstimme system. Added from StaLA GENESIS Flachdateien (tables 14311_0009 votes + 14311_0008 turnout) in a dedicated block; GERDA records the **Zweitstimme** (Landeslistenstimme), continuing the prior single-vote series. Party labels are resolved via the official short name in the trailing `(...)` before `normalise_party()` (so e.g. the long Die-PARTEI name is not mis-matched on "Tierschutz").
- **OCR-extracted elections:** BB 1990/1994/1999, SH 1983, NRW 1947/1950, SL 1970/1975 were digitized from scanned PDFs. NRW 1947-1970 are county-level only (synthetic AGS `050xx000`, ~84 Kreise per year, aggregated from 150 WK for 1947/1950). The NRW source PDF contains three elections in interleaved rows (a=1947, b=1949 Bundestag, c=1950 Landtag); row identification uses party presence patterns.
- **Percentage-only data:** HB 1946–1995 (converted BIFF→XLSX with graphical headers) and HB 2011 (hardcoded from official Faltblatt PDF) only have vote share percentages — `valid_votes`/`invalid_votes` are NA.
- **RP 1979–2016:** Added from Landeswahlleiter file (`LW_RLP_1979_2021.xlsx`), Landesstimmen only, no turnout metadata. 2021 retains separate source with full turnout data. Note: source data is missing 5–6 municipalities for 1979–2001 (founded after 1979), causing 0.07–0.31% shortfall vs official Landesergebnisse. From 2006 onward, deviations are ≤0.16%; 2011/2016 match exactly.
- **HH 2025:** Added from Statistik Nord Landesliste Gesamtstimmen (`BUE2025_e01_Landesliste.xlsx`).
- **ST 2026 / RP 2026 (September 2026):** ST from the StaLA Gemeinde CSV (endgültig, 22.09.2026; three rows per Gemeinde by `Wahllokal`, only the total is kept; postal votes are booked in each Gemeinde). RP from the Landeswahlleiter's `LW_2026_Endergebnis_Stimmbezirksebene.xlsx` (endgültig, 02.04.2026) -- **not** its CSV twin, whose 13-digit keys are in Excel scientific notation. Both reconcile exactly with the source's own Land row. RP 2026 lists 58 Ortsgemeinden counted inside a neighbour of the same Verbandsgemeinde; they are kept as published (NA counts on the donor, pooled unit on the receiver; pairs in `data/state_elections/metadata/rp_2026_pooled_municipalities.csv`).

**Output:** `state_unharm.rds` / `state_unharm.csv` (153,030 rows, 369 columns, 16 states, ~70 election years; September 2026)

### 5.2 Harmonization to 2021

**Script:** `code/state_elections/02b_state_harm_21.R`

Harmonizes the state elections of 1946–2026 to 2021 administrative boundaries using population-weighted crosswalks. Uses the weighted-sum-of-counts method (matching the federal pipeline):
1. Imputes weight for rows with NA `valid_votes` (e.g., HB pre-1999 percentage-only data) from `number_voters` or `eligible_voters` (a row with no electorate either gets a unit weight that only carries its -- also missing -- shares, and is reset to NA before aggregation, so it never adds a phantom valid vote; a row with no known party share gets `other` and `cdu_csu` NA, not 1 and 0)
2. Converts shares to counts: `party_share × valid_votes`
3. Applies weighted sum: `sum(counts × pop_cw)`
4. Reconverts to shares: `counts / valid_votes`

**AGS handling:**
- Explicit corrections for DDR-era codes (ST 1990), Kreisreform renumbering (TH/SN 1994), and post-2021 mergers
- Fuzzy time matching for AGS codes that exist in the crosswalk but not for the exact election year
- Self-mapping for AGS codes that are already valid 2021 target codes (e.g., NI SpreadsheetML retroactive coding)
- Elections before 1990 (West German states, since December 2026) use the 1990 crosswalk rows of their codes (`code/shared/state_pre1990.R`); their covariates are NA. Nordrhein-Westfalen 1947–1970 (Kreise), Saarland 1970/1975 (OCR rows that fail the source's checks) and Hamburg's election of 6 June 1982 are left out and listed in `data/data_checks/harmonization/state_harm_21_out_of_scope.csv`

**Derived columns:** `far_right`, `far_left`, `far_left_w_linke`, `total_vote_share`, `perc_total_votes_incogruence`, `flag_total_votes_incongruent`, `flag_unsuccessful_naive_merge`

**Output:** `state_harm_21.rds` / `state_harm_21.csv` (136,823 rows, 381 columns)

### 5.3 Harmonization to 2023

**Script:** `code/state_elections/04_state_harm_23.R`

Same method as `02b_state_harm_21.R`, targeting 2023 boundaries using `ags_1990_to_2023_crosswalk.rds`. Includes the same AGS corrections, fuzzy time matching, self-mapping, weight imputation, and derived columns.

**Output:** `state_harm_23.rds` / `state_harm_23.csv` (136,717 rows, 381 columns)

### 5.4 Harmonization to 2025

**Script:** `code/state_elections/05_state_harm_25.R`

Same method, targeting 2025 boundaries using `ags_1990_to_2025_crosswalk.rds` (chained 1990→2021→2023→2025).

**Output:** `state_harm_25.rds` / `state_harm_25.csv` (136,578 rows, 381 columns)

### 5.5 Data quality documentation

See `docs/state_pipeline_audit.md` for comprehensive documentation of known data quality issues, source data limitations, and all pipeline changes.

### 5.6 Constituency (Wahlkreis) level

A separate pipeline, `code/state_elections_wahlkreis/`, builds Landtagswahl results at the constituency level — the geographic unit below the state and below the Kreis (Wahlkreis in most states, Stimmkreis in Bayern, Wahlbereich in Bremen). It follows the same numbered-stage pattern: per-state Stage-0 parsers (R for machine-readable sources; nine self-validating Python scripts for elections that exist only as clean text-layer report PDFs) emit long intermediates into `data/state_elections/processed/wahlkreis/`, and `01_ltw_wkr_unharm.R` binds them into `ltw_wkr_unharm{,_long}` in `data/state_elections/final/` (104 elections, 1980–2026, all 16 states, as of September 2026).

Every Stage-0 parser must reproduce its source's own printed statewide totals exactly by summing the extracted Wahlkreise, and `99_audit.R` (23 sections) re-checks the final files, including a cross-pipeline reconciliation against `state_unharm` — the check that found the pooled-Briefwahl defect described in section 5.5's audit doc. Wahlkreis boundaries are each election's own (no cross-time harmonization; `wkr_nr`/`wkr_name` are keyed per election year). Full pipeline documentation: `code/state_elections_wahlkreis/README.md`; per-election recoverability of the remaining gaps: `docs/ltw_wkr_recoverability.md`.

---

## 6. Municipal Elections

### 6.1 Unharmonized

**Script:** `code/municipality_elections/01_municipal_unharm.R` (~20,507 lines)
**Raw data:** `data/municipal_elections/raw/<state>/` — Excel and CSV files with highly heterogeneous formats.

**The 16-state format challenge:**

Municipal elections in Germany are organized at the state level, meaning each of the 16 states has its own format, column naming conventions, party lists, and data layout. This script contains dedicated parsing blocks for each state, making it by far the longest script in the repository.

**Common processing across states:**
- Parse state-specific headers and column layouts
- Standardize to: AGS, election year, eligible voters, number of voters, valid votes, invalid votes, and party-specific vote counts
- Vote shares: `party / valid_votes` (note: uses valid votes, not total voters)
- Zero vote counts for parties → `NA` (with indicator flag for whether the original value was genuinely zero)

**Output:** `municipal_unharm.rds` / `municipal_unharm.csv`

**Rheinland-Pfalz (July 2026 rebuild):** the six per-year files that previously
fed RP (1994–2019) were replaced by one Statistisches-Landesamt series,
`raw/rlp/stala_hist/RLP_Gemeinderatswahlen_1969-2019_StaLA.xlsx`
(Sonderauswertung 111-AD26-0373). It covers all **eleven** Gemeinderatswahlen
1969–2019, supplies the 1994 party votes that were entirely missing before, and
adds seat counts back to 1984. Same layout and AGS rule as the Kreistagswahl file
in §8. Roughly 1,200–1,470 of the ~2,300 Gemeinden elect their council by
**Mehrheitswahl** (no party lists); those rows carry their votes in a dedicated
`Mehrheitswahl` column, which — like the other parties outside the fixed
municipal schema (ÖDP, REP, NPD, DKP, PP, Tierschutzpartei, Volt, BIG, LKR,
III. Weg, DSU, DS, DU, DVU, EAP, Liberale) — lands in the residual `other`.
Where the two sources overlap they agree: 13,765 of 13,774 Gemeinde-years match
the previous turnout counts exactly (the nine exceptions are municipalities the
StaLA reports on post-merger boundaries, e.g. Ingelheim absorbing Heidesheim and
Wackernheim), and no Gemeinde-year lost a party share it previously had.

**Boundary vintage caveat (RP only):** the StaLA back-casts every election onto
the **2025** municipal boundaries, so the RP rows in `municipal_unharm` are not
on their own election-year boundaries like every other state. In practice this
affects 12 of ~2,300 codes. Two of them post-date the 1990–2020 crosswalk and
are added manually in `02_municipal_harm.R` / `02_county_elec_harm_21.R`:
`07132502` Neitersen (already a valid 2021 code, maps to itself) and `07232503`
Obergeckler (merged after 2023, split back onto 2021 Niedergeckler/Obergeckler
by population, 0.25/0.75).

**Party seats for Bayern 1996–2020 and Sachsen 2024 (December 2026).** The Bayern
vote files have no seats. They are joined at the end of the script from the
Landesamt's party table (`raw/bayern/bayern_all_parties_copy.xlsx`); a seat cell
is taken only where the table's votes match the row's votes for that party.
Sachsen 2024 reads `raw/sachsen/statistik-sachsen_GR24_Sitze_SN_LK_KS_GE.xlsx`.
In both, a list without a seat gets 0 and a party without a list stays `NA`.

**Every list in Bayern 2020:** `code/municipality_elections/04_municipal_lists_by_2020.R`
reads the Landesamt's report B7361C (PDF, not in the repository; see
`raw/bayern/b7361c_2020/README.md`) into `municipal_lists_unharm.{rds,csv}`, one
row per list. Run it after `01_municipal_unharm.R`: it stops unless votes, seats
and council size equal `municipal_unharm`. Without the PDF it stops, and the
tracked output is the copy to use.

### 6.2 Harmonization to 2021 boundaries

**Script:** `code/municipality_elections/02_municipal_harm.R`

**Hybrid harmonization method:**

This script uses a mix of two approaches:
- **Weighted sum** for voter count variables (eligible_voters, number_voters, valid_votes, invalid_votes): `sum(.x * pop_cw)`
- **Weighted mean** for party vote shares: `weighted.mean(.x, w = pop_cw, na.rm = TRUE)`

This hybrid approach differs from both the federal pipeline (pure weighted sum of counts) and the state harm_21 pipeline (pure weighted mean of shares). It preserves the population-level voter counts while averaging the percentage-based party shares.

**Post-2021 elections (2023, 2024, 2025):** These use a reverse crosswalk chain to map back to 2021 boundaries:
1. Map 2023/2024 data → ags_25 via `ags_1990_to_2025_crosswalk.rds`
2. Map 2025 data → ags_25 (identity, already in 2025 boundaries)
3. Chain ags_25 → ags_23 → ags_21 using `crosswalk_ags_2023_to_2025.rds` (reversed) and `crosswalk_ags_2021_to_2023.rds`
4. Multiply chained weights: `final_pop_cw = pop_cw_to_25 × pop_w_25_to_21`

**Output:** `municipal_harm.rds` / `municipal_harm.csv`

### 6.3 Harmonization to 2025 boundaries

**Script:** `code/municipality_elections/03_municipal_harm_25.R`

Same hybrid method as `02_municipal_harm.R`, targeting 2025 boundaries using `ags_1990_to_2025_crosswalk.rds`. For 2025 election data, no crosswalk is needed (identity mapping). Same AGS corrections as the 2021 script.

**Output:** `municipal_harm_25.rds` / `municipal_harm_25.csv`

---

## 7. Mayoral Elections

### 7.0 Output split — mayoral vs Landrat

The Stage 1 scripts ingest `Bürgermeisterwahl`, `Oberbürgermeisterwahl`, `VG-/SG-Bürgermeisterwahl`, and `Landratswahl` together (raw IT.NRW Excel files mix OB and Landrat in one workbook), then split outputs at the end:

- `data/mayoral_elections/final/mayoral_unharm.{rds,csv}` and `mayoral_candidates.{rds,csv}` — municipal-level head elections
- `data/landrat_elections/final/landrat_unharm.{rds,csv}` and `landrat_candidates.{rds,csv}` — county-level head elections (covers NRW, RLP, NI; not Bayern or Saarland)

The two share an identical schema. `02_mayoral_harm.R` only consumes the mayoral files.

### 7.1 Current state (unharmonized only)

**Script:** `code/mayoral_elections/01_mayoral_unharm.R` (~1,425 lines)

**Coverage:** 13 states with varying completeness:
- **Fully processed:** Bayern (BY), NRW, Saarland (SAR), Sachsen (SN), Rheinland-Pfalz (RLP), Niedersachsen (NS), Schleswig-Holstein (SH), Mecklenburg-Vorpommern (MV), Thüringen (TH), Baden-Württemberg (BW), Brandenburg (BB), Sachsen-Anhalt (ST), Hessen (HE)
- NS covers 2006–2025 (9 election years, 1,093 rows) using 3 PDF parsers: standard one-page-per-election (2011+), German-number format with full party names (2006), and tabular summary (2013)
- SH covers 2023–2025 via web scraping (wahlen-sh.de); MV and TH via Stage-0 PDF/scrape parsers
- BW covers the most recent election per Gemeinde as of 31.12.2024 (1,101 Gemeinden, ~2016–2024) — see the BW Stage-0 parser below
- BB is a **1993–2026 series** (3,612 round-results) from four sources: the Landeswahlleiter workbook supplied on request (`BB_Buergermeisterwahlen_ab2010_Landeswahlleiter.xlsx`, Stand 31.07.2026, 2010–2026, parsed by `00_bb_lwl_parse.py` → `bb_lwl_parsed.csv`, with the older portal scrape `00_bb_scrape.py` → `bb_bm_parsed.csv` for the 2 elections it omits); the Gemeinden's result reports 2004–2013 from the Landeswahlleiter's archive (`00_bb_lwl_scans_parse.py`); the Statistische Berichte B VII 3-6 1993–2024 (`00_bb_afs_reports_parse.py`), which add the ehrenamtliche BM of the amtsangehörige Gemeinden on the general election days, mostly winner-only; and the Landeswahlleiter's old result pages 2001–2017 as archived by the Internet Archive (`00_bb_lwl_archive_parse.py`). These inputs name losing candidates and stay out of the repository; `01b` writes the name-stripped `bb_lwl_parsed_public.csv`, so a clone rebuilds the 2010–2026 workbook part. Workbook caveats: mandatory digital transmission only from 2014 (2010–2013 incomplete) and results back-cast onto the **current Gebietsstand 01.01.2026**; rows from the other sources keep the AGS of the election or report year. **Run order: `00_bb_lwl_parse.py` → `00_bb_lwl_scans_parse.py` → `00_bb_afs_reports_parse.py` → `00_bb_lwl_archive_parse.py`.** See per-state classifier notes in the project `CLAUDE.md`
- ST is a HYBRID of three sources, primary = the StaLA **historical** file `2026_0661_BM-Wahl_ab_1994.xlsx` ("Bürgermeisterwahlen in Sachsen-Anhalt ab 1994", Stand 13.07.2026), parsed by `00_st_hist_parse.py` → **4139 Hauptwahlen + 404 Stichwahlen, 1994–2026, 2057 historical AGS → 218 current Gemeinden**, with per-candidate votes for both rounds, winner gender/birth year/Amtsantritt and StaLA's own "AGS am Wahltag → AGS aktuell" crosswalk. The older Dezernat-13 extract (`bmbm.csv`, Stand 26.02.2025, parsed by `00_st_stala_parse.py` → `st_bmbm_parsed.csv`) remains **authoritative for the 270 election-rounds it covers**: it is the cleaner record, since diffing the two over the shared window exposed ~16 surname typos, a swapped name field, a vote typo (Halle 2025), a wrong runoff participant (Landsberg 2022) and a missing decisive round (Oebisfelde-Weferlingen 2023) in the historical file. The historical file in turn fixes bmbm's known Genthin 2024 corruption (its 8th candidate, 96 votes), which is grafted back in. The Landeswahlleiter portal (`00_st_scrape.py`) is now a no-op fallback. The merge lives in `00_st_hist_parse.py` (bmbm verbatim → historical elsewhere → candidate graft on ANY-of-(last, first, votes) mismatch → date-typo rounds dropped by a round+Gültige+vote-multiset fingerprint). It also repairs source defects: 3 duplicate records, 66 rows whose "AGS am Wahltag" wrongly held the code of the town the Gemeinde later joined, on the same day as another Gemeinde or on another day (recovered from `ags_crosswalks.csv` by name+year — the previous year for a Gemeinde merged during the election year — guarded on harmonising to the source's municipality or lying in the same Kreis; since October 2026 none remain, `flag_shared_ags` is 0), 4 same-day and 9 already-won "Stichwahlen", and one duplicated candidate slot. **Run order: `00_st_stala_parse.py` then `00_st_hist_parse.py`.**
- HE is a FULL 1993–2026 historical series (`00_he_hist_parse.py` on the HSL-supplied file `Direktwahlen_in_Hessen_seit_1993.xlsx`, Stand 17.07.2026): every Wahlvorschlag with votes + full counts + winner party/gender, candidate names redacted by HSL. Winner names are grafted from the earlier B VII m snapshot parsers (`00_he_parse.py` for the 2024 PDF, `00_he_parse_xlsx.py` for the May-2026 XLSX → `he_parsed.csv`, now the fallback/name donor) and 2026 candidate names from the hessenschau scrape. Names 1993–2012 (and 11 winners of 2013) come from Hessami (2018, REStat, doi:10.7910/DVN/FZWOMK) via `00_he_hessami_parse.py`; winners are public, losing candidates go to the gitignored `he_hist_restricted_names.csv` and reach only the restricted twin. Every runoff Wahlvorschlag carries the `pair_id` of the same person's first-round row (see `docs/mayoral_elections_known_issues.md` §15). The HSL's October 2026 web table (`HE_Direktwahlen_BVII-m10-2026_StatHessen_tabelle_1.xlsx`, Stand 09.10.2026, parsed into `he_parsed_2026-10.csv`) adds the 29 rounds the workbook lacks (2023–2026, mostly June–September 2026) and corrects four workbook rounds (`HIST_FIXES`: Egelsbach 2024 and Rödermark 2025 dates, Wolfhagen 2023 and Weinbach 2024 runoffs). Landrat rows (all 21 Kreise since 1993) are split to the landrat dataset. OB classifier = 5 kreisfreie Städte (AGS ending `000`) + 7 pinned Sonderstatusstädte; Hanau's post-2026 kreisfrei code 415000 folds into `06435014`. See the per-state notes in `CLAUDE.md`
- The 27–28 October municipal supplement is built offline by `00_votemanager_supplement.py build` from `raw/votemanager/source_{rounds,candidates_public}.csv`. Run it before `00_he_hist_parse.py`, which appends 75 verified HE rounds (60 new, 15 replacing percentage-only results). `01` and `01b` prefer `bw_komm_one_augmented.csv`: 702 validated BW tables, 700 in complete cycles. Eight tables whose counts disagree with StaLA and that no final municipal notice confirms are left out, so StaLA keeps those rounds (`metadata/votemanager_stala_conflict_decisions.csv`). Coverage is keyed by election cycle, and StaLA is replaced only on recovered dates. Fischerbach 2024 partial reporting, Schwäbisch Hall 2021 first-round accounting and the separate Schorndorf 2021 conflict remain flagged; the original fallback data survive. New losing-candidate names are confined to ignored companions. Denkingen 2023 is corrected to 887 winner votes in the StaLA parser as well as the municipal input. See known issues §25 and the source README.

**Key characteristics:**
- **Candidate-level data:** Unlike all other pipelines that track party vote shares, mayoral elections have candidate-level results (name, party affiliation, vote count, runoff status).
- **Multiple rounds:** Many mayoral elections have first-round and runoff elections.
- **Raw data:** `data/mayoral_elections/raw/<state>/` — state-specific Excel files and CSVs.

**NRW classifier** (in `process_nrw_file()` and `process_nrw_candidates()`): the AGS suffix is ambiguous in NRW because both kreisfreie Städte and Landkreise have AGS ending in `"000"`. Classification uses the `gemeinde` name column instead — `"Krfr. Stadt X"` / `"Kreisfreie Stadt X"` → Oberbürgermeisterwahl; `"Kreis X"` / `"-Kreis"` / `"Hochsauerlandkreis"` / `"Städteregion Aachen"` → Landratswahl.

**BW Stage-0 parser** (`code/mayoral_elections/00_bw_parse.py`): parses Tables 13 (per-round Rahmendaten) and 14 (the elected person) of the Statistical Office's report `BW_Buergermeisterwahlen_2024_StatBericht_B-VII-3-j25.pdf` into `data/mayoral_elections/raw/baden_wuerttemberg/bw_parsed.csv` (winner-only, one row per Gemeinde-round; SH/MV-style block in Stage 1). Parsing is **token-order based**, not fixed-x: the table block drifts ~20 pt between pages and pdfplumber sometimes merges, sometimes splits the Lfd.Nr+AGS token — so rows anchor on the `dd.mm.yyyy` Wahltag / the rightmost numeric block, and the AGS is the first left-margin all-digit token of length ≥ 6. **BW office classifier:** the report carries no office title, so Oberbürgermeisterwahl is assigned by AGS — the 9 Stadtkreise (pinned by AGS) plus the 96 Große Kreisstädte (Stand 1.1.2025, matched to the Gemeinde column by normalised name, with the `Weingarten` name collision pinned to AGS `08436082`). The parser hard-fails if it does not resolve exactly 96 Große Kreisstädte. **BW data limitations:** no party (`winner_party`/`candidate_party` always NA), winner-only (no losing candidates, `n_candidates` NA), and the winner's votes are known only for the decisive round (Hauptwahl votes NA where a Neuwahl/Stichwahl followed). Wahlart `N` (Neuwahl, pre-Aug-2023) and `S` (Stichwahl, post-Aug-2023) both map to `round = "stichwahl"`. The online BW Statistikdatenbank (table `14431_…`) holds nothing beyond the report — no losing-candidate or party microdata is published anywhere, and regionalstatistik.de/destatis carry no mayoral data at all. **Lossless intermediate:** `bw_parsed.csv` additionally captures every per-Gemeinde field the report gives but the unified schema does not surface — `amtsperiode` (term number of the elected mayor), `hauptamtlich` (TRUE = hauptamtlich / FALSE = ehrenamtlich; 58 ehrenamtliche in 2024), `eu_citizen` (Unionsbürgerschaft; 1 in 2024), `briefwaehler` (postal-vote count) and `wahlgrund` (A = Ablauf der Amtszeit / S = Sonstige Gründe). The R Stage-1 scripts ignore these BW-only extras.

### 7.1.1 Known IT.NRW source-data issues

- **NRW 2025 Stichwahl date typo (patched in pipeline)**: `KW 2025 Oberbürgermeister-Landratswahlen.xlsx` has every Stichwahl row's date encoded as Excel serial `44101` (= 2020-09-27) instead of `45928` (= 2025-09-28). Verified by direct XML inspection of `xl/worksheets/sheet1.xml`. The Stage 1 scripts patch this automatically with a narrow rule (only the 2025 OB file, only the `2020-09-27` value). Remove this patch when IT.NRW corrects the source.

### 7.2 Why no harmonization exists yet

Mayoral elections pose unique harmonization challenges:
- Candidate-level results do not aggregate the same way party vote shares do — you cannot meaningfully sum candidates across merged municipalities.
- Election timing is highly irregular (not synchronized across municipalities).
- The relevant outcome variables (incumbent party, margin of victory, candidate characteristics) require different aggregation logic than vote counts.

A `02_mayoral_harm.R` script has not yet been written.

### 7.3 Candidate characteristics (Stage 4)

**Scripts:**
- `code/mayoral_elections/04a_build_gender_lookup.py` — builds gender lookup using Python `gender-guesser` package
- `code/mayoral_elections/04_candidate_characteristics.R` — merges gender + migration background into candidates

**Pipeline dependency chain:**
```
01b_mayoral_candidates.R  →  mayoral_candidates.rds (base data, 32 cols)
                                    ↓
04a_build_gender_lookup.py  →  gender_guesser_lookup.csv (2,311 unique names)
                                    ↓
04_candidate_characteristics.R  →  mayoral_candidates.rds (enriched, 44 cols)
                                    + name_origin_lookup.rds
```

**Gender classification** uses `gender-guesser` (Jorg Michael's `nam_dict.txt`, ~70,000 names with country-specific gender codes). Classification cascade: Germany-specific → hyphenated-name fallback → global → accent-normalized → manual overrides (~90 entries). Raw gender from RLP/SL source data takes precedence. Lookup is pipe-delimited CSV to avoid quoting issues with names containing special characters.

**Migration background** uses rule-based name-origin classification: Turkish (surname + firstname lists), Arabic (surname patterns + firstname lists), Eastern European (surname regex patterns), Southern European (surname regex patterns). Applied to unique (first_name, last_name) pairs and merged back.

**Idempotency**: The script detects enrichment columns from prior runs and re-runs `01b_mayoral_candidates.R` via `source()` to get clean base data. This prevents predicted genders from cascading as "raw" on re-runs.

**Validation results:**
- Gender: 99.79% accuracy on 1,892 RLP ground-truth cases (F1 = 0.989), 100% on 171 SL cases
- 100% coverage of named candidates (14,187 / 14,174)
- Migration background: 255 / 14,859 (1.7%) flagged as non-German origin

---

## 8. County Elections (Kreistagswahlen)

### Pipeline status

Processing code exists in `code/county_elections/01_county_elec_unharm.R` (Stage 1 — unharm) and `02_county_elec_harm_21.R` (Stage 2 — harmonized to 2021 boundaries, split into `_muni` municipality-level and `_cty` county-level outputs). A separate script `03_county_seats.R` builds a county-year council-composition panel (see below). Work in progress; multiple states implemented (see table below).

**Script:** `01_county_elec_unharm.R`
**Output:** `data/county_elections/final/county_elec_unharm.{rds,csv}` — 71,041 rows × 499 columns, 13 states (`01, 03, 05, 06, 07, 08, 09, 10, 12, 13, 14, 15, 16`)

Stage 2 (`02_county_elec_harm_21.R`) yields `county_elec_harm_21_muni.{rds,csv}` (44,018 rows × 510 cols, 11 municipality-level states) and `county_elec_harm_21_cty.{rds,csv}` (2,393 rows × 507 cols, all 13 states).

### Implemented states

| State | Code | Years | Format | Notes |
|---|---|---|---|---|
| Sachsen-Anhalt (ST) | 15 | 1994–2024 (8 elections) | Excel (.xlsx) + CSV (2024) | Multi-row headers; row 1 = party names |
| Thüringen (TH) | 16 | 2004–2024 (6 elections) | Excel (.xlsx) | Two-row headers (party + Stimmart); "Kreistag" filter |
| Mecklenburg-Vorpommern (MV) | 13 | 2014–2024 (3 elections) | XLSX (2014) + CSV (2019, 2024) | CSV: `Ausgabe=="A"` filter for absolute values; `x` → NA |
| Sachsen (SN) | 14 | 1994–2024 (7 elections) | Excel (.xlsx); 1994 legacy BIFF `.XLS` | Legacy (1999–2014) vs modern (2019+) format; **SN 2014 has party names in row 5 not row 4**. **1994 is Kreis-level only** — parsed by `00_sn_1994_parse.py`, routed through the county crosswalk, so it reaches `_cty` but not `_muni`; six 2021 counties carry `flag_partial_coverage` because the Verfassungsgericht annulled four Kreistagswahlen. 1995 (the re-run in those four Kreise) is **not ingested**: the source carries names only, no AGS. |
| Brandenburg (BB) | 12 | 2003–2024 (5 elections) | Excel (.xlsx) | Ballot-district level → municipality aggregation, 2,104 rows (436/420/418/417/413). **BB 2024 uses 12-digit ARS (not 8-digit AGS)** — see ARS→AGS note below. Pooled postal ballots are allocated back to municipalities (`bb_postal_allocation`, see below); the 2003/2008 allocation rests on a much weaker assumption than 2014+. 1993/1998 are PDF only and not yet digitized |
| Rheinland-Pfalz (RP) | 07 | 1964–2019 (12 elections) | Excel (.xlsx), one StaLA file | **Longest series in the dataset.** Statistisches Landesamt Rheinland-Pfalz Sonderauswertung 111-AD26-0373 (July 2026), sheets `KT_Gemeindeebene_*`. Four header rows, `Schlüssel` printed once per Gemeinde block (fill down), two 26-column blocks (gültige / ungewichtete Stimmen). Schlüssel = Kreis(3)+VG(2)+Gemeinde(3) → **AGS = `07` + Kreis + Gemeinde** (the VG digits are *not* part of the AGS). Party figures are the *gewichteten* Stimmen (Kumulieren/Panaschieren), rescaled to sum to valid ballots, so `invalid = Wähler − gültig` applies. Every Gemeinde-year sum reconciles exactly with the file's own `KT_Kreisebene_*` subtotals (432/432 Kreis-years, all party columns). **Delivered on 2025 boundaries for every year** (already harmonised at source) |
| Baden-Württemberg (BW) | 08 | 1994–2024 (7 elections) | Excel (.xlsx) + GENESIS flat CSV (2024) | **Kreis-level** (5-digit AGS + "000"), 35 Landkreise (Stadtkreise hold no Kreistag). 2024 from StaLA GENESIS table 14411_0002 via `parse_bw_kt_genesis()`, using raw **"Gültige Stimmen bei Verhältniswahl"** (cumulative votes). No turnout in the 2024 source → `eligible/number/invalid_votes`, `turnout` NA. The local **Wählervereinigungen** bloc is residual-backfilled into `waehlervereinigungen` for 2004–2019 (`bw_add_wv_residual()`) so per-Kreis shares sum to ~1.0 across years; 1994/1999 already break it out (`fwv`/`wv`/`gemeinsame_wv`). Named-party shares unchanged |

### Architecture

- **Party normalization**: `normalise_party_cty()` function maps raw party names to snake_case (separate from but similar to state election `normalise_party()`)
- **NA vs zero tracking**: Per-party NA means "party did not field candidates in this municipality" (distinct from 0.0 = ran but got zero votes). Implemented via `tapply` NA-tracker before aggregation, restored after `sum(na.rm=TRUE)`
- **Vote shares**: All party columns are shares (party_votes / valid_votes), not absolute counts. Absolute counts are in `eligible_voters`, `number_voters`, `valid_votes`, `invalid_votes`
- **Deduplication**: When multiple raw party names normalize to the same label (e.g., BB 2003: "BV-BB (Zusammenfassung)" and "BV/BBS/FB" both → `bvb_fw`), a `_2` suffix is appended

### Known pitfalls encountered

- **Tibble name-mangling**: When `read_excel(col_names=FALSE)` produces `...N` column names, `names<-` / `colnames<-` / `setNames` on the resulting tibble or tibble-derived data.frame can silently append `....N` suffixes (e.g., `ags` → `ags....2`). This breaks `$` lookups and `data.table` `by=` operations. **Workaround**: build data frames column-by-column with `df[["name"]] <- vec` instead of bulk renaming.
  A second, subtler route into the same failure bit the BB parsers (fixed): `unlist(raw[1, ])` keeps the `...N` names, so `which(headers == "AGS")` returns a *named* integer, and `c(ags = <named 2>)` composes the names into `ags....2` — the column map is poisoned before any data frame is built, so the column-by-column pattern alone does not save you. **Always `unname()` the header vector** before using it for position lookups
- **Header-row shifts**: Some states change which Excel row contains party names between election years (SN 2014: row 5 instead of row 4). Always validate that the detected header row actually contains party names
- **BB 2024 ARS→AGS**: Brandenburg 2024 switched from 8-digit AGS to 12-digit ARS (Amtlicher Regionalschlüssel). The ARS layout is Land(2) + RB(1) + Kreis(2) + Amt/Gemeindeverband(4) + Gemeinde(3), so **AGS = `substr(ars, 1, 5)` + `substr(ars, 10, 12)`, *not* the first 8 characters** — taking the first 8 splices in the Amt code and collapses every Gemeinde of an Amt onto one key (it only looks right for the 4 kreisfreie Städte, whose Amt code is `0000`). Same rule as the 12-digit RP codes. The file also uses an "aggregated party" section (cols 30–63) separate from individual candidate results (cols 65+); the parser reads the aggregated block only, so parties are not double-counted
- **BB 2008 Einzelbewerber**: 2003/2014/2019 carry a single EB summary column, but 2008 has one column per individual candidate (`EB Jilg`, `EB Klos`, …) and no summary. These are summed into `einzelbewerber`; skipping them dropped up to 25% of a municipality's votes and left party shares summing to as little as 0.75
- **BB "Briefwahl" rows**: In 2003/2008 the postal ballot districts carry `Gemeindename = "Briefwahl"` instead of their municipality's name. Because aggregation groups on (`ags`, `ags_name`), they formed their own group, which the later `eligible_voters > 0` filter then silently discarded — 228k votes in 2003 and 355k in 2008. `canonical_ags_name()` now pins one name per AGS before aggregating. Cottbus 2019 needs the same care for a different reason: it is reported as two city-council Wahlkreise whose names carry an Ortsteil list after a colon, which is stripped
- **BB pooled postal votes are allocated back to municipalities** — see the dedicated subsection below. Amtsangehörige Gemeinden pool their postal ballots into a district that carries no municipality AGS (`120xx900` in 2003/2008, an Amt code in 2014/2019/2024); left alone these rows are unattributable and were formerly dropped, costing 6.9%/9.6%/2.3%/2.8%/3.4% of all valid votes and leaving turnout structurally understated for every Gemeinde inside an Amt. The 4 kreisfreie Städte were never affected (their postal votes carry the city's own AGS)

### Brandenburg postal-vote allocation

Controlled by `bb_postal_allocation` at the top of the Brandenburg block in
`01_county_elec_unharm.R`. **To change the behaviour, edit that one line and re-run
`01` then `02`.** Three settings:

| Setting | Effect |
|---|---|
| `"all"` (default) | Allocate every pool, all five years |
| `"amt"` | Allocate only the Amt-level pools of 2014/2019/2024, where a Wahlschein-based weight exists; leave 2003/2008 Urnenwahl-only |
| `"none"` | Drop all pooled postal votes (behaviour before 2026-07-28) |

This mirrors what `01_federal_muni_unharm.R` does for joint Briefwahlbezirke
(`blocked_weight = A2 / county_blocked`). The two year groups are **not** equally
well founded, and users should treat them differently:

- **2014 / 2019 / 2024 — strong.** The pool is a single Amt, and each Gemeinde
  reports `Wahlberechtigte A2` (eligible voters holding a Wahlschein), which is the
  same key the federal pipeline uses. Pool→member linkage is exact: 2024 reads the
  `Amtsnummer/Verbandsgemeinde` column straight from the file; 2014/2019 match the
  pool's Amt **by name** against the Gemeindeverzeichnis (`31122013`/`31122017`),
  deliberately not by code, because Amt Unterspreewald's Verband code changed
  (5112→5114) between GV vintages. Validation: summed member A2 explains pooled
  ballots at a ratio of 0.90 (range 0.67–0.97) — the expected postal return rate.
- **2003 / 2008 — weak, and the first thing to reconsider.** The A1/A2/A3 columns
  exist but are entirely zero, so no Wahlschein weight is available, and the pooled
  rows are anonymous (`Gemeindename = "Briefwahl"`, `Gemeinde = 900`,
  `Wahlbezirk = 9001, 9002, …` running sequentially inside a Landkreis) — they
  identify only the Kreis, never the Amt. Allocation therefore spreads a
  **Kreis-wide** pool across every Gemeinde in that Landkreis by eligible-voter
  share, assuming uniform postal propensity *and* uniform postal vote choice across
  the whole Kreis. These are also the years with the most at stake (6.9% and 9.6%
  of valid votes). Set `bb_postal_allocation <- "amt"` if that assumption is too
  strong for your application.

Implementation notes: the three 2014 pools that span several Verbände at once
("BW 9004 Oder-Welse,Gartz", "BW 9018 NWU,Uckerland,Brüssow,Gramzow",
"BW 9011 Lychen,Boitz.L.,Gerswalde") are pinned explicitly in
`bb_multi_pools_2014` — name matching cannot resolve their abbreviations, and
matching on the numeric code would have silently misassigned them (pool `12073904`
would have landed on Amt Gartz). Any pool that cannot be resolved is a **hard
error**, never a silent drop. Allocated party counts are integerised by largest
remainder so they still sum exactly to the municipality's added valid votes;
without that, every allocated municipality trips
`flag_total_votes_incongruent` downstream. After allocation ≥99.999% of raw valid
votes are captured in all five years (residual is integer rounding), and statewide
turnout reconciles with the official figures: 45.8% (2003), 49.4% (2008), 46.2%
(2014), 58.4% (2019), 66.0% (2024) — none of which was reproducible before

### Remaining states (not yet implemented)

All thirteen Flächenländer now have a parsing block. The three city-states are
out of scope: Berlin and Bremen have no Landkreise, and Hamburg holds
Bezirksversammlungswahlen, which are not comparable to a Kreistagswahl.

**Brandenburg currently produces no rows.** `parse_bb_xlsx()` hits the documented
tibble name-mangling problem (`ags` becomes `ags....2` after
`read_excel(col_names = FALSE)`), so the block fails with
`Objekt 'ags' nicht gefunden` and the script skips BB with a warning. This is a
pre-existing defect, unrelated to the RP addition; the fix is to build the data
frame column-by-column as described under "Known pitfalls" above.

### County council seats panel (`03_county_seats.R`)

Separate from the Kreistagswahl vote pipeline. The script reads the hand-compiled 2008–2022 file and parses cached official seat results for Schleswig-Holstein 2023, Baden-Württemberg, Brandenburg, Mecklenburg-Vorpommern, Rheinland-Pfalz, Saarland, Sachsen, Sachsen-Anhalt, and Thüringen 2024, and Nordrhein-Westfalen 2025. It produces `data/county_elections/final/county_council_seats.{rds,csv}`, a balanced yearly panel of council composition with 400 counties × 18 years (2008–2025). It carries each seat vector forward until the next election and leaves `government_party` missing in the new years rather than inferring it from seat pluralities.

Each parser must return one normalized row per county, use five-digit county codes, and map all labels into the existing nine public seat categories. The build stops on unknown or duplicate codes, nonnumeric or negative seats, unexpected state-year counts, changed source schemas, or a new official row whose party seats do not sum to its council total. The script also reconstructs Rheinland-Pfalz 2019 from the same official report as an overlap audit. Three documented discrepancies with the frozen hand-compiled panel are retained; any change to that discrepancy set stops the build. See `docs/county_seats_coverage_2025.md` for sources, exceptions, and spot checks.

---

## 9. European Elections

**Scripts:** `code/european_elections/01_european_muni_unharm.R`, `code/european_elections/02_european_muni_harm.R`

**Coverage:** 2009, 2014, 2019, 2024 (all European Parliament elections since 2009)

**Output:**
- `data/european_elections/final/european_muni_unharm.{rds,csv}` — 44,730 rows × 87 columns (71 party columns)
- `data/european_elections/final/european_muni_harm.{rds,csv}` — 42,994 rows × 90 columns (harmonized to 2021 boundaries)

### Raw data

Ballot-district-level results from the Bundeswahlleiter, one file per election year:

| Year | File | Encoding | Separator | Skip rows |
|------|------|----------|-----------|-----------|
| 2009 | `ew09_wbz/EW09_Wbz_Ergebnisse_utf8.csv` | UTF-8 (converted from UTF-16) | TAB | 4 |
| 2014 | `ew14_wbz/EW14_Wbz_Ergebnisse.csv` | UTF-8 BOM | ; | 4 |
| 2019 | `ew19_wbz/ew19_wbz_ergebnisse.csv` | Latin-1 | ; | 4 |
| 2024 | `ew24_wbz/ew24_wbz_ergebnisse.csv` | UTF-8 BOM | ; | 0 |

### Stage 1 — `01_european_muni_unharm.R`

Config-driven loop processes each year identically despite format differences:

1. **Read raw data** with `fread(colClasses = "character")` to preserve German thousands separators (Saarland uses "." as thousands separator, e.g., "1.510" = 1,510).
2. **Construct 8-digit AGS** from Land + Regierungsbezirk + Kreis + Gemeinde.
3. **Remap Bezirksart (BA):** BA=6 (Sonderwahlbezirke) → BA=0, BA=8 (unspecified voters) → BA=0.
4. **Keep every Niedersachsen row.** Each row of the files is one ballot district, so none is an aggregate. NI codes with Gemeinde suffix ≥ 400 are Samtgemeinde-level (or Kreis-wide) Briefwahl districts (BA=5, suffix 9xx, `999` in 2014, no electorate), which step 6 allocates like any other shared mail-in district, and the gemeindefreie Bezirke Lohheide (`03351501`) and Osterheide (`03358501`), which are real municipalities. Until September 2026 this step dropped all of them: 47,798 / 80,907 / 102,505 / 163,216 valid votes (2009/2014/2019/2024), plus about 1,000 eligible voters of the two gemeindefreie Bezirke. Membership in a pool comes from `Kennziffer Briefwahlzugehörigkeit` (BWBez), not from the `Verbandsgemeinde` column: in the Heidekreis, pools mix Samtgemeinde members, Einheitsgemeinden and Osterheide under Kreis-level codes.
5. **Distribute Gem=999 dummy rows:** Remap BA from 0 to 5 so they enter the shared Briefwahl pool and are distributed proportionally rather than kept as spurious municipalities.
6. **Briefwahl (mail-in) allocation:** All municipalities of a Kreis that form a joint Briefwahlvorstand carry the same 2-digit `Kennziffer Briefwahlzugehörigkeit` (BWBez; `0`/`00` = none), per the Bundeswahlleiterin's Hinweise. Every BA=5 row with a nonzero BWBez is therefore pooled per `(county, BWBez)` and distributed, weighted by polling-card holders (A2 + A3; by eligible voters until December 2026 and still for a pool without polling-card holders), over every municipality with polling stations under that key; a key with a single municipality hands it all of its votes, and BA=5 rows under `0`/`00` stay with their municipality. This matters where a joint board's districts are booked on the lead municipality's own code as well as on the board's 9xx/999 code (Sachsen 14628 in 2009; Thüringen Verwaltungsgemeinschaften in 2014 and 2024) or where a member's own BA=5 rows are empty (Mecklenburg-Vorpommern 13074 in 2019, Baden-Württemberg 08237 in 2024). Until September 2026 such a lead kept all its BA=5 rows and the board's pooled districts went to the other members only, which pushed 13 of them above 100 % turnout. In all 11 keys the pooled postal voters match the Wahlschein holders (A2) of the whole group — 0.84–0.94 per holder (14628: 0.91 without the Sonderwahlbezirk in its pool), as in ordinary pools (median ≈0.91) — and not those of either side alone. `allocate_pool()` uses largest-remainder rounding, so allocated voter counts are whole numbers that add up to exactly the pool's; invalid votes and Wahlschein voters are split in proportion to the allocated voters, so `number_voters = valid_votes + invalid_votes` in every municipality. Party votes are not rounded (until September 2026 each party was rounded separately, so party votes missed `valid_votes` by up to 0.25 % per state). By default (since December 2026) they are raked: fitted to both each municipality's allocated valid votes and the pool's party votes, starting from its in-person party shares. With `GERDA_MAILIN_METHOD=proportional` they are the allocated valid votes split in the pool's party proportions, written to the `_proportional` files. The script stops if a pool has no municipality to go to.
7. **Remove zero-voter municipalities** (gemeindefreie Gebiete with eligible_voters=0 and number_voters=0), then **reconcile with the raw file**: per state, eligible voters, voters, valid and invalid votes (and A1/A2/A3/B1) must equal the ballot-district file exactly and party votes to floating-point precision, or the script stops.
8. **Normalise party names** via `normalise_party_eu()` (~90 mappings covering all raw party names across all 4 years).
9. **Combine years**, fill missing party columns with 0, compute vote shares (`party / valid_votes`, `NA` where `valid_votes` is 0) and turnout. The script stops if any year lacks its valid-vote column, any ballot district lacks a turnout count or has party votes that do not sum to its valid votes, or any municipality's shares do not sum to 1. A blank party cell is a party not on that ballot (CSU in 11 Rheinland-Pfalz districts in 2019) and counts as 0.

**Key statistics per year:**

| Year | Municipalities | Parties | Eligible voters | Turnout |
|------|---------------|---------|-----------------|---------|
| 2009 | 12,127 | 32 | 62,222,873 | 43.3% |
| 2014 | 11,129 | 25 | 61,998,824 | 48.1% |
| 2019 | 10,840 | 41 | 61,600,263 | 61.4% |
| 2024 | 10,634 | 35 | 61,963,020 | 64.7% |

Eligible voters, voters and valid votes equal the ballot-district files' totals exactly; for 2019 and 2024 these are the official results (2024: 40,114,939 voters, 39,810,489 valid).

### Stage 2 — `02_european_muni_harm.R`

Harmonizes all years to 2021 municipality boundaries using population-weighted crosswalks:

1. **Convert vote shares to counts** (`share × valid_votes`), aggregate Berlin Bezirke per year.
2. **Crosswalk year mapping:** 2009→2009, 2014→2014, 2019→2019, 2024→2020.
3. **Join crosswalk** by `(ags, year)`. Year-1 fallback for unmatched AGS (splits matched/unmatched first per CLAUDE.md fallback pattern).
4. **Identity codes** for AGS that exist unchanged in 2021 boundaries.
5. **Manual merger mappings** for post-2020 mergers: Jahnatal (SN, 2 predecessors), Uder (TH, 11 predecessors), Berga-Wünschendorf (TH, 2 predecessors).
6. **Weighted aggregation** by `(ags_21, election_year)`, recompute vote shares (`party / valid_votes`) from the unrounded weighted counts, then round the voter counts and recompute turnout. Rounding each party's weighted votes before dividing (as until September 2026) made shares miss 1; the script now stops if any row's shares do not sum to 1.

**Harmonized municipality counts:** 10,789 (2009) / 10,787 (2014) / 10,785 (2019) / 10,633 (2024).

### Vote share denominator

European elections use `valid_votes` as the vote share denominator, like the state and municipal pipelines, in both the unharmonized and the harmonized file (Stage 2 converts shares to counts and back with the same denominator). Releases before September 2026 used `number_voters`; an older share converts as `share × number_voters / valid_votes`. All four raw files report valid votes for every ballot district, and there party votes sum exactly to them. They do so in both output files too, so party shares sum to exactly 1 in every row. In municipalities that receive shared mail-in votes the allocated party votes are not whole numbers, so `share × valid_votes` is fractional there (as it is throughout the harmonized file).

---

## 10. Cross-Pipeline Comparison Table

| Feature | Federal (Muni) | Federal (County) | State | Municipal | Mayoral | European |
|---|---|---|---|---|---|---|
| **Raw data source** | Ballot-district CSVs/TXTs | County-level CSVs | GENESIS API | 16 state Excel/CSVs | State Excel/CSVs | Ballot-district CSVs |
| **Geographic unit** | Municipality (8-digit AGS) | County (5-digit) | Municipality (8-digit AGS) | Municipality (8-digit AGS) | Municipality (8-digit AGS) | Municipality (8-digit AGS) |
| **Time span** | 1980–2025 | 1953–2021 | 1946–2026 | 1990–2026 | Varies by state | 2009–2024 |
| **Vote share denominator** | `number_voters`† | `number_voters`† | `valid_votes` | `valid_votes` | N/A (candidate-level) | `valid_votes` |
| **Turnout formula** | `number_voters / eligible_voters_orig` | `number_voters / eligible_voters` | `number_voters / eligible_voters` | `number_voters / eligible_voters` | N/A | `number_voters / eligible_voters` |
| **Harm method** | Weighted sum of counts | Weighted sum of counts | Weighted mean of shares (02) / Weighted sum of counts (02b, 04, 05) | Hybrid: weighted sum (counts) + weighted mean (shares) | None | Weighted sum of counts |
| **Target boundaries** | 2021 and 2025 | 2021 | 2021, 2023, and 2025 | 2021 and 2025 | N/A | 2021 |
| **Mail-in handling** | Yes (blocked_weight allocation, raked party votes) | No (included in county totals) | No | No | No | Yes (polling-card weighted allocation, raked party votes) |
| **Manual AGS corrections** | ~17 cases | ~50 via year-shifting | Present | Present | N/A | ~15 cases (mergers + identity codes) |
| **Quality flags** | `flag_unsuccessful_naive_merge`, `flag_total_votes_incongruent`, `flag_naive_turnout_above_1` | `flag_unsuccessful_naive_merge` | Present | Zero-vote indicator flags | N/A | `flag_turnout_above_1`, `flag_unsuccessful_naive_merge`, `flag_aggregated` |
| **Pipeline completeness** | Complete (raw → harm_21, harm_25) | Complete (unharm → harm) | Complete (unharm → harm_21, harm_23, harm_25) | Complete (unharm → harm_21, harm_25) | Partial (unharm only) | Complete (unharm → harm_21) |

† In the harmonized federal datasets, vote shares are recomputed as `party / total_votes` where `total_votes` = row sum of all party columns. This may differ slightly from `valid_votes` due to rounding during harmonization.

### Key methodological divergences

**1. Vote share denominator:**
The federal pipeline uses `number_voters` (all voters, including those who cast invalid ballots) as the denominator for vote shares in the unharmonized data. State, municipal and European pipelines use `valid_votes` (excluding invalid ballots); the European pipeline switched from `number_voters` in September 2026. In harmonized federal data, the denominator becomes `total_votes` (the sum of all individual party vote columns after harmonization).

**2. Harmonization method:**
This is the most consequential divergence across pipelines:
- **Federal (muni + county) and State harm_21/harm_23/harm_25 (scripts 02b, 04, 05):** Convert shares → counts, compute weighted sum of counts, reconvert to shares. This preserves the absolute vote information and handles size differences between source municipalities correctly.
- **State harm (old script 02):** Compute weighted mean of shares directly. This can slightly over-weight small municipalities' vote shares relative to their population contribution. Retained for backward compatibility (2006–2019 only).
- **Municipal:** Hybrid approach — weighted sum for raw voter counts, weighted mean for party vote shares.

**3. Mail-in vote allocation:**
The federal and European municipality pipelines handle joint mail-in voting districts. Both use ballot-district-level source data where shared Briefwahl districts must be allocated to individual municipalities. Both allocate a shared district's votes to its members by polling-card holders (A2 + A3; the European pipeline within `(county, BWBez)` groups) and, by default, rake the members' party votes; `GERDA_MAILIN_METHOD=proportional` builds `_proportional` files with the district's party shares for every member (`code/shared/mailin_raking.R`). County-level data arrive with mail-in votes already allocated; for state elections see the Briefwahl note in the state section.

**4. Party groupings:**
The `far_right`, `far_left`, and `cdu_csu` composite variables are defined in the federal pipeline (`00_federal_muni_raw.R`) and reused in the county pipeline. State and municipal pipelines have their own party name mappings. The state `far_right` adds FDVP, pro NRW / pro Deutschland and the DLVH, leaves out the DSU (which the federal and county definitions still count), and is `NA` in a state-year whose source names no far-right party but books votes as `other` (Niedersachsen 1990/1994, Bayern 1990, Bremen 2011).

---

## 11. Possible Next Steps

As of February 2026, the following data gaps remain.

### Not yet integrated (raw data exists, no processing code)

**County elections (Kreistagswahlen)** — This gap is closed: the pipeline
(`01_county_elec_unharm.R` + `02_county_elec_harm_21.R`) now covers all thirteen
Flächenländer, with Rheinland-Pfalz 1964–2019 added in July 2026 (see §8).
Brandenburg has a parsing block but currently yields no rows (see §8). Remaining
county-election gaps are individual cycles rather than whole states: NRW
Kreistag 2025 and the September 2026 Niedersachsen elections.

### Partially integrated

**Mayoral elections** — 13 states, `mayoral_unharm` (59,802 rows), `mayoral_harm` (54,897 rows mapped to 2021 boundaries), `mayoral_candidates` (119,423 rows with candidate characteristics). Stage 4 scripts (`04a_build_gender_lookup.py` + `04_candidate_characteristics.R`) add predicted gender and migration background for all named candidates. The newest cycle (8 March 2026 Bayern, 15 March 2026 Hessen Kommunalwahlen) is added by dedicated Stage-0 scripts — `00_by_kommunalwahl2026_parse.py` (official Landesamt Mandatsträger XLSX, full votes) and `00_he_kommunalwahl2026_scrape.py` (hessenschau result pages; now superseded by HSL/municipal full counts). Landratswahlen split to the separate `data/landrat_elections/` datasets.

**Mayoral elections — Schleswig-Holstein** — Data scraped from `wahlen-sh.de`, covering 2023–2025 (45 elections, 110 candidates).

**Mayoral elections — RLP data quality** — RLP provides percentages only (no absolute vote counts). All count columns are NA for the 1,205 RLP rows (1,083 mayoral, 122 Landrat).

### Could be extended

**Federal county-level elections** — The county pipeline ends at 2021 (`btw2021kreis.csv`). BTW25 data exists at the municipality level and could be aggregated to county level. (Note: an initial `federal_cty_unharm`/`federal_cty_harm` pipeline has been created but needs external validation.)
