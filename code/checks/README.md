# Data Quality Checks

This folder contains scripts to check data quality and diagnose issues in the German election data.

## Organization

### Federal Elections - Municipality Level

#### Raw Data & Mapping
- **`checks_federal_muni_raw_data_mapping.R`**
  - Checks if all municipalities from raw data are successfully mapped to `ags_21` or `ags_25`
  - Verifies that all raw data appears in harmonized datasets
  - Identifies unmapped AGS and missing municipalities
  - **Consolidates:** `checks_raw_data_mapping.R`, `checks_harmonization_coverage.R`, `checks_harmonization_mapping.R`

#### Harmonization Issues
- **`checks_federal_muni_missing.R`**
  - Diagnoses missing values in harmonized federal election data
  - Compares `federal_muni_harm_21` vs `federal_muni_harm_25`
  - Identifies municipalities with missing election results
  - Analyzes municipality count stability across years

- **`checks_federal_muni_harmonization_stability.R`**
  - Checks why the number of municipalities in `harm_21` is not stable across years
  - Should be exactly the same as 2021 (10641) for all years
  - Identifies extra municipalities that appear in earlier years but not in 2021
  - Analyzes crosswalk issues (ags_21 in crosswalk that don't exist in 2021 data)
  - **Consolidates:** `checks_harm_21_stability.R`, `checks_harm_21_discrepancy_cause.R`, 
    `checks_crosswalk_ags21_not_in_2021.R`, `checks_extra_municipalities_source.R`, 
    `checks_when_extra_disappear.R`

#### General Checks
- **`checks_federal_muni_21.R`** - Audit of the `federal_muni_harm_21` dataset.
  38 assertions across 10 groups: identifier integrity, state coverage, vote-share
  and turnout arithmetic, vote conservation against `federal_muni_unharm`, Inf/NaN,
  party availability windows, and year-on-year plausibility. **Exits 0 iff all
  checks pass**, so it can gate a pipeline re-run; warnings do not fail it.
  Verified to fail on the AGS mis-padding, silent-state-absence and
  fabricated-votes defect classes.
- **`checks_federal_muni_25.R`** - General checks for harm_25 dataset
  (still diagnostic-only — prints, no assertions)

### Crosswalks

- **`checks_crosswalks_zero_weights.R`**
  - Checks for zero weights (pop_cw = 0 or area_cw = 0) in crosswalks
  - Identifies municipalities with zero weights and analyzes why

- **`checks_crosswalks_raw_data.R`**
  - Checks raw data files used for crosswalk creation
  - Identifies missing population/area data in raw Excel files
  - Analyzes change types (law_short) with missing data

### State Elections

- **`check_state_missingness.R`** checks Hessen 1958/1962 against the original
  workbook, Rheinland-Pfalz source totals and missing participation, the separate
  MV 1990 CSU/DSU entries, the documented SH 1983 limitation, and every CSV/RDS
  column in the four current municipality datasets. Supply a directory holding
  pre-change RDS files to verify that only unknown `invalid_votes` changed.
- **`check_state_excel_missingness.py`** verifies workbook hashes, XML, styles,
  row/cell counts and sampled values, plus every `invalid_votes` value and blank
  against CSV in those four datasets.
- **`check_state_farright_postal.R`** pins the October 2026 fixes from Hanno's
  notes: REP/NPD in `rep`/`npd` for Bayern 1994--2013, every list read for SH
  2000--2009 and Bremen 1999--2007 (official NPD/DVU/SSW shares, `other` 0),
  `far_right` NA exactly where the source cannot identify far-right votes, MV
  postal pools conserved, flagged, integer and with voters = valid + invalid (2016
  and 2021 against the source's Land row), the Sachsen-Anhalt 2011/2016 pools, and
  (second round) party votes = valid votes in every allocated row, Wahlkreis-
  weighted partial members (Thale, Jessen, Petersberg), Stralsund 1994/1998, the
  MV 2011 Amt members, Neukalen 2002 and Bremen 1999-2007 against the sources'
  Land rows; (third round) the `far_left` NA set and the far-right classification
  (pro NRW / pro Deutschland and DLVH counted, DSU not); (fifth round) Bremen
  1991/1995 in the `far_left` NA set, Hamburg's HLA and NL and Rheinland-Pfalz
  1991's Deutsche Allianz in `far_right`; (section 8) Sachsen-Anhalt 1990--2006
  pools by Landtagswahlkreis: no 1990/1994 Land pool in Magdeburg or Halle, 1990
  Wahlkreis 2's Stendal pool in its Osterburg part, no 2006 pool for Gemeinden
  that count their own postal votes (the per-Wahlkreis sums are section 21 (d)
  of the Wahlkreis `99_audit.R`); (sections 10-12, December 2026) Bayern 1946--1990,
  the far-right lists counted before 1990, the official NPD count of Stadt Bremen
  1967 and the official Bremen counts of 1947--1995; (section 13) Bremerhaven
  2007 after the Wahlprüfung. Exits 1 on any failure;
  each check fails on the build it fixes.
- **`build_state_metadata.R`** regenerates the actual election coverage,
  field completeness and explicit column schema under
  `data/state_elections/metadata/`. Run after all four RDS outputs are rebuilt.

- **`checks_state_harm.R`**
  - Validates `state_harm_21`, `state_harm_23`, `state_harm_25`, and `state_2224_unharm`
  - 13 checks covering: coverage (states, years), turnout issues (NA, >1, =0), vote share deviations, party-specific issues (Bremen AfD, BSW, column naming), quality flags, and covariate gaps
  - Cross-dataset comparisons (valid vote totals across harmonization targets)

### Mayoral Elections

- **`checks_mayoral_unharm.R`**
  - Validates the `mayoral_unharm` dataset
  - Checks coverage by state, AGS format, vote count consistency, and candidate-level data integrity

### Council Elections (municipal and county)

- **`checks_council_cross_dataset.R`** - Compares `municipal_unharm`, `county_elec_unharm`
  and `state_unharm` against each other, which catches a dataset holding the wrong
  election or a party column holding another party's votes (both pass every
  within-dataset audit). Errors when municipal shares equal the Kreistag's for a
  state-year, or when a council result correlates negatively with the nearest
  Landtagswahl. **Exits 1 on any ERROR.** Calibrated on the Sachsen-Anhalt 2024
  municipal and Sachsen 2024 Kreistag defects (2026-09).

- **`check_st_council_elections.R`** - Sachsen-Anhalt council elections in
  `municipal_*`: every election in the raw sources (StaLA workbook, Landeswahlleitung
  files gw09/gw14, the 2024 file) is in `municipal_unharm` once with its own date,
  07.06.2009 adds up to the Land totals of gw09dat1, and the harmonized files keep
  each year's Land totals (territory that voted twice in 2009 counted once). Takes an
  optional output directory. **Stops on any FAIL.** Fails on the build published until
  December 2026 (wrong dates, 687 Gemeinden of 07.06.2009 missing) and passes after.

- **`check_muni_harm_pooled_shares.R`** - Party shares of merged municipalities in
  `municipal_harm` and `municipal_harm_25`, rebuilt from `municipal_unharm` and the
  crosswalks: every state-year of `municipal_unharm` from 1990 on is present; rows made
  of two or more whole predecessors carry the shares pooled over the predecessors'
  voters (about 2,600 rows tested per file), or over their electorate or population
  where a predecessor has no voter count (47 rows, Brandenburg 1993 and
  Mecklenburg-Vorpommern 1994); statewide voter-weighted shares equal those of
  `municipal_unharm` within 0.25 points. Takes an optional output directory. **Stops on
  any FAIL.** Fails on the build published until December 2026 (shares averaged with
  weight `pop_cw` alone, so a merged village counted as much as a town; statewide
  `other` up to 21 points too high) and passes after.

### Other Checks

- **`checks_muni_incomplete_elections.R`** - Checks for incomplete election coverage
- **`checks_muni_muni.R`** - Municipality-level checks
- **`checks_federal_county.R`** - County-level checks
- **`checks_state_muni.r`** - State election municipality checks
- **`check_agg_to_state.R`** - Aggregation to state level checks
- **`boundary_changes_2023.R`** - Boundary changes in 2023
- **`measurement_error_allocation.R`** - Measurement error analysis

## Usage

Run individual check scripts to diagnose specific issues:

```r
# Check raw data mapping
source("code/checks/checks_federal_muni_raw_data_mapping.R")

# Check harmonization stability
source("code/checks/checks_federal_muni_harmonization_stability.R")

# Check for missing values
source("code/checks/checks_federal_muni_missing.R")
```

## Output

Most check scripts save results to `data/data_checks/`:
- CSV files with problematic municipalities
- Summary statistics
- Diagnostic reports

## Old Scripts

Deprecated or consolidated scripts are moved to the `old/` folder.
