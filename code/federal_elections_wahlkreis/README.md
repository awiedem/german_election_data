# Federal elections at WAHLKREIS (constituency) level — pipeline

Bundestagswahlen 1949–2025 at the level of the **Wahlkreise** (single-member constituencies: 242 in 1949, 299 since 2002) — a new
geographic level for the federal tree, parallel to `code/federal_elections/` (municipality and county
levels) and analogous to `code/state_elections_wahlkreis/`.

## Pipeline

| Stage | Script | Purpose |
|---|---|---|
| Stage 0 | `00_download_raw.R` | Download the official Bundeswahlleiterin constituency result files (kerg/kerg2) for 2002-2025, the 1949-1998 kerg files from `btw_kerg.zip`, the 2025 reference tables and the 2021→2025 recomputation → `data/federal_elections/wahlkreis_level/raw/BTW{49..25}/` |
| Stage 1 | `01_federal_wkr_unharm.R` | Parse the three source layouts, reconcile every file to its own Land and Bund rows, normalise party labels, build the unharmonized long + wide outputs |
| Crosswalk | `02_wkr_crosswalk_21_25.R` | Build the 2021→2025 boundary crosswalk + the 2021 result expressed on 2025 boundaries |
| helper | `_normalise_party.R` | Party-name → snake_case normaliser (reused verbatim from the state Wahlkreis pipeline) |
| audit | `99_audit.R` | 40 deterministic checks over all four final outputs (re-run after any change) |

Run order: `00_download_raw.R` → `01_federal_wkr_unharm.R` → `02_wkr_crosswalk_21_25.R` → `99_audit.R`.

## Source

All data is official open data from **Die Bundeswahlleiterin** (Wiesbaden), under *Datenlizenz
Deutschland – Namensnennung – Version 2.0*. Three result-file layouts are handled:

- **`kerg2`** (flat/long, one row per Gebiet × Gruppe × Stimme): 2017, 2021, 2025.
- **`kerg`** (classic wide, multi-row header): 2002-2013. The parser auto-detects the 2002 "old" layout
  (2 columns per party, Erststimme-only tail parties) vs the 2005-2013 "modern" layout (4 columns per
  party incl. Vorperiode) from the column identities in the header rows, not from fixed strides.
- **`kerg` 1949-1998** (`parse_kerg_hist()`): the 2002 layout, but Windows-1252 text, the Land as a
  two-letter code (1949-1994) or as the number of the file's own Land row (1998, whose rows 912-916 are
  not in AGS order), one vote in 1949, and pooled columns that are not parties (`Übrige`/`UEBRIGE`,
  1949 `Parteilose`, 1994 `Einzelbewerber`), which go to `other`.

## Outputs (`data/federal_elections/wahlkreis_level/final/`)

- **`federal_wkr_unharm_long.{csv,rds}`** — tidy long, one row per `election_year × Wahlkreis × stimme ×
  party`, with absolute vote **counts** + `vote_share` + turnout. The count-level source of truth
  (244,768 rows). Includes an explicit `party = "other"` residual row per Wahlkreis×stimme, so
  independents / small lists / Übrige are recoverable here (parties + `other` = `valid_votes` exactly).
- **`federal_wkr_unharm.{csv,rds}`** — wide, GERDA-style (residual/alias schema follows the sibling
  `ltw_wkr_unharm`): one row per `election_year × Wahlkreis × stimme`; party columns are vote **shares**
  of `valid_votes`, plus `other` (residual: independents / small lists / Übrige) and `cdu_csu` (Union
  alias). 11,340 rows. Uses `election_year` (as `ltw_wkr_unharm`; note `federal_cty_unharm` still uses
  `year`) and `state`/`state_name`.
- **`wkr_2021_to_2025_crosswalk.{csv,rds}`** — one row per 2025 Wahlkreis with `boundary_change`
  (`unchanged` / `redrawn` / `new`), a `renamed` flag, and its 2021 predecessor. **283 unchanged
  (2 of them renamed), 10 redrawn, 6 new.**
- **`federal_wkr_2021_on_2025.{csv,rds}`** — the 2021 result expressed on the 2025 boundaries (the
  official Bundeswahlleiterin recomputation), GERDA-style shares, so "previous-election district
  strength" is directly available for every 2025 Wahlkreis, including redrawn/new ones.

### Wide schema
`flag_no_valid_votes, flag_naive_turnout_above_1` · meta: `election_year` (integer), `election_date`,
`wkr_nr` (character, leading zeros), `wkr_name, state` (zero-padded "01".."16", matching
`federal_cty_unharm`/`ltw_wkr_unharm`), `state_name, stimme, eligible_voters, number_voters,
valid_votes, invalid_votes, turnout, elected_party` · sorted party-share columns · `other` · `cdu_csu`.
`stimme ∈ {erststimme, zweitstimme}`; 1949, when voters had one vote, has one row per Wahlkreis with
`stimme = "einzelstimme"`. `elected_party` is the same on both rows of a Wahlkreis.

## Coverage

All 21 Bundestagswahlen, **1949-2025**, from the Bundeswahlleiterin's machine-readable kerg files.

| Elections | Wahlkreise | Notes |
|---|---|---|
| 1949, 1953 | 242 | 1949: one vote (`einzelstimme`) |
| 1957, 1961 | 247 | Saarland from 1957 |
| 1965-1987 | 248 | |
| 1990-1998 | 328 | Berlin and the five eastern Länder from 1990 |
| 2002-2025 | 299 | |

Before 1990 there are no Berlin Wahlkreise: West Berlin's members were chosen by its Abgeordnetenhaus.
`wkr_nr` follows each election's own numbering, which was renumbered in 1965, 1976, 1980 and 2002 and in
part in 1987, 1990, 1994 and 1998, so the same number names different areas over time.

Conventions:
- `cdu_csu` is an ALIAS (= `cdu` + `csu`); do **not** add it when summing party columns.
- **Structural absence is `NA`, not 0** (matching `federal_cty_unharm` / `ltw_wkr_unharm`): a party that
  did not contest a given election reads `NA` that whole year (e.g. `afd` in 2002-2009, `bsw` before
  2025), *not* a real 0% — so panel / first-difference designs are not corrupted by structural zeros. A
  party that ran but scored zero in a specific Wahlkreis keeps a real 0 (e.g. `csu` outside Bavaria).
  Named party shares + `other` still sum to 1.0 (`rowSums(..., na.rm = TRUE)`).
- Party columns are per label, through `_normalise_party.R`: letter-spaced labels of 1976-1987 ("S P D",
  "K P D") join their party; `B90/Gr` (1990) joins `gruene`, as in the municipality and county files;
  `deutsche_union` (1980) is not `du` (Die Urbane, 2017-2021); `kpd` holds whatever stood as KPD
  (different organisations in 1949-1953, 1976, 1983 and 1990-1994). In 1957 the Saarland's `csu` votes are
  the Christliche Volkspartei des Saarlandes, which stood as CSU/CVP against the CDU Saar, so `cdu_csu`
  adds two competing lists there.
- **1949 independents.** The 1949 column `Parteilose` pools every independent candidate of a Wahlkreis and
  goes to `other`. It is the largest column in four Wahlkreise. Three elected an independent (002
  Flensburg, 168 Eßlingen, 180 Mannheim-Land: the three non-party seats of 1949) and have
  `elected_party = "independent"`; in 169 Göppingen it pooled several independents and the CDU candidate
  won. These four are pinned in `01_...R`, which stops if a pooled column is largest anywhere else.
  Sources: the Bundeswahlleiterin's "Ergebnisse früherer Bundestagswahlen" (June 2025, table 10: three
  Parteilose seats, one in Schleswig-Holstein and two in Baden-Württemberg) and the Bundestag's member
  data (MdB-Stammdaten, April 2026: non-party members for 002, 168 and 180, a CDU member for 169).

## Validation

- **Reconciliation**: for every one of the 21 elections and every column of the file (eligible voters,
  voters, invalid and valid votes, each party and pooled column, each Stimme), the Wahlkreise of a Land
  sum to the file's Land row and the Land rows sum to its Bund row, exactly. `01_...R` stops otherwise,
  so the outputs cannot be written. It also stops unless valid votes equal the sum of the party and
  pooled columns in every Wahlkreis and Stimme (all 21 elections), and, for 1949-1998, unless voters
  equal invalid + valid votes outside two pinned source rows (Wahlkreis 247 St. Wendel, Zweitstimmen,
  1980: +80, 1983: +1).
- National vote shares 2002-2025 reproduce the official published results (independently re-derived
  from the raw files). For 1949-1998 every cell was re-derived independently from the raw files
  (2026-12-04). The Wahlkreis winners match the Bundeswahlleiterin's direct seats ("Wahlkreissitze",
  table 10 of "Ergebnisse früherer Bundestagswahlen", June 2025) per party and Land in every election
  1949-2021. In 2025, 23 Wahlkreis winners got no seat under the 2023 electoral law (276 Wahlkreissitze);
  `elected_party` still names the winner there. Against the Bundestag's member data (MdB-Stammdaten),
  the party of the member elected in each Wahlkreis matches `elected_party` in 5,486 of 5,492
  Wahlkreis-years 1949-2021; the six others are winners who declined the seat (1976, 1980, 1983, 1990),
  left their party before taking it up (2017) or whose record lists only a later group (1957).
- `99_audit.R`: 41 checks (Wahlkreise per election, coverage of Berlin and the Saarland, unique key,
  shares sum to 1.0 in 11340/11340 rows, turnout range, every Direktmandat assigned, the 1949 pins,
  Direktmandate per party 1949-1998, voters = invalid + valid, structural-absence NA vs real 0, long
  parties+other == valid, wide shares = long counts / valid votes, crosswalk categories/tally,
  recomputed shares). All pass. **0 FAIL.**

## Known limitations

- **Unharmonized**: each election on its own Wahlkreis definition. Wahlkreise are redrawn and renumbered
  between elections and are **not comparable across time** without a crosswalk, and only the 2021→2025
  pair has one. Concretely: within-Wahlkreis panel / fixed-effects / event-study designs spanning multiple
  elections before 2021 are **out of scope** with this data. Cross-time harmonization of the full
  1949-2025 panel is not attempted (would need per-year Wahlkreis geometries). There is no flag for
  boundary changes before 2021: an official assessment needs the Bundeswahlgesetz annexes of each
  election.
- `wkr_name` is as published: capitals with AE/OE/UE in 1976-1987, and en dash, em dash or hyphen
  between place names depending on the year.
- **Independents (Einzelbewerber) are not individually attributable.** They (and Übrige / tiny lists)
  are folded into the `other` residual — recoverable as a count in the long file, but not as named
  candidates. This matters mainly for Erststimme, where a strong local independent (e.g. Hohmann in
  Fulda 2005, ~21.5%) shows up only as `other`, not by name.
- `boundary_change` labels are **name-continuity / electorate flags, not change-magnitude**: `unchanged`
  = identical 2021 electorate (possibly renamed, see the `renamed` flag); `redrawn` = same name, changed
  territory; `new` = no name and no electorate match to any 2021 Wahlkreis. `prior_2021_*` is a single
  best-match predecessor, **not** a weighted set of territorial predecessors — for mapping arbitrary
  2021 covariates (beyond the recomputed vote) onto 2025 boundaries, use a municipality crosswalk. The
  official recomputation (`federal_wkr_2021_on_2025`) already supplies the assigned previous-election
  *vote* directly for all 299.
- The recomputation file recomputes the **certified (post-Wiederholungswahl) 2021 result**, consistent
  with the `w-btw21` vintage used in the main dataset (verified identical for the 12 Berlin Wahlkreise);
  it carries no `number_voters`, so `federal_wkr_2021_on_2025` has no turnout column.
