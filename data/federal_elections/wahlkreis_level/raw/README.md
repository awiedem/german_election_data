# Bundestagswahlen — Wahlkreis (constituency) level — RAW

Federal election (Bundestagswahl) results broken down by **Wahlkreis** (the single-member
constituencies: 299 since 2002, 242–328 before) — a new geographic level for the federal tree, parallel to the existing
`municipality_level/` and `county_level/` splits, and analogous to
`data/state_elections/raw/Landtagswahlen_Wahlkreis/` for the state pipeline.

Raw files are stored **verbatim** as published; cleaning/standardisation happens in
`code/federal_elections_wahlkreis/`.

## Source

All files are official open data from **Die Bundeswahlleiterin** (Wiesbaden), under
*Datenlizenz Deutschland – Namensnennung – Version 2.0* (https://www.govdata.de/dl-de/by-2-0).
Downloaded by `code/federal_elections_wahlkreis/00_download_raw.R` (each URL documented there).

Two result-file formats appear:

- **`kerg2.csv`** — flat/long form (one row per `Gebiet × Gruppe × Stimme`, absolute + relative
  values + previous-period columns). Published for **2017, 2021, 2025**. Preferred by the parser.
- **`kerg.csv`** — classic wide form (multi-row header; party columns grouped by
  Erststimmen/Zweitstimmen × Endgültig/Vorperiode). Published for **1949–2025**. The 1949–1998
  files come from `btw_kerg.zip` (see below) and differ from the later ones: Windows-1252 text,
  the Land as a two-letter code (1949–1994) or as the number of the file's own Land row (1998),
  Land rows 901–916 and a Bund row 999, and only one vote in 1949.

Each file reports results for every Wahlkreis, every Land and the Bund (kerg2: `Gebietsart`
Wahlkreis, Land 1–16, Bund 99; classic files: Wahlkreis rows, Land rows 901–916, Bund row 999).
Wahlkreise run 1–242 in 1949 and 1953, 1–247 in 1957 and 1961, 1–248 in 1965–1987, 1–328 in
1990–1998 and 1–299 since 2002. From 1953 every file has Erststimmen and Zweitstimmen (kerg2:
`Stimme` 1 and 2); 1949 had one vote. Only the 2025 files have a `Gewählt` column (the party of the
elected constituency member, "–" for the 23 Wahlkreis winners who got no seat under the 2023 electoral
law); the pipeline takes the party with the most first votes in every year.

## Files on disk

| Folder | File | Election | Format |
|---|---|---|---|
| `BTW49/` … `BTW98/` | `btw49_kerg.csv` … `btw98_kerg.csv` | 1949, 1953, 1957, 1961, 1965, 1969, 1972, 1976, 1980, 1983, 1987, 1990, 1994, 1998 | classic (from `btw_kerg.zip`) |
| `BTW02/` | `btw02_kerg.csv` | 2002 | classic |
| `BTW05/` | `btw05_kerg.csv` | 2005 | classic |
| `BTW09/` | `btw09_kerg.csv` | 2009 | classic |
| `BTW13/` | `btw13_kerg.csv` | 2013 | classic |
| `BTW17/` | `btw17_kerg.csv`, `btw17_kerg2.csv` | 2017 | classic + flat |
| `BTW21/` | `w-btw21_kerg.csv`, `w-btw21_kerg2.csv` | 2021 | classic + flat (incl. 2024 Berlin repeat-election correction) |
| `BTW25/` | `btw25_kerg.csv`, `btw25_kerg2.csv` | 2025 | classic + flat |

### 2025 reference tables (in `BTW25/`)

- `btw25_wahlkreisnamen_utf8.csv` — the 299 constituency numbers and names (2025 definition).
- `btw25_parteien.csv` — party group numbers and full/short designations.
- `btw25_wkr_gemeinden_20241130_utf8.csv` — constituency ↔ municipality assignment (2025).
- `btwkr25_umrechnung_btw21.csv` — **official recomputation of the 2021 result onto 2025 constituency
  boundaries**. This is the basis for the 2021→2025 Wahlkreis crosswalk (unchanged/redrawn/new), so no
  geometry guess-work is needed.

## Notes

- 2021 uses the **`w-` (Wiederholungswahl-corrected)** files, which fold in the February 2024 partial
  repeat election in Berlin — the definitive 2021 figures.
- In the kerg2 files, independents (`Gruppenart = "Einzelbewerber/Wählergruppe"`) are named per
  Wahlkreis; the Land and Bund rows report their sum as one group. `01_federal_wkr_unharm.R` checks every
  file, every group and every Stimme: the Wahlkreise of a Land add up to the Land row, and the Land rows
  add up to the Bund row.
- Coverage of `federal_wkr_unharm` is **1949–2025** (21 elections). The 1949–1998 files are the members
  of `btw_kerg.zip` ("Endgültige Ergebnisse nach Wahlkreisen aller Bundestagswahlen",
  https://www.bundeswahlleiterin.de/dam/jcr/ce2d2b6a-f211-4355-8eea-355c98cd4e47/btw_kerg.zip, 2,035,332
  bytes, last modified 14 March 2025, SHA-256 `02e7077f…7512`), downloaded on 2026-12-04, renamed to the
  `BTW{yy}/btw{yy}_kerg.csv` scheme and otherwise unchanged. `00_download_raw.R` pins the SHA-256 of the
  zip and of each of the 14 files and checks the stored files on every run. The zip itself is not stored:
  its 2002–2025 members duplicate the files above. `BTW80/` and `BTW83/` were first downloaded one by one for the
  first-vote check (`code/checks/check_federal_first_votes.R`) and are byte-identical to the zip members.
- Before 1990 the files have no Berlin Wahlkreise: West Berlin's members of the Bundestag were chosen by
  its Abgeordnetenhaus, not elected directly. The Saarland is included from 1957. The "Bundesgebiet ohne
  Berlin" rows of 1949–1987 therefore exclude Berlin.
- Known source quirks, kept as published: in Wahlkreis 247 (St. Wendel) the 1980 and 1983 Zweitstimmen
  voters exceed invalid + valid votes by 80 and 1; one separator row of the 1972 file holds two zeros and
  no Gebiet number.
