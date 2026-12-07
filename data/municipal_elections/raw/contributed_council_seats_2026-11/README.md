# Contributed council-seat files (November 2026)

A collection of statistical-office files with the number of council seats per
Gemeinde, sent to GERDA on 2026-11-21 by a private contributor, with a list of
sources (`Gemeinderatssitze/Quellen der Gemeinderatssitze.pdf`). Unpacked
unchanged from `Gemeinderatssitze.zip` (SHA-256
`044b2cf708c258a1ba935cbae5b80ce0ea5054f0fb306299cd5a66dc822ef32b`).

**Not tracked in git** (see `.gitignore` here): the contributor plans a paper
with these data, and publishing the files themselves was not agreed.
Only this README is tracked. The council sizes derived from them are in
`data/municipal_elections/processed/council_seats_total*.csv`.

Read by `code/municipality_elections/00_council_seats_total.py` (parsers in
`code/municipality_elections/council_seats/`). Without this folder that script
stops, and the tracked processed CSV is the copy the pipeline uses.

## Contents

| Land | Files | Years | Source (per the contributor's list) | Used for `seats_total` |
|---|---|---|---|---|
| Baden-Württemberg | `Gemeindeergebnisse_GW_2014.xlsx`, `Sitze_2019.csv`, `Sitze_2024.csv` | 2014, 2019, 2024 | StaLA BW (2014 by e-mail), GENESIS 14431-0004 | validation only; GERDA's raw files hold the same totals |
| Bayern | `14431-005r_alle_stichtage.csv` | 1978–2026 | LfStat, GENESIS-Online Bayern 14431-005r | 1990–2020 (GERDA has no Bayern council rows for 1978/1984); 2026 equals GERDA's own file |
| Brandenburg | `DL_BB_GV2008.xlsx`, `DL_BB_GV2014.xlsx`, `DL_BB_GV2019.xlsx`, `DL_BB_GVW2024.xlsx` | 2008–2024 | AfS Berlin-Brandenburg | byte-identical to GERDA's `raw/brandenburg/Originals/` |
| Hessen | `Gemeindewahl_2016.xlsx`, `Sitze_2011_2016.pdf`, `Sitze_Stimmen_2021.csv` | 2011, 2016, 2021 | HSL, B VII 3-2 | validation only |
| Mecklenburg-Vorpommern | `MV Mandate 2014.xlsx`, `MV Mandate 2019.xlsx` | 2014, 2019 | Statistisches Amt M-V | 2019 (2014 is byte-identical to GERDA's file) |
| Niedersachsen | `BVII_3_4_2006.pdf`, `B_VII_3.4-2011.pdf`, `Kommunalwahlen-Niedersachsen-BVII3.45j-2016-Korr-130524-1.pdf`, Gesamtübersicht 2021 xlsx | 2006, 2011, 2016, 2021 | LSN, B VII 3.4 | Samtgemeinderäte and Gemeinden missing from GERDA's files; 2021 has Kreis sums only |
| Nordrhein-Westfalen | `14431-02i_nrw.csv` | 1999–2025 | IT.NRW Landesdatenbank 14431-02i | kreisfreie Städte 1999–2020 |
| Rheinland-Pfalz | `Stadt-und_Gemeinderäte_Ratssitze_2014_2019.xlsx`, two Wahlband PDFs | 2009–2019 | StaLA RP (by e-mail) | validation only; the PDFs are byte-identical to GERDA's `raw/rlp/Originals/` |
| Saarland | `Sitze_2014.pdf`, `Sitze_2019.pdf` | 2014, 2019 | Statistisches Amt Saarland, Einzelschriften | 2014 (preliminary results) |
| Sachsen | `Sitze_2004.pdf`, `Sitze_2009.pdf`, `Sitze_2014.xls`, `Sitze_2014_2019.xlsx` | 2004–2019 | StaLA Sachsen B VII 3-1 (preliminary), and by e-mail | 2004, 2009, 2014 (preliminary); the compiled 2014/2019 table is not used |
| Sachsen-Anhalt | `Gemeinderat_Stimmen_Sitze_1994_2019.xlsx`, `gw09dat1(1).csv`, `gw10dat1.csv`, `gw14dat1.csv`, `gw19dat1.csv`, `gw19dat2.csv`, `gw24_endg_20250910.csv`, `Datensatzbeschreibung_GR_2009.pdf` | 1994–2024 | StaLA / Landeswahlleitung | 2024; the workbook is byte-identical to GERDA's, and so are `gw09dat1(1).csv`, `gw10dat1.csv` and `gw14dat1.csv` to GERDA's copies in `raw/sachsen_anhalt/landeswahlleitung_gemeinderat/` (downloaded 2026-12-01) |
| Schleswig-Holstein | `Endgültige_Ergebnisse_Gemeindewahlen_SH_2018.xlsx`, `e_Gemeindewahlen_Sitzverteilung_nach_Geschlecht_KMWSH-2023.xlsx` | 2018, 2023 | Statistikamt Nord (by e-mail) | 2023 (2018 is byte-identical to GERDA's) |
| Thüringen | `Gemeinderatswahl YYYY in Thüringen.xls` (HTML exports, 1994–2019), `GWInfoG2024.xlsx`, `KG90Kreise_Gemeinden.xlsx` | 1990–2024 | TLS, wahlen.thueringen.de | 60 Gemeinde-elections where GERDA's prepared copy lost the count; 1990 not used (GDR-era codes, no GERDA council rows) |

Per-source decisions, checks and disagreements:
`data/municipal_elections/metadata/council_seats_sources.csv` and
`data/municipal_elections/processed/council_seats_total_disagreements.csv`.
