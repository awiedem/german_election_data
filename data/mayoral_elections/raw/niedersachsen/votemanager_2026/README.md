# Niedersachsen Direktwahlen 2026: runoffs of 27.09.2026 and Gifhorn 2025

Added 2026-12-22. Read by `code/mayoral_elections/ni_2026.R`, which the
Niedersachsen blocks of `01_mayoral_unharm.R` and `01b_mayoral_candidates.R`
source. Only Landrat and Oberbürgermeister elections are taken.

## First rounds of 13.09.2026: the LSN report

`../Direktwahlen in Niedersachsen 2006-2025/DW2026/`, from the Landesamt für
Statistik Niedersachsen (LSN), retrieved 2026-12-21:

| file | URL | SHA-256 |
|---|---|---|
| `DW_Einzel.pdf` | https://wahlen.statistik.niedersachsen.de/KW2026/reports/DW/DW_Einzel.pdf | `e72e00025f4e38584ad8cbff9c788ac061f50aa7cc160e9cb67ed9c18c14ac71` |
| `DW_Uebersicht.pdf` | https://wahlen.statistik.niedersachsen.de/KW2026/reports/DW/DW_Uebersicht.pdf | `0952f0857130821649cd650bf132c9bdfc5148689920cf0f836a57c3e604433b` |

`DW_Einzel.pdf` was created on 16.09.2026 and holds the first round of every
Direktwahl of 13.09.2026. Like the earlier editions it prints the runoff only as
"Stichwahl zwischen ...", without results. Its pages are printed portrait on a
landscape media box, so `pdftools::pdf_text()` cuts every candidate after the
seventh; `ni_2026.R` reads it with the poppler command `pdftotext -layout`
(both give identical rows on the pages that `pdf_text` reads whole). The 347
Bürgermeister and Samtgemeindebürgermeister elections in the same report are
left out: their 94 runoffs are published only by the Gemeinden.

## Runoffs of 27.09.2026 and Gifhorn 26.10.2025: the Kreis and city portals

`00_ni_2026_runoffs.py` fetches the result pages listed in
`../../../metadata/ni_2026_votemanager_pages.csv` into `cache/` and writes

- `ni_2026_portal_manifest.csv`: every cached file with its URL, SHA-256, size
  and retrieval time;
- `ni_2026_portal_parsed.csv`: one row per candidate and round.

Sources: 28 votemanager result pages (`<base>/daten/api/termin.json`, then
`wahl_<id>/ergebnis_<gebiet>_<stimmentyp>.json`), the Landkreis Uelzen's own
result page (HTML) and, for the Region Hannover, Band 2 of the Region's
Wahlbericht (official result; gitignored, 7.7 MB, SHA-256 in the manifest).
The Region Hannover report prints the runoff in percent only (SPD 69.4 %,
CDU 30.6 %, turnout 42.1 %), so that runoff has shares and no vote counts.

Gifhorn: the Landrat election of 26.10.2025 (votemanager, final) was missing
from the LSN's 2025 edition and from GERDA.

The script stops unless every round is fully reported, its candidate votes add
up to its valid votes, voters equal valid plus invalid votes, every runoff has
two candidates, and each page's title names the expected election and round.
It also requires all four totals of each counted round and checks that the
Region Hannover report ties each pinned share to its party. Run
`python3 -P code/mayoral_elections/00_ni_2026_runoffs.py` (add `--offline` to
parse the cache only; the Region Hannover report is gitignored, so offline in a
fresh clone its pinned shares are used without re-checking the report).

## Rebuilding

- With the raw files in place (`DW2026/DW_Einzel.pdf`, `ni_2026_portal_parsed.csv`),
  01 and 01b read them and write two tracked copies of the 2026 rows:
  `ni_2026_unharm_public.rds` (election rows, no names) and
  `ni_2026_candidates_public.rds` (candidate rows; only the elected persons are
  named; an opaque person key pairs the rounds). Without the raw files, as in
  a fresh clone, 01 and 01b build the 2026 rows from these copies, and the
  public files come out the same.
- `DW_Einzel.pdf`, `ni_2026_portal_parsed.csv` and `cache/` name every
  candidate and are gitignored (see Names). The Python script is needed only to
  re-parse the portals (Python 3.11+ for `-P`, pdfplumber, curl). 01 and 01b
  read the PDF with poppler's `pdftotext` and stop without it.
- 01 and 01b stop unless the 13.09.2026 rows are exactly the 15 OB and 33
  Landrat elections pinned in `ni_2026.R` (checked against the page headings),
  and if another Niedersachsen source already holds rounds of these elections.

## Names and licence

Niedersachsen publishes every candidate's name, birth year and profession
(earlier editions, GERDA's NI rows), and so do these sources. GERDA publishes
the 2026 elected persons' names only; losing candidates are named in the
restricted twin only (Vincent, 2026-12-22; `code/shared/restricted_losers_2026.R`).
The raw files that name them are gitignored: the LSN's `DW_Einzel.pdf` (it also
names the candidates of the 347 Bürgermeister elections), the portal cache and
the parsed portal table. Their URLs and SHA-256 are in the table above and in
the manifest. The runoff rows
take the name, party, birth year and profession of the same person's first-round
row in the LSN report; they are matched by surname (one LSN surname differs by
one letter from the portal's spelling and keeps the LSN form).

Licence: a search of the text of both LSN reports, the Region Hannover report
and the Uelzen page found no usage or reproduction clause (searched for
Nachdruck, Vervielfältigung, Quellenangabe, Copyright, ©). All are official
result publications of the Wahlleitungen.
