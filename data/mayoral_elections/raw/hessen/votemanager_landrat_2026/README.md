# Hessen 2026: Landratswahl Schwalm-Eder-Kreis

Added 2026-12-22. First round 08.11.2026 (no absolute majority), Stichwahl
29.11.2026. Both rounds post-date the HSL workbook (Stand 17.07.2026) and its
web table (Stand 09.10.2026), so they come from the Kreis's own ekom21
votemanager (Kassel host), the source the HSL itself names for results it does
not hold (`../email_HSL_2026-10-27.txt`).

`code/mayoral_elections/00_he_2026_landrat.py` caches the responses in
`cache/` and writes

- `he_2026_landrat_manifest.csv`: URL, SHA-256, size and retrieval time of
  each cached file (retrieved 2026-12-22);
- `he_2026_landrat_parsed.csv`: one row per candidate and round.

| file | URL | SHA-256 |
|---|---|---|
| `cache/termin.json` | https://votemanager-ks.ekom21cdn.de/2026-11-08/06634000/daten/api/termin.json | `191d3b720873713801abc2b94523f2e8bfcf806b3cc60c3276367d91bd988b04` |
| `cache/06634000_2026-11-08_hauptwahl_ergebnis.json` | https://votemanager-ks.ekom21cdn.de/2026-11-08/06634000/daten/api/wahl_563/ergebnis_ebene_-586_id_669_0.json | `b14c510854199fef1435ec54512f8577e15af4fdee8c81b53f1415e92865f722` |
| `cache/06634000_2026-11-29_stichwahl_ergebnis.json` | https://votemanager-ks.ekom21cdn.de/2026-11-08/06634000/daten/api/wahl_572/ergebnis_ebene_-670_id_753_0.json | `084652bc372b6e022c61a3c3b1abf76f3250147e9614b809382326096045e7c2` |

Both rounds report "Alle Schnellmeldungen eingegangen! | 319 von 319
Ergebnissen" (timestamps 27.11.2026 and 04.12.2026). The script stops unless
reporting is complete, candidate votes add up to valid votes, voters equal
valid plus invalid votes and the runoff has two candidates. Python's
certificate store cannot complete this host's chain, so the script falls back
to curl; with the cache in place run it with `--offline`.

Names: the portal names every candidate in every round. GERDA names the
elected Landrat only; the three losing candidates are named in the restricted
twin only (Vincent, 2026-12-22; `code/shared/restricted_losers_2026.R`). So
`cache/` and `he_2026_landrat_parsed.csv` are gitignored, and `he_landrat_2026.R`
writes the tracked copy `he_2026_landrat_public.rds` (the parsed rows with the
elected person named only, each person keyed by first-round rank), which a
clone without the raw files builds from. The fourth
Wahlvorschlag is labelled with its candidate's own name and becomes
`Einzelbewerbung`, the HSL workbook's label for such lists. The portal prints
no birth year, profession or gender.

Licence: the JSON files carry no usage clause (the portal's HTML front page
is a redirect stub and was not searched further). The rounds are the Kreis's
official result publication.
