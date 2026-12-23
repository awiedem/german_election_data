# Baden-Württemberg mayoral elections after 11.01.2026 (Komm.ONE result pages)

Bürgermeister- and Oberbürgermeisterwahlen from 18.01.2026 on, read from the
result pages that Komm.ONE publishes for the Gemeinden. Built 2026-12-22 by
`code/mayoral_elections/00_bw_2026_komm_one.py`.

## Why a new source

In 2026 Komm.ONE moved the results off the votemanager folders that
`00_bw_komm_one_scrape.py` reads (`wahlergebnisse.komm.one/lb/produktion/...`):
every 2026 folder there returns 404, and the Gemeinden's `termine.json` list no
2026 election. The 2026 pages sit at

    https://wahlergebnisse.komm.one/<2 + Regierungsbezirk digit>/produktion/
        <AGS without the leading 0>/<id>/<YYYYMMDD>/buergermeisterwahl_gemeinde/index.html

The id is chosen by the Gemeinde (0, 1, 2, 4, "01-2026", "stichwahl", ...) and
there is no index, so the pages were found by probing a list of Gemeinden and
dates, and the runoffs' first rounds 1 to 6 weeks before them. The pages used
are listed in `data/mayoral_elections/metadata/bw_2026_komm_one_pages.csv`
(tracked, no names).

## Files

| File | Tracked | Content |
|---|---|---|
| `bw_2026_komm_one_parsed.csv` | yes | candidate rows in the layout of `bw_komm_one_augmented.csv`, plus `result_status`; losing candidates' names blank |
| `bw_2026_komm_one_names_restricted.csv` | no (`.gitignore`) | the losing candidates' names, joined in 01b for the restricted twin only |
| `bw_2026_komm_one_manifest.csv` | yes | every fetched file with its URL and SHA-256 |
| `cache/` | no | the fetched pages, JSON and CSV files, written once and never overwritten |

## Checks (the parser stops or leaves a page out)

- Each page's Gemeinde table must add up: invalid + valid = voters, voters at
  most the electorate, candidate votes + write-in votes = valid votes.
- The Gemeinde row of the page's CSV (`Ergebnisse_gruppiert_Wahlgebiet.csv` or
  `wahlergebnis-gebietsebenen.csv`) must give the same four counts, every
  candidate's votes in a column of its own, and the rest as write-in votes.
  Sixteen pages have no CSV row with counts; they enter on the page's own sums
  (the parser prints them).
- Only pages headed "Amtliches Endergebnis" or "vorläufiges Endergebnis" (all
  districts in) enter; interim counts ("Zwischenstand", "vorläufig") are left
  out.
- Rounds are typed by date order within a Gemeinde: a page 1 to 6 weeks after
  another is the runoff. The headings cannot tell: first-round pages carry a
  "Teilnehmende an der Stichwahl" block, one runoff page has no word
  "Stichwahl", and Krautheim heads its first round "Bürgermeisterstichwahl".
- A cycle enters only with its decisive round (a runoff, or a first round
  whose leader has more than half of the valid votes). Three first rounds
  without a majority whose runoff is not on the host yet stay out.
- Write-in persons ("Sonstige", "Sonstiger Bewerber", "Wählerbenannte
  Personen", named or not) count in the valid votes but get no candidate row.
  A page on which a write-in person leads would stop for review (none does).
- The office (Bürgermeister or Oberbürgermeister) comes from the Gemeinde's
  row in `bw_parsed.csv` (StaLA report).

## Licence

The result pages carry no usage clause; they link the Gemeinde's Impressum.
They are the Gemeinden's official publication of the results.
