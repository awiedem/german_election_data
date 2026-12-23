# Rheinland-Pfalz Kommunalwahl of 9 June 2024: mirror of the results app

Source: the results app of the Landeswahlleiter Rheinland-Pfalz,
https://rlp-kw24.wahlen.23degrees.eu/ (built by 23 degrees GmbH; linked from
https://www.wahlen.rlp.de/kommunalwahlen/ergebnisse-1). Mirrored on 21 December
2026, 22:30–23:00 UTC, by `code/municipality_elections/00_rlp_kw2024_download.py`:
4,730 requests, all HTTP 200. `_manifest.csv` lists every file with its URL,
size, SHA-256 and retrieval time. A second, independent download the same
evening gave byte-identical copies of all 4,594 result files it fetched.

Only this README and `_manifest.csv` are tracked. `assets/` is gitignored
because the Ortsbürgermeister files name the candidates and some local list
names name a person. To rebuild it, run the download script into a new folder.

## Terms of use

Neither the app nor www.wahlen.rlp.de publishes terms of use, a licence or a
citation requirement (checked on 22 December 2026: the Impressum names the
Landeswahlleiter, Bad Ems, at the Statistisches Landesamt; the site's privacy
statement mentions "Nutzungsbedingungen" that it does not link). GERDA cites the
Landeswahlleiter Rheinland-Pfalz as the source.

## Layout

- `assets/wahlen-vec-tree.json`: the units. geoId = region (1) + Kreis (2) +
  Verbandsgemeinde (2) + Gemeinde (3) + "00". AGS = "07" + Kreis + Gemeinde (the
  VG digits are not part of the AGS). The tree files the 12 kreisfreie Städte as
  `LK` nodes named "…, Kreisfreie Stadt".
- `assets/parties.json`: the global list table. Ids 28–33 and 73–76 are
  Wählergruppe slots, 42–46 and 68–72 Einzelbewerber slots, 56 and 78
  gemeinsame Wahlvorschläge; a local list's id is `<slot>_<electionId>` and its
  name sits in the election file's own `parties`.
- `assets/json/wahlen/<electionType>/<geoId>.json`: one file per election.
  Used by GERDA: `GD_GEMEINDERATSWAHL` (2,260), `VF_VERBANDSFREIEGEMEINDERATSWAHL`
  (29), `KS_STADTRATSWAHL` (12), `LK_KREISTAGSWAHL` (24, results for every unit
  of the Kreis), `GD_ORTSBUERGERMEISTERWAHL` (2,260). Not used:
  `VG_BUERGERMEISTERWAHL`, `LK_LANDRATSWAHL` (hauptamtliche offices come from the
  StaLA Direktwahlen workbooks), the Verbandsgemeinderäte, the Bezirkstag Pfalz
  and the Ortsbeiräte. The app's 8 VG-Bürgermeister and 4 Landrat rounds of
  June 2024 have full counts; the workbook has shares only. Its winner shares
  agree with the app's to within 0.05 points (rounding). Its turnout does too,
  except in three first rounds: VG Betzdorf, 07013209 (app 0.41 points
  higher), VG Hermeskeil, 07023501 (0.45 lower) and Landkreis Mayen-Koblenz
  (0.22 lower). Not investigated.
- Councils: `votes.total` = eligible voters, `votes.count` = voters,
  `papers.valid/invalid.count` = valid/invalid ballots, `votes.valid.count` =
  individual votes (Kumulieren/Panaschieren). Per list: `absolute` = individual
  votes, `weighted` = gewichtete Stimmen (they add up to the valid ballots),
  `seats`; `*Last` / `*_last` = the 2019 result of the same unit.
- Ortsbürgermeister: one result per round (`round` 1 on 9 June, 2 on 23 June).
  A single candidate is a Ja/Nein ballot: `absolute` = Ja votes, valid votes =
  Ja + Nein. In the first round of a runoff cycle the app flags the eventual
  winner `winner` and the runoff loser `isRunoff`.

## Parsed, tracked tables

`code/municipality_elections/00_rlp_kw2024_parse.py` writes the name-free
tables the R stages read (so a clone without `assets/` rebuilds the same data):
`../kw2024_gemeinderat_parsed.csv`,
`data/county_elections/raw/Kreistagswahlen/Rheinland-Pfalz/rlp_kw2024_kreistag_parsed.csv`
and `data/mayoral_elections/raw/rlp/rlp_kw2024_ortsbuergermeister_public.csv`,
plus the gitignored `data/mayoral_elections/raw/rlp/kw2024_ortsbuergermeister_restricted.csv`
(names and printed list labels by `pair_key`). The parser stops if a vote
total, a seat total, a Kreis sum or a derived winner disagrees with the app.

## What the app holds, and its known problems

- Gemeinderäte: 714 results (3 marked preliminary; the app was never updated),
  1,544 Gemeinden that voted by Mehrheitswahl (no counts at all), 2 Gemeinden
  with admitted lists but no result. The app's 2019 figures equal the StaLA's
  2019 series in 690 of 692 units; Lampaden differs, and Mudersbach has no
  StaLA 2019 row.
- Kreistage: the Gemeinde rows add up exactly to the Kreis totals (postal
  votes are booked on the Gemeinden). Against the printed final result
  (`Rheinland-Pfalz_2024_Ergebnisse_Kreisebene.pdf` in the county raw folder)
  valid ballots, every list's votes, weighted votes and all 1,672 seats agree;
  eligible voters differ in Alzey-Worms (−162), Bad Dürkheim (−43) and Kusel
  (−71), voters and invalid ballots in Bad Dürkheim (−26). The app updated
  Alzey-Worms and Bad Dürkheim after the report was printed. Donnersbergkreis
  is marked preliminary in the app but equals the printed final result.
- Eligible voters that cannot be right (eligible = voters in small Gemeinden,
  twice the electorate in VG Dierdorf) are withheld in GERDA; list and
  evidence in `data/municipal_elections/metadata/rlp_2024_withheld_counts.csv`.
- Ortsbürgermeister: 1,715 Gemeinden with a result (1,749 rounds, 34 runoffs),
  532 without a candidate (the council elects), 13 with candidates but no
  result. Ten first rounds without a majority lack their runoff, and 23 single
  candidates were rejected; both seat nobody in GERDA. Nine elections (16 rounds)
  are marked preliminary. Trimport: the app flags the candidate with 27.6 % as elected;
  the notice of the result (Bitburger Landbote 25/2024) and the app's votes give
  the other candidate 72.4 % (pinned in the parser). Belgweiler and
  Bergenhausen show 5 votes and no Wahlvorschlag; GERDA leaves them out. In 28
  Gemeinden the single candidate's list is printed as "Ja".
