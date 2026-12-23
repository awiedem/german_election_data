# Baden-Württemberg Kreistagswahl 1984 (transcribed volume)

Table transcribed from the printed result volume of the Statistisches
Landesamt Baden-Württemberg for the GERDA team (pull request 16, December
2026), with Apple's text recognition and cells read by hand. Added to GERDA on
22 December 2026.

## Source

Statistisches Landesamt Baden-Württemberg, Kommunalwahlen 1984 (Band 350,
Heft 2), Table 4 "Ergebnisse der Wahlen der Kreisräte 1984 nach Landkreisen",
printed in both parts and read in Teil A (PDF pp. 294–327). Election day
28 October 1984.
Scanned by the Statistische Bibliothek; download
`https://www.statistischebibliothek.de/mir/servlets/MCRFileNodeServlet/<derivate>/<file>`.

| Part | Item | Derivate | File | Bytes | SHA-256 |
|---|---|---|---|---|---|
| Teil A | BWHeft_mods_00045390 | BWHeft_derivate_00023820 | `350_02_A_2883_84001.pdf` | 18,256,906 | `cf36f2d5c0c7d095360cb599609a42faa602b284b7c1ca8d20dc5c3918f20765` |
| Teil B | BWHeft_mods_00045391 | BWHeft_derivate_00023821 | `350_02_B_2883_84002.pdf` | 14,699,421 | `f0d5e74a1700440865f1a7ae49fd89d6ef9f108dcd263969fed5b97ed10c1b43` |

Both hashes equal those recorded with the transcription. Usage: both parts
print "Nachdruck, auch im Auszug, nur mit Quellenangabe gestattet" (p. 2); no
consent to electronic distribution is required.

## File

`bw_kreistag_1984.csv`: 360 rows. `unit_level` is `wahlkreis` (308), the 35
Landkreise, and the Regionen, Regierungsbezirke and the Land.

- Party votes are individual votes; `valid_votes` is their sum, as in the BW
  county rows from 1994 on. `equiv_*` are the gleichwertige Stimmen the volume
  prints for Landkreise and above.
- Wahlkreis rows print no population, eligible voters, voters or invalid
  ballots. `seat_ags` links a Wahlkreis to the town it is named after (266 of
  308).
- The Landkreis rows carry no name in the volume; the pipeline takes the names
  of the same codes from the BW county rows of 1994 (the 35 Landkreise have
  kept their codes since 1973).

## Where the rows go

`code/municipality_elections/historical_councils_1969_1990.R` writes the 35
Landkreis rows to `county_elec_unharm` (code `08` + Kreis + `000`),
`invalid_votes` = invalid ballots. The build checks that the Wahlkreise add up
to their Landkreis in every party and in seats. 1984 is not in the harmonized
files.

## Checks

Redone in December 2026 in `code/checks/check_historical_councils.R`:

- Row sums: party votes add up to the valid votes and party seats to the
  seats in every row.
- The Wahlkreise add up to their Landkreis in valid votes, every party and
  seats (in the build). The 35 Landkreise add up to the Land row in electorate,
  voters, invalid ballots, valid votes, every party, seats and Ausgleichssitze
  (Land: 23,642,972 votes, 2,298 seats). The Regionen and Regierungsbezirke are
  not checked.
- The 35 published rows of `county_elec_unharm` reproduce the table.
- Scan reading: 130 random cells and three complete Landkreis rows
  (Böblingen, Göppingen, Schwäbisch Hall; 96 cells with Ausgleichssitze and
  gleichwertige Stimmen) were read at 600 DPI on Teil A. All equal the table;
  the PDF's text layer has digit errors (Wahlkreis Leonberg CDU), so it cannot
  replace the images.
- Empty party cells are empty in print too: Landkreis Heidenheim has no CDU
  figure (its largest entry is a joint list), and Schwäbisch Hall and the
  Heilbronn rows have no FDP figure but a joint list.
