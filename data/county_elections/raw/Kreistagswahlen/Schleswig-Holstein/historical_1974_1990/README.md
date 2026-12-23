# Schleswig-Holstein Kreiswahlen 1974–1990 per Gemeinde (transcribed volumes)

Tables transcribed from the printed result volumes of the Statistisches
Landesamt Schleswig-Holstein for the GERDA team (pull request 16, December
2026), from the same volumes as the council seats in
`data/municipal_elections/raw/schleswig_holstein/historical_1974_1990/` (see
the README there for sources and terms). Added to GERDA on 22 December 2026.

## Files

- `sh_kreiswahl_1974_1982.csv`, `sh_kreiswahl_1986_1990.csv`: the Kreiswahl
  result in each kreisangehörige Gemeinde (votes, voters, invalid votes).
  These are the votes the volumes print next to the council seats inside a
  Kreis. They are Kreiswahl votes and are published only in
  `county_elec_unharm`, never as council votes.
- `evidence/sh_kreis_totals_printed.csv` (1974–1982) and
  `evidence/sh_kreis_totals_1986_1990_printed.txt` (1986, 1990): the Kreis
  totals the volumes print, read by `code/checks/check_historical_councils.R`.
  In the 1990 volume SPD comes before CDU.

## Where the rows go

`code/municipality_elections/historical_councils_1969_1990.R` writes one row
per kreisangehörige Gemeinde and election to `county_elec_unharm`, plus the
council results of the four kreisfreie Städte from the council table, the same
layout as SH from 1998. The harmonized files take every election from 1990
on, so they hold 1990 (1,105 rows in `county_elec_harm_21_muni`, 15 in
`county_elec_harm_21_cty`); 1974–1986 are not in them.

## Caveats

- Kiel 1986, CDU: the Kreis page prints 40,368, table 3 prints 40,388. Only
  40,388 adds up to Kiel's valid votes; the table keeps it.
- Names of the Gemeinden are partly in capitals without umlauts, as printed.

## Checks

Redone in December 2026 in `code/checks/check_historical_councils.R`:

- Row sums: party votes add up to the valid votes, and valid plus invalid
  votes to the voters, in all 5,670 Gemeinde rows.
- The Gemeinden of each Kreis add up to the printed Kreis totals: 906 values
  in 1974–1982 and 180 in 1986/1990, all equal except Kiel CDU 1986 (above).
- The published rows of `county_elec_unharm` reproduce the tables.
- Statewide shares of all rows (Kreiswahlen plus the four Ratsversammlungen)
  equal the Land results published on Wikipedia ("Kommunalwahlen in
  Schleswig-Holstein") to one decimal:

  | Year | Turnout | CDU | SPD | FDP | Grüne |
  |---|---|---|---|---|---|
  | 1974 | 79.2 | 53.1 | 35.6 | 9.0 | – |
  | 1978 | 78.3 | 49.2 | 40.5 | 7.3 | – |
  | 1982 | 73.8 | 50.1 | 34.6 | 6.8 | 3.1 |
  | 1986 | 68.7 | 44.2 | 40.3 | 4.4 | 7.4 |
  | 1990 | 69.4 | 41.3 | 42.9 | 6.1 | 6.0 |

  For 1982 the page's overview table gives Grüne 3.9 % while its text gives
  3.1 % for Die Grünen and 0.9 % for the Grüne Liste; 3.1 is the Die Grünen
  figure.
- Per Gemeinde, the Kreiswahl shares correlate with the same-day or nearest
  Landtag result (r = 0.42–0.88 by party and year).
- Scan reading: 25 Kreiswahl cells per volume, and the three Kreiswahl rows
  with a `flag_check` note in 1990, were read at 600 DPI. All equal the
  table.
