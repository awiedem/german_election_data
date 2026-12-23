# Nordrhein-Westfalen council elections 1969–1989 (transcribed volumes)

Tables transcribed from the printed result volumes of the Landesamt für
Datenverarbeitung und Statistik Nordrhein-Westfalen for the GERDA team
(pull request 16, December 2026), with Apple's text recognition and checks by
hand. Added to GERDA on 22 December 2026.

## Sources

Result volumes of the Landesamt für Datenverarbeitung und Statistik
Nordrhein-Westfalen ("Kommunalwahlen", Gemeinde and Kreis results), scanned by
the Statistische Bibliothek. Download:
`https://www.statistischebibliothek.de/mir/servlets/MCRFileNodeServlet/<derivate>/<file>`;
item page `https://www.statistischebibliothek.de/mir/receive/<item>`.

| Year | Item | Derivate | File | Bytes | SHA-256 |
|---|---|---|---|---|---|
| 1969 | NWHeft_mods_00019889 | NWHeft_derivate_00018720 | `B869 196951_A.pdf` | 247,545,548 | `4a8113a40f2024fc4b8e6a05f1f86483cfdb0ec2974c2135f7f6131613900fe7` |
| 1975 | NWHeft_mods_00019894 | NWHeft_derivate_00018726 | `B869 197551_A.pdf` | 39,959,375 | `e30fad4cbd39b9188db4c923b771ff18003cbe50c0a5262515424e0eef161461` |
| 1979 | NWHeft_mods_00019898 | NWHeft_derivate_00018732 | `B869 197951_Berichtigte Ausgabe_A.pdf` | 157,221,121 | `b0f51a4fc12af3bc88ccfcf11fae13932a44510765443f8dde94b2f6a1f01982` |
| 1984 | NWHeft_mods_00019903 | NWHeft_derivate_00018738 | `B869 198451_A.pdf` | 217,645,053 | `8f47edcaee24bbd60d4e1f7eec35960325968f41c26c4e69378a400ecce3eed4` |
| 1989 | NWHeft_mods_00019986 | NWHeft_derivate_00018884 | `B869 198951_A.pdf` | 121,845,164 | `c841e077f794050f2a05c95c4f7870608e18bfadbcbd21468451a363a437efd6` |

The 1979 file is the corrected edition ("Berichtigte Ausgabe"). The 1975 hash
equals the one recorded with the transcription; the others were not recorded
there. Two companion issues name the units that voted on other days in 1969
(see Caveats): "Kommunalwahl 1969, Vorläufige Ergebnisse" (NWHeft_derivate_00018718,
SHA-256 `385abd0bb8c5582adf5203f750168e1e612b9517090f0edbe836eba497c709de`) and
"Kommunalwahlen 1969, Endgültige Ergebnisse", Heft 3 (NWHeft_derivate_00018719,
SHA-256 `fb10ed22539da8798215e506fbf013854907147f7b70a79ecb282ef544f73960`).

Election days: 9 November 1969, 4 May 1975, 30 September 1979, 30 September
1984, 1 October 1989. The 1975 and 1979 volumes print no date; those two
dates are the Land's general election days.

Usage: every volume prints "Nachdruck, auch im Auszug, nur mit Quellenangabe
gestattet". None asks for consent to electronic distribution.

## Files

- `nrw_councils_1969_1989.csv`: one row per unit and election, 3,035 rows.
  `unit_level` is `kreisfreie Stadt`, `Kreis` or `kreisangehörige Gemeinde`.
  A Kreis row is the Kreistag election, a Gemeinde row the council election
  in that Gemeinde: two elections on the same day, never to be added up.
  Codes and names are those of the election year; 1969 is on the boundaries of
  1 January 1970.
- `nrw_crosswalk_1969_1975.csv`: the 1,274 units of 1969 onto the 393
  Gemeinden of 1975, weighted by the population of each transferred part as
  printed in the Statistische Berichte A I 2 (hj 1/69 to hj 2/75). The column
  `chain` shows the numbers behind every weight. Not read by the pipeline yet:
  it is there for the decision on harmonising the years before 1990.
- `evidence/nrw_printed_totals.csv`: the totals the volumes of 1984 and 1989
  print for the Land, the Regierungsbezirke, the Kreise together and the
  kreisfreie Städte together. Read by `code/checks/check_historical_councils.R`.

## Where the rows go

`code/municipality_elections/historical_councils_1969_1990.R` reads the table:

- `municipal_unharm`: the Gemeinde and kreisfreie Stadt rows (1,274 in 1969,
  then 393, 396, 396, 396).
- `county_elec_unharm`: the Kreis rows and the kreisfreie Städte (90 in 1969,
  54 later), the unit of NRW 2025. The volume gives no code for three Kreise of
  1969 (Düsseldorf-Mettmann, Rees, Iserlohn), whose Gemeinden carry two Kreis
  prefixes. Each gets the prefix most of its Gemeinden carry: 05132000,
  05138000, 05835000.

Neither goes into the harmonized files, which start in 1990.

## Caveats

- 1969: the volume prints no invalid votes. In Gemeinden of up to 3,000
  inhabitants each voter could mark up to three candidates (KWahlG §§ 47–54;
  Vorbemerkung of the volume, printed pp. 6 and 9), so `valid_votes` exceed
  `number_voters` there. The volume does not list these Gemeinden; their
  councils have 7 or 13 seats, and all 693 such rows show more votes than
  voters. One further row does too: Dingden (19 seats) prints 2,587 valid votes
  against 2,041 voters and 2,441 eligible. The scan shows these figures and the
  parties add up to them; the row is kept as printed.
- 1969 is not one election day. Because of the territorial reform, the
  Kreistage of Herford and Lüdenscheid and 34 Gemeinden voted on 23 March 1969,
  and eight Kreistage and 47 Gemeinden, Krefeld, Viersen and Witten among them,
  on 15 March 1970. The volume prints their results unmarked in the
  same tables, and GERDA gives them the general date (9 November 1969). The
  named units are listed in
  `data/municipal_elections/metadata/nrw_1969_other_election_days.csv`; the
  small Gemeinden are named in none of the three volumes. The companion issues
  list Viersen among the kreisfreie Städte, while the 1969 volume prints it as
  a Stadt of Kreis Kempen-Krefeld.
- Two 1969 codes in the population reports are misprints and were corrected
  (Rheda-Wiedenbrück 05742114, Wesel 05238114). Some 1969 codes were given to
  other Gemeinden in 1972 and 1973: do not join 1969 codes to later code lists
  by code alone.
- `flag_check` marks printed values kept although they look wrong: Wipperfürth
  1979 (electorate about 3,000 too low against the Kreis row and the
  neighbouring years), Schmallenberg 1975 and Bedburg-Hau 1979 (valid and
  invalid votes do not add up to the voters; Schmallenberg prints 14,160 valid
  votes against 13,331 voters, so `municipal_unharm` withholds its
  `number_voters` and `turnout`, see
  `data/municipal_elections/metadata/voter_count_corrections.csv`), Bad Lippspringe 1975 (parts of
  the electorate do not add up), Fölsen 1969 (CDU seats without CDU votes),
  Dülmen Kirchspiel 1969 (two Zentrum seats printed in the FDP column; the Amt
  row counts them as Zentrum), and four rows of 1984 whose seats follow the
  errata on p. 5 of that volume (Dahlem, Reichshof, Hille, Holzwickede).
  Wipperfürth's votes are probably incomplete too.
- The volume of 1975 prints no totals, so only the row checks apply to it.
- 1975: Monheim, Wesseling and Gladbeck had been merged into Düsseldorf, Köln
  and Bottrop on 1 January 1975 and voted with them; they were split off again
  in 1976.

## Checks

Redone in December 2026 in `code/checks/check_historical_councils.R`, which
stops on any failure:

- Row sums: party votes add up to the valid votes and party seats to
  `seats_total` in every row. Valid plus invalid votes equal the voters except
  in Schmallenberg 1975 and Bedburg-Hau 1979 (pinned).
- The printed totals of 1984 and 1989 (Land, Regierungsbezirke, Kreise and
  kreisfreie Städte together; 208 values) equal the sums of the rows.
- Kreis electorate against the Gemeinden inside: ratio 0.997–1.021 in all
  years (the Kreis row is the larger one from 1975).
- 1975 against the Landtag election of the same day: all 393 Gemeinden found;
  electorates agree except five pinned rows (Monheim, Wesseling and Gladbeck
  counted with their cities; Ladbergen and Saerbeck 2–7 % apart).
- The published rows of `municipal_unharm` and `county_elec_unharm` reproduce
  the table.
- Statewide shares of the Kreis and kreisfreie Stadt rows equal the published
  Land results (Wikipedia, "Ergebnisse der Kommunalwahlen in
  Nordrhein-Westfalen") to one decimal for CDU, SPD, FDP and Grüne in
  1975–1989. Turnout agrees in 1979–1989; 1975 gives 85.7 % here and 86.4 %
  there (the volume prints no Land total that year). 1969 differs by 0.1 to 0.3
  points, because the Wikipedia figures include the elections of March 1970.
- Scan reading: 135 cells, 25 random cells per volume plus all ten `flag_check`
  rows, were read at 600 DPI on the downloaded volumes. All equal the table,
  and every `flag_check` note describes the print correctly.
