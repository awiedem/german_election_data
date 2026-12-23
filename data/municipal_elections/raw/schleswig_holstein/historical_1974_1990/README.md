# Schleswig-Holstein Gemeindewahlen 1974–1990 (transcribed volumes)

Tables transcribed from the printed result volumes of the Statistisches
Landesamt Schleswig-Holstein for the GERDA team (pull request 16, December
2026). The volumes of 1974, 1978 and 1982 were read by Claude Haiku 5.5 and
Sonnet 5.5, those of 1986 and 1990 by Apple's text recognition with cells read
by hand. Added to GERDA on 22 December 2026.

## Sources

Statistische Berichte B VII 3-5 of the Statistisches Landesamt
Schleswig-Holstein (Gemeinde- and Kreiswahlen), scanned by the Statistische
Bibliothek. Download:
`https://www.statistischebibliothek.de/mir/servlets/MCRFileNodeServlet/<derivate>/<file>`;
item page `https://www.statistischebibliothek.de/mir/receive/<item>`.

| Year | Election day | Item | Derivate | File | Bytes | SHA-256 |
|---|---|---|---|---|---|---|
| 1974 | 24 March 1974 | SHHeft_mods_00022954 | SHHeft_derivate_00008820 | `B_VII_3_5_1974.pdf` | 2,907,314 | `2671a9d9fe80f3ea53e58f144bd8be8e4c5ce34e44870b5c909e322ea2e1da95` |
| 1978 | 5 March 1978 | SHHeft_mods_00022950 | SHHeft_derivate_00008821 | `B_VII_3_5_1978.pdf` | 4,511,965 | `0212e0a6f1c173cd1a9fe17410bd27c8dd1f8ca3b3c84b2f453a6079d7faf5a7` |
| 1982 | 7 March 1982 | SHHeft_mods_00022941 | SHHeft_derivate_00008819 | `B_VII_3_5_1982.pdf` | 4,508,754 | `7567036eb22b75cebc4a6cc601170a227074984cbe2ff3dd1e6e24b318aeead7` |
| 1986 | 2 March 1986 | SHHeft_mods_00022938 | SHHeft_derivate_00008818 | `B_VII_3_5_1986.pdf` | 26,066,430 | `11bc28ebb6685fca1923f85defb7907cc5ac2466191ad731eb257064c0d973d5` |
| 1990 | 25 March 1990 | SHHeft_mods_00022934 | SHHeft_derivate_00008817 | `B_VII_3_5_1990.pdf` | 5,868,994 | `4e2f96e9c99cdd3adcc03581ef0d77555945d7fe746b2307fd3a3945016bfcad` |

The hashes of 1974–1982 equal those recorded with the transcription; none was
recorded for 1986 and 1990.

What the volumes print (Erläuterungen, 1974 p. 4, 1978–1986 p. 4, 1990 p. 5):
for kreisangehörige Gemeinden the first line holds the Kreiswahl votes, the
second their percentages and the third the Gemeindewahl seats (total/direct
from 1978; in 1990 a fourth line gives the women's seats). For the kreisfreie
Städte the votes are those of the Gemeindewahl. No volume prints Gemeindewahl
votes for a kreisangehörige Gemeinde.

Usage: every volume prints "Nachdruck, auch auszugsweise, ist gern gestattet,
wenn die Quelle genannt wird". None asks for consent to electronic
distribution.

## Files

- `sh_councils_1974_1982.csv`, `sh_councils_1986_1990.csv`: council seats of
  every Gemeinde, and council votes of the four kreisfreie Städte (Flensburg,
  Kiel, Lübeck, Neumünster). For the other Gemeinden the volumes print council
  seats next to the KREISWAHL votes, as in 1994–2013. Those votes are in
  `data/county_elections/raw/Kreistagswahlen/Schleswig-Holstein/historical_1974_1990/`
  and must never be published as council votes (user decision 2026-09-28).
- `no_council` marks 76 places that had a Gemeindeversammlung instead of a
  council. `seats_direct` are the seats won in the constituencies; they are
  part of the party seats.
- 1986 and 1990 also print women's seats (`seats_women_*`). Four rows of
  1990 carry a `flag_check` note saying a party has more women's seats than
  seats. Read on the scan, the totals are fine; the print gives a party's women
  more direct seats than the party won, or direct seats where it won none
  (Neumünster, Husum, Rastorf, Loose; in Loose the direct marks of two parties
  look swapped). The values are as printed. The Kreiswahl table repeats the
  note for Husum, Rastorf and Loose, where it does not apply.

## Where the rows go

`code/municipality_elections/historical_councils_1969_1990.R` puts the four
kreisfreie Städte (20 rows) into `municipal_unharm`. Their 1990 rows are also
in `municipal_harm` and `municipal_harm_25`, which start in 1990. The seats of
the other Gemeinden are not published: they would be rows without votes. The
function `hist_sh_seat_only_rows()` builds them for a later decision.

## Caveats

- Names of the kreisangehörige Gemeinden are partly in capitals without
  umlauts, as printed.

## Checks

Redone in December 2026 in `code/checks/check_historical_councils.R`:

- Row sums: the votes of the kreisfreie Städte add up to their valid votes,
  valid plus invalid votes to the voters, and party seats to `seats_total`.
- The 20 published rows of `municipal_unharm` reproduce the table, including
  `seats_total`.
- Statewide shares (Kreiswahl plus the four Ratsversammlungen) equal the
  published Land results to one decimal in every year for CDU, SPD, FDP,
  Grüne and turnout (see the Kreiswahl README).
- Scan reading: 257 values, 25 council and 25 Kreiswahl cells per volume plus
  the seven `flag_check` rows of 1990, were read at 600 DPI on the downloaded
  volumes. All equal the table.
