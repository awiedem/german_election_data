# Bayern Landtagswahlen 1946-1982: every list per Gemeinde (GENESIS-Online Bayern)

Source: GENESIS-Online Bayern (statistikdaten.bayern.de), table **14311-005r**
"Landtagswahl: Gemeinden, Erst-/Gesamtstimmen, Parteien, Wahltag", Art der
Stimme = **Gesamtstimmen**, all Wahlvorschläge, all Gemeinden. One file per
election (Stichtag). Downloaded on 8 December 2026 through the web interface
as "Daten-CSV" (Latin-1, `;`, LF line endings), with a registered GENESIS
account: the table is too large for anonymous users (about 176,000 values per
Stichtag), so each Stichtag ran as a batch job ("Aufträge"). The server
refuses non-German IP addresses on the `/genesis` paths; a German VPN is
needed to download again.

| File | Stichtag | Stand printed in the file |
| --- | --- | --- |
| `LTW1946_GEMEIN.csv` | 01.12.1946 | 08.12.2026 |
| `LTW1950_GEMEIN.csv` | 26.11.1950 | 08.12.2026 |
| `LTW1954_GEMEIN.csv` | 28.11.1954 | 08.12.2026 |
| `LTW1958_GEMEIN.csv` | 23.11.1958 | 08.12.2026 |
| `LTW1962_GEMEIN.csv` | 25.11.1962 | 08.12.2026 |
| `LTW1966_GEMEIN.csv` | 20.11.1966 | 08.12.2026 |
| `LTW1970_GEMEIN.csv` | 22.11.1970 | 08.12.2026 |
| `LTW1974_GEMEIN.csv` | 27.10.1974 | 08.12.2026 |
| `LTW1978_GEMEIN.csv` | 15.10.1978 | 08.12.2026 |
| `LTW1982_GEMEIN.csv` | 10.10.1982 | 08.12.2026 |

Layout: five title lines (line 5 = "Stichtag: dd.mm.yyyy"), the measure on
line 6 (column 3 = "Gültige Stimmen insgesamt"), the 79 list names on line 7,
units from line 9, then a footer. "-" means no votes. Units are Bayern (09),
the Regierungsbezirke (3 digits), the Kreise (5 digits) and the Gemeinden
(8 digits) on today's boundaries. The 25 kreisfreie Städte have no 8-digit
row; they appear only as 5-digit Kreis rows (e.g. `09162`, München).

Read by `code/state_elections/01b_state_unharm_raw.R` (Bayern, Phase 1).
Eligible voters, voters and valid votes still come from the "Selbst
recherchiert" files; these files supply the votes of each list. Checks run on
every build: the lists add up to column 3 in every unit; column 3 equals the
valid votes of the "Selbst recherchiert" files in every Gemeinde; CSU, SPD and
FDP equal those files' figures.

The files are kept as downloaded. They are LFS files under the repository's
`*.csv` rule (`text eol=crlf`); check after committing that the stored bytes
still match these SHA-256 sums:

```
05489d0fa9470e05b81628a1c077ead7b497a0a201376d560f6467a975f966c0  LTW1946_GEMEIN.csv
10b863485cf0eb8cdc4993ab5641c1452cf093e3a9928d22903139df2d130ce1  LTW1950_GEMEIN.csv
230a2952293b927667b4ad11ff2aa52d6e9e22d654209614f7069b3cdc32e5af  LTW1954_GEMEIN.csv
f19d9631162871c5772add6166b22f80a5959766fd4713526844c9b9193a9673  LTW1958_GEMEIN.csv
9a271b0bb23d7f28b04536c558b697a263ae32be73ea4d1eae3a8af2cfd1bec1  LTW1962_GEMEIN.csv
6a35f4c23c7b0c8bc776ef0f77cdce73e356e032ae734a9b4384dff847c90f0c  LTW1966_GEMEIN.csv
25591a42af6fbeb37b3be39368f9eb082ce58af87cfa544690e097b22e1ec61d  LTW1970_GEMEIN.csv
0532b66b37c0ede0be9e1aa88f03c5e52e58e38e4e8c91a815dd79c163357509  LTW1974_GEMEIN.csv
3e32c6aff21a4b99fd55afdfb62206b7143fcae8e42556b99bc78603f300fad0  LTW1978_GEMEIN.csv
2722cabdc58de43973076e783d6bb0bc8d456237ab0f98d52e68232130f18338  LTW1982_GEMEIN.csv
```

© Bayerisches Landesamt für Statistik, Fürth 2026 (as printed in each file).
