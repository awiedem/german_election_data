# Baden-Württemberg Gemeinderatswahlen 1975, 1980 and 1984 (transcribed volumes)

Table transcribed from the printed result volumes of the Statistisches
Landesamt Baden-Württemberg for the GERDA team (pull request 16, December 2026).
The volumes were read by Claude Haiku 5.5 and Sonnet 5.5, and the sums were
checked against the volumes' Kreis totals. Added to GERDA on 22 December 2026.

## Sources

Volumes of the Statistisches Landesamt Baden-Württemberg on the
Gemeinderatswahlen, scanned by the Statistische Bibliothek. Download
`https://www.statistischebibliothek.de/mir/servlets/MCRFileNodeServlet/<derivate>/<file>`;
item page `https://www.statistischebibliothek.de/mir/receive/<item>`.

| Volume | Election day | Item | Derivate | File | Bytes | SHA-256 |
|---|---|---|---|---|---|---|
| 1975 (Band 223, Heft 2) | 20 April 1975 | BWHeft_mods_00045381 | BWHeft_derivate_00023811 | `223_02_2883_75001.pdf` | 5,748,299 | `7d6980587b49576defffc22a39e2fb3724ab739e0e4149f1791a423e3e15d221` |
| 1980 Teil A (Band 280, Heft 5A) | 22 June 1980 | BWHeft_mods_00045813 | BWHeft_derivate_00024295 | `280.05A_2883_80001.pdf` | 53,911,156 | `b4bd02b11d352f0279d6f6d36f20b31992d6c245cee76dcba06742f155c27d59` |
| 1980 Teil B | 22 June 1980 | BWAusgabe_mods_00000153 | BWAusgabe_derivate_00000116 | `280.05B_2883_80002.pdf` | 52,951,445 | `02fc74db75bb3d46dc05f5dc61375a6a6d05a3ec51b1778f1f21229fdcd2e05d` |
| 1984 Teil A (Band 350, Heft 2) | 28 October 1984 | BWHeft_mods_00045390 | BWHeft_derivate_00023820 | `350_02_A_2883_84001.pdf` | 18,256,906 | `cf36f2d5c0c7d095360cb599609a42faa602b284b7c1ca8d20dc5c3918f20765` |
| 1984 Teil B | 28 October 1984 | BWHeft_mods_00045391 | BWHeft_derivate_00023821 | `350_02_B_2883_84002.pdf` | 14,699,421 | `f0d5e74a1700440865f1a7ae49fd89d6ef9f108dcd263969fed5b97ed10c1b43` |
| Statistischer Bericht B VII 3 - 1980 (14.07.1981) | 22 June 1980 | BWHeft_mods_00043800 | BWHeft_derivate_00021683 | `4251_80001.pdf` | 7,530,644 | `20ed8085e70369fdc7b8b0949229f6559aa2f1a0f9fee783d64b9389e93c3592` |

The five volume hashes equal those recorded with the transcription. The last
file is not used by the table; GERDA takes five of its results (see Caveats).

Usage: the 1984 parts and the 1981 report print "Nachdruck, auch im Auszug,
nur mit Quellenangabe gestattet". The scans of 1975 and 1980 hold no imprint
(the back of the 1980 title page seems not to be scanned). None asks for
consent to electronic distribution.

## File

`bw_councils_1975_1984.csv`: one row per Gemeinde and election (1,091 rows in
1975, 1,110 in 1980 and 1984). Codes and names are those of the election year.
Read by `code/municipality_elections/historical_councils_1969_1990.R` into
`municipal_unharm`. These years are not in the harmonized files, which start
in 1990.

- Party votes are individual votes: a voter has as many votes as the council
  has seats. `valid_votes` is their sum, as in GERDA's BW rows from 1989 on;
  `valid_ballots` and `invalid_ballots` count ballots. Only the 1975 volume
  prints valid ballots; 1980 and 1984 print voters and invalid ballots, so
  `valid_ballots` there is voters minus invalid ballots. Where no invalid
  ballots are printed (21, 14 and 5 rows), `invalid_ballots` is empty and
  `valid_ballots` equals the voters.
- Under Mehrheitswahl the volumes print only the votes and seats of all
  candidates together (`votes_majority`, `seats_majority`). These rows become
  `flag_majority_vote` = 1 with no party shares and `other` = 1; list
  elections get 0 (117, 136 and 97 Mehrheitswahl Gemeinden).
- Joint lists (`joint_lists`) and Wählervereinigungen (`voter_groups`) go to
  `other` in GERDA, as for later years.

## Caveats

- The 1975 volume lacks Gemeinden whose election was held later
  ("nachzuholende Wahlen", 17 by the volume's count, among them Pforzheim,
  Böblingen, Sindelfingen, Aalen and Konstanz); 27 codes of 1980 have no 1975
  row. Their results were to follow in a supplement, which was not found
  (library item BWHeft_mods_00043089, "1975 [Wahl der Gemeinderäte]", may
  hold it).
- 1980: the volume does not reflect court challenges pending on 1 December
  1980. The Statistischer Bericht of 14.07.1981 re-determined the results of
  Karlsruhe, Bruchsal, Rheinstetten, Mühlhausen and Winden im Elztal and
  replaces the volume for them. The table follows the volume; GERDA uses the
  re-determined figures (invalid ballots, votes, party votes, and seats in
  Karlsruhe, 64 to 65, and Winden, 13 to 12). The 30 changed cells are pinned
  in `data/municipal_elections/metadata/bw_1980_neufeststellung.csv`. The
  report misprints Winden's electorate as 1,347 (its own turnout gives 1,847,
  the volume's figure), so 1,847 is kept.
- In Stuttgart 1980 and 1984, Heidelberg 1980 and Mannheim 1980 the volumes
  print ballot-equivalent votes (gleichwertige Stimmen) for the city, so
  `valid_votes` is close to the number of ballots there. Shares are not
  affected. One Mehrheitswahl Gemeinde of 1975 (08237072) prints its ballots as
  its votes. The build pins these five rows.
- In four rows the valid votes exceed ballots times seats, which a voter cannot
  cast: 08119093 1980, 08127073 1980, 08226066 1980 and 08127103 1984.
  The table matches the print in all four; the print itself does not add up.
  In Satteldorf 1980 the 661 voters and 11 invalid ballots are those of the
  Ortschaftsrat election in the Ortschaft Satteldorf (the three Ortschaften
  had about 1,557 voters). In Kernen 1980 and Frankenhardt 1984 the votes need
  at least 4,904 and 1,827 valid ballots, against 4,036 and 1,638 printed. In
  these three rows `municipal_unharm` withholds `number_voters` and `turnout`,
  as for the voter counts found too low in October 2026
  (`data/municipal_elections/metadata/voter_count_corrections.csv`).
  Reichartshausen 1980 exceeds the limit by 22 votes (0.2 %) and is kept as
  printed.
- The nine Stadtkreise passed only the row checks.

## Checks

Redone in December 2026 in `code/checks/check_historical_councils.R`:

- Row sums: party votes add up to the list votes and party seats to
  `seats_total` in every list election; Mehrheitswahl rows carry only
  `votes_majority` and `seats_majority`, which equal the totals. In 1975 valid
  plus invalid ballots equal the voters wherever both are printed (in 1980 and
  1984 this holds by construction).
- Valid votes per valid ballot do not exceed the number of seats, except in
  the four rows above (pinned).
- The published rows of `municipal_unharm` reproduce the table with the 1981
  figures and withheld voter counts applied, including `seats_total`.
- Per Gemeinde, the shares correlate with the nearest Landtag result
  (r = 0.48–0.76 by party and year); the electorate changes plausibly to the
  next election (one jump above 30 %, Eschbach 1984 to 1989, with steady growth
  before and after).
- Scan reading: 75 random Gemeinde cells, the four rows above (22 cells) and
  all five re-determined Gemeinden (59 cells of the 1981 report) were read at
  600 DPI. All table cells equal the volumes.
