# Checks, known problems and sources

## Checks

| Table | Result |
|---|---|
| RLP councils | Votes and seats sum to the totals in all rows. The source's 2019 comparison figures equal GERDA in 690 of 691 (Lampaden differs). |
| RLP mayors | Candidate votes equal valid votes in all 439 contested rounds; valid + invalid = voters in all rows |
| Sachsen | Seats sum to totals in all rows, 6,768 in the Land. All 2,176 mayoral rows that GERDA already has agree on votes. |
| Bayern | Seats and votes sum to totals; eligible voters, valid votes and seat totals equal GERDA in all rows |
| Berlin, MV | Parties sum to valid votes in all rows; MV equals the published Land totals |
| BW councils | Votes and seats sum to totals in all rows. Sums by Kreis equal the printed totals in all 2,253 columns. |
| SH, both tables | Sums by Kreis equal all 906 printed totals |
| SH 1986/1990, both tables | Seats sum to totals in all rows; votes, voters and eligible voters add up in all rows; sums by Kreis equal 494 of 495 printed totals. The other is Kiel CDU 1986: the Kreis page prints 40368, table 3 prints 40388, and only 40388 adds up to Kiel's valid votes. 4 rows of 1990 print more women's seats than seats for a party; kept as printed, marked in `flag_check`. |
| BW Kreistag 1984 | Party votes and seats sum to totals in all rows; Wahlkreis sums equal the printed Landkreis totals in every column; the Land row equals the printed page (23,642,972 votes, 2,298 seats, 280 Ausgleichssitze). |
| BW mayors (Staatsanzeiger) | 1,016 elections are also in GERDA's BW mayor rows (same AGS and date); the winner's share agrees within 1 point in 979. No AGS, date and round occurs twice. All 1,872 elections have an AGS. |
| NRW councils | Votes and seats sum to totals in all rows. 1979, 1984 and 1989 equal every printed total. 1969: 197 of 205 Amt and Kreis sums agree; the other 8 are contradictions inside the volume. The 1975 volume prints no totals, so only the row checks apply. |
| NRW crosswalk | Weights sum to 1 for all 1,274 units. All 1,274 codes come from the official lists of 1971 (one, Rheda-Wiedenbrück, after correcting a misprint). Every block of the changes of 1972, 1973 and 1975 adds up to its printed population total. All 984 municipalities of 31 December 1974 and all 393 of 1975 are reached; the 1979 codes equal the 396 units of 1979. |
| NRW direct elections | Totals by party equal the published ones |
| Saarland (tables removed on 25 December, see HANDOVER.md) | 70 elections, as the source states; votes and voters add up in all rows of the table with counts |

The BW and SH volumes of 1974–1984 were read by Claude Haiku 5.5 and Sonnet 5.5; the SH volumes of 1986 and 1990 and the BW Kreistag pages of 1984 by Apple's text recognition on this Mac (`code/24`–`31`), with hand-read cells in `evidence/sh_1986_1990_corrections.csv` and `evidence/bw_kreistag_1984_corrections.csv`; the NRW council volumes by Apple's text recognition. Corrected values are in `evidence/`. Two errors in the same Kreis and column that cancel out would not be found. The nine BW Stadtkreise passed only the row checks.

## Before merging

- AGS are those of the election year. Nothing is harmonized.
- **BW:** party votes are individual votes; a voter has as many as there are seats. `valid_ballots` is the number of ballots. Under Mehrheitswahl only `votes_majority` and `seats_majority` are filled. 1975 lacks 29 municipalities of the 1990 list, among them Pforzheim, which are not in that volume.
- **SH:** inside a Kreis the volumes print council seats but no council votes. The votes next to them are from the Kreiswahl, so they are in a separate table. `no_council` marks 76 places with a Gemeindeversammlung.
- **BW Kreistag 1984:** Wahlkreis rows print no population, eligible voters, voters or invalid ballots, so these are blank. `equiv_*` are the "gleichwertige Stimmen" printed for Landkreise and higher. `seat_ags` links a Wahlkreis to the town it is named after (265 of 308); Wahlkreise named after a landscape or several towns have none. Wahlkreis names read by eye are in `evidence/bw_kreistag_1984_names.csv`.
- **NRW councils:** `unit_level` separates cities, Kreise and municipalities. Kreis and municipal rows are two elections; do not add them.
- **NRW 1969:** the volume reports the boundaries of 1 January 1970. Where `valid_votes` exceed `number_voters` (694 small municipalities) voters had several votes. Invalid votes are not printed. Three Kreise (Düsseldorf-Mettmann, Rees, Iserlohn) have no `ags`, because their municipalities have two code prefixes.
- **NRW printed values that look wrong** are kept and marked in `flag_check`: Wipperfürth 1979, Schmallenberg 1975, Bad Lippspringe 1975, Bedburg-Hau 1979, Fölsen 1969.
- **NRW crosswalk, weights:** 258 units have more than one successor, but most ceded parts are tiny: the main successor has under 95% in 82 units, which hold 3.4% of the 1969 electorate. When a municipality grew by merger and was split later, the report does not say which old part the ceded residents came from. The script then assumes the same share for every old part, which produces some weights under 0.001 (64 rows). Ceded land without inhabitants is left out.
- **NRW crosswalk, populations:** each change uses the population printed for it, so the years differ (1969 to 1974). `chain` shows the numbers behind every weight.
- **NRW crosswalk, gaps:** no list covers changes between 2 January and late May 1970. Waldbauer is the one case we know of: it was dissolved on 1 January 1970 (1,131 residents to Hagen, 100 to Breckerfeld), is in the 1971 lists again, and is linked through both. Hampenhausen (55 inhabitants) and Heiligenborn (13) have no council row in 1969 and no row here. Six residents moved from Hille to Lübbecke on 1 April 1975, before the election; they are not in the weights.
- **NRW 1969 codes:** two codes are misprints in the reports and were corrected: Rheda-Wiedenbrück (05742114, printed 741 114) and Wesel (05238114, printed 138 114 in one of four issues). Several Kreise got new codes in 1972 and 1973, and some of those repeat the 1969 code of another municipality. Do not join 1969 codes to lists of 1972 to 1974 by code alone.
- **NRW, change in the electorate:** with the weights, the 1975 electorate is a median of 1.13 times that of 1969 (the voting age fell from 21 to 18). 16 municipalities lie outside 0.93–1.35, mostly suburbs of Cologne, Bonn, Düsseldorf and Münster. They were not traced one by one.
- **NRW mayors:** `elected_share_hauptwahl` is the first-round share of the person elected in the end, who did not always lead the first round. Only the decisive round (`round`, `winner_voteshare`) fits GERDA's layout. 1999 elections later repeated (Mülheim, Köln, Kreis Herford, Ennepe-Ruhr-Kreis) are kept, with the by-election as a separate row. The volume omits the first-round dates of the by-elections in Köln and Mülheim. They are 3 September 2000 (Jungle World 36/2000) and 23 March 2003 (German Wikipedia); we found no official source online.
- **BW mayors (Staatsanzeiger):** the source gives shares, not counts. `cand1`–`cand6` are sorted by share; party labels are as printed ("parteilos" includes empty labels). Shares of named candidates sum below 100 where voters wrote in other names (`other_pct` when printed). `flag_check` marks 49 pages where no candidate has a majority (second round pending or not on the page), 11 where shares sum above 100, 4 with a percentage in the electorate field (set to blank) and 12 without a date. 16 pages returned server errors and 4 have no results yet. Where GERDA already has an election, keep GERDA's counts and take only the parties.
- **RLP mayors:** `winner_party` is empty in 52 rows: 23 single candidates below 50%, one tie, two files without a candidate list, and 26 rows where the source only says "Ja". For single candidates `winner_votes` are the yes votes. 10 runoff results are missing in the source and 16 rows are preliminary (both flagged).
- **RLP councils:** `valid_votes` are ballots, as in GERDA's 2019 rows; `personal_votes` are the individual votes.
- **MV and Berlin** hold counts. MV postal votes are separate rows and still have to be allocated to Gemeinden.
- **Saarland:** 2009 and 2014 are preliminary results.

## Possible errors in GERDA

- Saarpfalz-Kreis, Landrat, 25 May 2014 is labelled `stichwahl`; the bulletin shows a first-round win with 50.4%.
- Bayern 2020 voters: Amorbach 1,865 in GERDA and 1,869 in the report; Oberschwarzach 916 and 917.

## Sources

The raw files (several hundred MB) are with Hanno. The scripts expect them in the working folder, so they document the steps and do not run from this folder alone.

- RLP 2024: results app of the Landeswahlleiter, https://rlp-kw24.wahlen.23degrees.eu/
- Sachsen: https://wahlen.sachsen.de/download/Gemeinderat/statistik-sachsen_GR24_Sitze_SN_LK_KS_GE.xlsx and https://wahlen.sachsen.de/download/Buergermeister/statistik-sachsen_buergermeisteratlas_2001-2025.xlsx
- Bayern 2020: Statistischer Bericht B7361C, https://www.statistischebibliothek.de/mir/servlets/MCRFileNodeServlet/BYHeft_derivate_00006481/B7361C%20202051.pdf
- Berlin 2026: https://www.statistik-berlin-brandenburg.de/abgeordnetenhauswahlen-bvv-berlin
- BW mayors: Staatsanzeiger election database, https://www.staatsanzeiger.de/wahl/ (pages listed in the site's election sitemaps), scraped 18 December 2026 (`code/32`–`34`)
- MV 2026: https://www.laiv-mv.de/static/LAIV/Wahlen/2-Landtagswahlen/2026/Ergebnisse/
- Saarland: Monatsheft 5/2004 and Einzelschriften 113, 118 and 126, Statistische Bibliothek (statistischebibliothek.de)
- NRW mayors, OB and Landrat: final reports on the Kommunalwahlen 1999 (B839) and 2004 (Heft 3), Statistische Bibliothek
- NRW councils: Kommunalwahlen 1969, 1975, 1979, 1984 and 1989, "Ergebnisse nach Gemeinden" (Heft 4), Statistische Bibliothek
- NRW crosswalk and 1969 codes: "Die Wohnbevölkerung der Gemeinden Nordrhein-Westfalens", Statistische Berichte A I 2, all issues from hj 1/69 to hj 2/75, Statistische Bibliothek; links in `evidence/nrw_population_reports_sources.csv`. The extracted changes and codes are in `evidence/` (`nrw_changes_1972_1973.txt`, `nrw_changes_1975.csv`, `nrw_keys_1971.csv`)
- BW councils 1975, 1980, 1984 and SH local elections 1974, 1978, 1982: volumes of the statistical offices, Statistische Bibliothek

The download links of the scanned BW, SH and NRW council volumes were not recorded. SHA-256 of the files used (the NRW volumes of 1969, 1979, 1984 and 1989 are not listed):

| File | SHA-256 |
|---|---|
| `C17_bw_gr_1975.pdf` | `7d6980587b49576defffc22a39e2fb3724ab739e0e4149f1791a423e3e15d221` |
| `C17_bw_gr_1980_B.pdf` | `02fc74db75bb3d46dc05f5dc61375a6a6d05a3ec51b1778f1f21229fdcd2e05d` |
| `BW_1980_Heft5A_Gemeinderaete_StuttgartKarlsruhe.pdf` | `b4bd02b11d352f0279d6f6d36f20b31992d6c245cee76dcba06742f155c27d59` |
| `C17_bw_gr_1984_A.pdf` | `cf36f2d5c0c7d095360cb599609a42faa602b284b7c1ca8d20dc5c3918f20765` |
| `C17_bw_gr_1984_B.pdf` | `f0d5e74a1700440865f1a7ae49fd89d6ef9f108dcd263969fed5b97ed10c1b43` |
| `C19_sh_kw_1974.pdf` | `2671a9d9fe80f3ea53e58f144bd8be8e4c5ce34e44870b5c909e322ea2e1da95` |
| `C19_sh_kw_1978.pdf` | `0212e0a6f1c173cd1a9fe17410bd27c8dd1f8ca3b3c84b2f453a6079d7faf5a7` |
| `C19_sh_kw_1982.pdf` | `7567036eb22b75cebc4a6cc601170a227074984cbe2ff3dd1e6e24b318aeead7` |
| `C18_nw_kw_1975.pdf` | `e30fad4cbd39b9188db4c923b771ff18003cbe50c0a5262515424e0eef161461` |
