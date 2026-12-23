# NRW mayoral, Oberbürgermeister and Landrat elections 1999-2004

Two transcriptions by Hanno Hilbig (branch `hanno/gap-tables-2026-12`, `review/gap_tables_2026-12-17/historical/`), read by `code/mayoral_elections/nrw_historical_1999_2004.R` (sourced by the NRW blocks of `01_mayoral_unharm.R` and `01b_mayoral_candidates.R`). The IT.NRW workbooks in the folder above start in 2009.

| File | Rows | SHA-256 |
|---|---|---|
| `nrw_mayors_1999_2004.csv` | 746 Bürgermeisterwahlen: 373 on 12.09.1999 (runoffs 26.09.1999), 359 on 26.09.2004 (runoffs 10.10.2004), 14 by-elections 2000-2003 | `855e0af489d3497bef9ca55be573e94c191f52e076e2536ccd9ea0339334efe8` |
| `nrw_ob_landrat_1999_2004.csv` | 153 rounds of the Oberbürgermeister- and Landratswahlen, incl. the by-elections Köln 2000, Mülheim an der Ruhr 2003, Ennepe-Ruhr-Kreis 2002, Herford 2003, Siegen-Wittgenstein 2003 | `f1db1063268f01f73dcbe40f45eb87ad258ae0d2c909991857c8dca5b51c1ac1` |

No names. The Bürgermeister file holds the elected person's party (`Wählergruppe/Einzelbewerber` is the reports' joint category; the helper writes it `Wählergr./Einzelbew.`, the label of the IT.NRW workbooks from 2009 on) and share in each round, no counts: winner-only, as the BW StaLA report. The OB/Landrat file holds the counts of each round and its leader; `invalid_votes` is voters minus valid votes.

## Sources

Landesamt für Datenverarbeitung und Statistik Nordrhein-Westfalen, Statistische Bibliothek:

- Kommunalwahlen 1999, Heft 3: Endgültige Ergebnisse (October 1999, 212 pages), https://www.statistischebibliothek.de/mir/receive/NWHeft_mods_00019919, PDF `NWHeft_derivate_00018766/B859 199951_A.pdf`, SHA-256 `042276a16601416d24cffdf115bbe4635b3b9c13649197453ff719e97cf3edd1`. Tables 8 (summary), 9.1 (OB), 9.2 (Landrat), 9.3/9.4 (elected Bürgermeister by Kreis and alphabetically).
- Kommunalwahlen 2004, Heft 3: Endgültige Ergebnisse (222 pages), https://www.statistischebibliothek.de/mir/receive/NWHeft_mods_00019951, PDF `NWHeft_derivate_00018812/B859 200451_A.pdf`, SHA-256 `5d7575148cfb19fdb6d760bce4ecaab435d39fa146e858266e59c753753e71fe`. Tables 10 (summary), 11 (OB), 12 (Landrat), 13 (OB/Landrat by-elections since 1999), 14/15 (elected Bürgermeister), 16 (Bürgermeister by-elections).
- First-round dates of the two OB by-elections (the final report prints only the runoff date): Kommunalwahlen 2004, Heft 2.1, Vorläufige Ergebnisse, table 3.1, https://www.statistischebibliothek.de/mir/receive/NWHeft_mods_00016974 ("03.09.2000" Köln, "23.03.2003" Mülheim an der Ruhr). The City of Köln's own page (Wayback copy of 2024-11-04 of stadt-koeln.de/artikel/06922) also gives 3 September 2000.

Imprint of both final reports: "Nachdruck, auch im Auszug, nur mit Quellenangabe gestattet." No consent clause for electronic distribution.

## Checks (2026-12-22, against the reports' text layers and page images)

- Elected Bürgermeister per party and round equal the reports' summary tables exactly (1999 table 8, 2004 table 10); `nrw_hist_read()` asserts these totals on every run.
- Every Bürgermeister row: party and shares found in the report's tables (1999: 373/373; 2004: 359/359; by-elections 14/14 with their dates). Five text-layer misreads (Wassenberg, Sassenberg, Übach-Palenberg) were read on the page images and agree with the file.
- A seeded visual sample (seed 20261222) of 12 rows of 1999, 12 of 2004 and 4 by-elections, read on 200 dpi page crops: all agree.
- Every OB/Landrat round: electorate, voters and valid votes found in the report's block (153/153), and the leader's votes with the printed share (153/153).
- Three runoffs follow a first round printed as 50,0 % (rounded down from just under half): Borgholzhausen 1999, Wesseling and Wickede (Ruhr) 2004.
- Vlotho 2003: the report prints only the runoff (12.10.2003) and the elected person's shares; the first-round date is not printed, so the election is a runoff-only row.
