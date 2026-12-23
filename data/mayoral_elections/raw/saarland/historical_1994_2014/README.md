# Saarland direct elections 1994-2014 (consent pending: inputs not in git)

**The Statistisches Amt Saarland's consent is needed before these data are published.** Einzelschriften 113, 118 and 126 say: "Für nichtgewerbliche Zwecke sind Vervielfältigung und unentgeltliche Verbreitung, auch auszugsweise, mit Quellenangabe gestattet. Die Verbreitung, auch auszugsweise, über elektronische Systeme/Datenträger bedarf der vorherigen Zustimmung." The Monatsheft article reached us as a page extract without its imprint; treat it the same way. Until the office consents, the two CSVs below are gitignored (`.gitignore` here), and `code/mayoral_elections/saarland_historical_1994_2014.R` adds the rows only where the files are present **and** the environment variable `GERDA_SAARLAND_1994_2014=include` is set (internal builds only). A build without the opt-in leaves them out even on a machine that holds the files; mayoral audit §44 and Landrat audit §12c check both cases. Do not publish a build made with the opt-in.

Two transcriptions by Hanno Hilbig (branch `hanno/gap-tables-2026-12`, `review/gap_tables_2026-12-17/historical/`; that branch is on GitHub):

| File | Rows | SHA-256 |
|---|---|---|
| `saarland_winners_1994_2004.csv` | 70 direct elections, 25.09.1994 to May 2004: date, runoff date, elected person's party | `ea3caff744e120a1b2291192ff878b57c5baf66fc95c1ce5fd23b476c5f93ec2` |
| `saarland_direct_2004_2014.csv` | 23 rounds with counts and the round leader, 13.06.2004 to 25.05.2014 | `44e2a2e2b0a6181010ca4c2aaac63e43da95244c567cb975050c9590a26e0ede` |

No names.

## Sources (Statistische Bibliothek)

- K.-H. Eich, "Zehn Jahre Direktwahlen im Saarland", Statistisches Landesamt Saarland, Monatsheft 5/2004, pp. 14-20, https://www.statistischebibliothek.de/mir/receive/SLMonografie_mods_00000179 (PDF SHA-256 `0c79889469d2c38195721c68e4af437e05f9e58f9ca04d18627609a75f82dd59`): chronological overview of all 70 direct elections and the office holders of May 2004.
- Einzelschrift 113, Wahlen 2004, endgültige Ergebnisse (2005), https://www.statistischebibliothek.de/mir/receive/SLAusgabe_mods_00000408 (`7842d7a378b2ea07aa933fb332e3f49980bcae34e80837e706dad511ed71d255`).
- Einzelschrift 118, Europawahl und Kommunalwahlen sowie Direktwahlen am 7. Juni 2009, **vorläufige Ergebnisse**, https://www.statistischebibliothek.de/mir/receive/SLAusgabe_mods_00000421 (`d3564690a0e92dd0abc26f05a982d6c03ad47d37387fc769b6449b900f6feb4f`).
- Einzelschrift 126, Europawahl und Kommunalwahlen sowie Direktwahlen am 25. Mai 2014, **vorläufige Ergebnisse**, https://www.statistischebibliothek.de/mir/receive/SLAusgabe_mods_00000424 (`4ced2b81ac5387a0c712f9fc5cd4fc22c8789ab7061b03b9f6e5fd9749f430e1`).

The 2009 and 2014 counts are **preliminary**: no final Einzelschrift with the Direktwahlen of those years is in the Statistische Bibliothek. GERDA has no column for this (as for the preliminary Brandenburg 1993 and Thüringen 2000 runoff figures); the codebook says so.

## Checks (2026-12-22)

- All 70 elections of the winners file match the Monatsheft overview in date, runoff date and party. Kleinblittersdorf 02.09.2001: the overview prints no party; the article's table of office holders lists the same person as Einzelbewerber, which the code fills.
- All 23 count rows found in the Einzelschriften (electorate, voters, valid, invalid, leader's votes).
- Neunkirchen Landrat 13.06.2004: the page prints 6441 voters (checked on the page image); 3169 invalid + 61232 valid = 64401, which the printed turnout of 54,8 % confirms. The file has 64401.
- The Saarpfalz-Kreis Landrat of 25.05.2014 is already in `landrat_unharm` from the official bulletin (`00_sl_extra.R`); the code drops it from this file.
- Office: Oberbürgermeister for Saarbrücken, Völklingen, Merzig, Neunkirchen, Saarlouis, Homburg and St. Ingbert (the office-holder table of the Monatsheft); Landrat for the Landkreise and the Stadtverband/Regionalverband Saarbrücken.
