# Sachsen-Anhalt Gemeinderatswahlen: Landeswahlleitung data files 2009, 2010, 2014

Downloaded on 1 December 2026 from the election results site of the Statistisches Landesamt Sachsen-Anhalt (`https://wahlergebnisse.sachsen-anhalt.de/wahlen/gwYY/and/gw.download.html`). The files are kept as downloaded. `_source_manifest.csv` gives the URL, retrieval time, size and SHA-256 of each file.

| File | Content |
|---|---|
| `gw09dat1.csv` | Gemeinderatswahl of 07.06.2009, final results, 806 Gemeinden, codes as on election day (`NR`) plus `AGS 2014` |
| `gw10dat1.csv` | Gemeinderatswahlen of 2010 (10.01.–05.12.2010), 18 Gemeinden, each with its own date |
| `gw14dat1.csv` | Gemeinderatswahlen 2014, 218 Gemeinden: 216 on 25.05.2014, Naumburg (Saale) on 15.06.2014, Stendal on 21.06.2015 |
| `DSB_GR_2009.pdf`, `DSB_GR_2010.pdf`, `DSB_GR_2014.pdf` | Datensatzbeschreibungen (field and party codes) |

Format: semicolon-separated, Latin-1. `D01`–`D17` are party votes and `S01`–`S17` party seats, `S` is the total number of seats; the party behind each code differs by year, so read it from that year's Datensatzbeschreibung.

Notes from the Datensatzbeschreibung 2009: the result of Sandersdorf-Brehna includes the repeat elections in Wahlbereiche 6 and 7 of 27.09.2009.

Why these files are here: GERDA's Sachsen-Anhalt council rows come from the StaLA workbook `../sachsen-anhalt_1994_to_2019.xlsx`. Its sheet "2005-2010" keeps one election per Gemeinde as of about 2011, the most recent one, so 687 of the 806 Gemeinden that voted on 07.06.2009 are missing from it. Its sheet "2014-2015" has no date column. These files give the missing 2009 elections and the election dates.
