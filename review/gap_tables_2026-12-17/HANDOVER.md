# Tables for coverage gaps, 17 December 2026

From Hanno, for the integrator. This folder adds 21 tables (17 on 17 December, 4 on 18 December) and the scripts that built them. It changes no file in `data/` or `code/`. None of the rows is in `main` yet (checked against `municipal_unharm` and `mayoral_unharm` on 17 December), except that the two seat tables belong to election rows GERDA already has.

Suggested order: `recent/` first, because these tables fit the existing files; `historical/` second.

## recent/

| Table | Rows | What it adds |
|---|---|---|
| `rlp_2024_councils.csv` | 755 | Gemeinderat RLP 2024, votes and seats. GERDA ends in 2019 (TODO.md item "RLP 2024 specifically"). Only municipalities that voted by list; 1,544 units used Mehrheitswahl and have no published result. |
| `rlp_2024_mayors.csv` | 1,749 | Ortsbürgermeister in 1,715 municipalities, 9 June 2024, plus 34 runoffs |
| `sachsen_2024_seats.csv` | 418 | Council seats per party; GERDA has the votes but no seats |
| `bayern_2020_seats.csv` | 2,031 | Council seats per party, kreisangehörige Gemeinden; GERDA has only the total |
| `bayern_2020_lists.csv` | 8,002 | Votes and seats for every list, same municipalities |
| `sachsen_mayors_2025.csv` | 39 | Mayoral elections of 2025 |
| `berlin_agh_2026.csv` | 26 | Abgeordnetenhaus, 20 September 2026, 12 Bezirke and Land, both votes |
| `mv_ltw_2026_gemeinden.csv` | 1,598 | Landtag, 20 September 2026, both votes, 724 Gemeinden and 75 postal-vote rows |
| `bw_mayors_staatsanzeiger_2011_2026.csv` | 1,884 | Bürgermeister and Oberbürgermeister BW, 1,872 elections in 1,077 municipalities, one row per round: party and share of every candidate, turnout, eligible voters. Shares only. About 390 elections of 2011–2016 and 180 of 2026 are not in GERDA, and GERDA's BW rows have no party. Added 18 December. |

## historical/

| Table | Rows | What it adds |
|---|---|---|
| `nrw_councils_1969_1989.csv` | 3,035 | City, municipal and Kreis councils in 1969, 1975, 1979, 1984, 1989: votes and seats. GERDA starts in 1994. |
| `nrw_crosswalk_1969_1975.csv` | 1,601 | The 1,274 municipalities and cities of 1969 linked to their successors of 1975 and 1979, with population weights |
| `nrw_mayors_1999_2004.csv` | 746 | Bürgermeister in kreisangehörige Gemeinden: party and share of the person elected, no vote counts. GERDA starts in 2009. |
| `nrw_ob_landrat_1999_2004.csv` | 153 | Oberbürgermeister and Landrat with counts, one row per round |
| `bw_councils_1975_1984.csv` | 3,311 | Gemeinderat BW 1975, 1980, 1984: votes and seats. GERDA starts in 1989. |
| `sh_councils_1974_1982.csv` | 3,434 | Councils SH 1974, 1978, 1982: seats. Votes only for the four kreisfreie Städte. |
| `sh_kreiswahl_1974_1982.csv` | 3,422 | Votes per municipality in the Kreiswahl of the same days |
| `sh_councils_1986_1990.csv` | 2,256 | Councils SH 1986 and 1990, same layout as 1974–1982; 1990 adds women's seats. Added 18 December. |
| `sh_kreiswahl_1986_1990.csv` | 2,248 | Kreiswahl votes per municipality, 1986 and 1990. Added 18 December. |
| `bw_kreistag_1984.csv` | 360 | Kreistag BW 1984 by Wahlkreis, Landkreis, Region, Regierungsbezirk and Land: votes, seats and Ausgleichssitze per party. Added 18 December. |
| `saarland_winners_1994_2004.csv` | 70 | Direct elections: date and winner's party, no counts. GERDA starts in 2019. |
| `saarland_direct_2004_2014.csv` | 23 | Direct elections held in 2004, 2009 and 2014, with counts |

## Decided by Vincent on 17 December (pull request 16)

1. **NRW crosswalk:** now built from the official reports "Die Wohnbevölkerung der Gemeinden Nordrhein-Westfalens" (Statistische Berichte A I 2, 1969 to 1975). Nothing in it comes from Wikipedia any more. 26 of the 1969 codes in `nrw_councils_1969_1989.csv` changed as well.
2. **Split municipalities:** the new column `weight` is the share of the 1969 unit's population that ended up in each municipality of 1975. It includes the ceded parts that were only text in `other_losses` (Kempen to Krefeld: 11,781 of 41,191 inhabitants, weight 0.286). The columns `part` and `other_losses` are gone. To harmonize counts, multiply by `weight` and sum by `ags_1975`.
3. **`bayern_2020_lists.csv`:** included, with labels that contain a person's name replaced by "Wählergruppe" (two labels).

## Names

No candidate names are in the tables. Surnames used as party labels are replaced by the type of list ("Einzelbewerber", "Wählergruppe", "FWG"; "EB" and "EV" in Sachsen, as the source writes them). The Berlin columns for direct candidates without a party are summed. The raw RLP and Sachsen files name losing candidates and must not be committed.

[DETAILS.md](DETAILS.md) has the checks, the known problems, and the sources.
