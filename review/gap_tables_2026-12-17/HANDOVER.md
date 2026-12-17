# Tables for coverage gaps, 17 December 2026

From Hanno, for the integrator. This folder adds 16 tables and the scripts that built them. It changes no file in `data/` or `code/`. None of the rows is in `main` yet (checked against `municipal_unharm` and `mayoral_unharm` on 17 December), except that the two seat tables belong to election rows GERDA already has.

Suggested order: `recent/` first, because these tables fit the existing files; `historical/` second.

## recent/

| Table | Rows | What it adds |
|---|---|---|
| `rlp_2024_councils.csv` | 755 | Gemeinderat RLP 2024, votes and seats. GERDA ends in 2019 (TODO.md item "RLP 2024 specifically"). Only municipalities that voted by list; 1,544 units used Mehrheitswahl and have no published result. |
| `rlp_2024_mayors.csv` | 1,749 | Ortsbürgermeister in 1,715 municipalities, 9 June 2024, plus 34 runoffs |
| `sachsen_2024_seats.csv` | 418 | Council seats per party; GERDA has the votes but no seats |
| `bayern_2020_seats.csv` | 2,031 | Council seats per party, kreisangehörige Gemeinden; GERDA has only the total |
| `sachsen_mayors_2025.csv` | 39 | Mayoral elections of 2025 |
| `berlin_agh_2026.csv` | 26 | Abgeordnetenhaus, 20 September 2026, 12 Bezirke and Land, both votes |
| `mv_ltw_2026_gemeinden.csv` | 1,598 | Landtag, 20 September 2026, both votes, 724 Gemeinden and 75 postal-vote rows |

## historical/

| Table | Rows | What it adds |
|---|---|---|
| `nrw_councils_1969_1989.csv` | 3,035 | City, municipal and Kreis councils in 1969, 1975, 1979, 1984, 1989: votes and seats. GERDA starts in 1994. |
| `nrw_crosswalk_1969_1975.csv` | 1,503 | The 1,274 municipalities and cities of 1969 linked to their successors of 1975 and 1979 |
| `nrw_mayors_1999_2004.csv` | 746 | Bürgermeister in kreisangehörige Gemeinden: party and share of the person elected, no vote counts. GERDA starts in 2009. |
| `nrw_ob_landrat_1999_2004.csv` | 153 | Oberbürgermeister and Landrat with counts, one row per round |
| `bw_councils_1975_1984.csv` | 3,311 | Gemeinderat BW 1975, 1980, 1984: votes and seats. GERDA starts in 1989. |
| `sh_councils_1974_1982.csv` | 3,434 | Councils SH 1974, 1978, 1982: seats. Votes only for the four kreisfreie Städte. |
| `sh_kreiswahl_1974_1982.csv` | 3,422 | Votes per municipality in the Kreiswahl of the same days |
| `saarland_winners_1994_2004.csv` | 70 | Direct elections: date and winner's party, no counts. GERDA starts in 2019. |
| `saarland_direct_2004_2014.csv` | 23 | Direct elections held in 2004, 2009 and 2014, with counts |

## Please decide

1. **Is the Wikipedia source acceptable for the NRW crosswalk?** The 1969 volume prints no AGS. Codes and successors come from the German Wikipedia lists of all NRW municipalities (CC BY-SA), checked against the volumes. If not, the crosswalk and the 1969 codes stay out and the other tables are unaffected.
2. **How should split municipalities be weighted?** 193 of the 1,274 units of 1969 were divided among several successors. They hold 5.7% of eligible voters. The table marks the larger part but has no population weights.
3. **Do you want `bayern_2020_lists.csv`** (votes and seats for all 8,002 lists)? I left it out because some list labels contain surnames, and the LfStat declined redistribution of candidate-list contents.

## Names

No candidate names are in the tables. Surnames used as party labels are replaced by the type of list ("Einzelbewerber", "Wählergruppe", "FWG"; "EB" and "EV" in Sachsen, as the source writes them). The Berlin columns for direct candidates without a party are summed. The raw RLP and Sachsen files name losing candidates and must not be committed.

[DETAILS.md](DETAILS.md) has the checks, the known problems, and the sources.
