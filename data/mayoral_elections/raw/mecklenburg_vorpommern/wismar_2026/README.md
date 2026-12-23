# Wismar, Bürgermeisterwahl 12.04.2026 / Stichwahl 26.04.2026

Wismar is a große kreisangehörige Stadt (AGS 13074087); the LAIV-MV publishes no
results PDF for this election, and the Landeswahlleitung's overview workbook
(`../landeswahlleitung_2026-10-12/`) lists only the top two candidates. The
official results come from the Hansestadt Wismar (Gemeindewahlleiterin):

| File | Content | SHA-256 |
|---|---|---|
| `2026_BgmWahl_Wismar_Hauptwahl_Bekanntmachung.pdf` | Öffentliche Bekanntmachung des endgültigen Wahlergebnisses, 12.04.2026 (8 Bewerber); https://www.wismar.de/loadDocument.phtml?FID=4176.974.1&Ext=PDF | `488ceb84ee5cfc9396d858079a9229c37507e8b07fed4853ef23e52c3ece2295` |
| `2026_BgmWahl_Wismar_Stichwahl_Bekanntmachung.txt` | text of the Bekanntmachung of the Stichwahl result, 26.04.2026 (web page, URL inside) | |
| `wismar_2026_official.csv` | both rounds transcribed in `mv_parsed.csv`'s schema; `00_mv_parse.py` appends it after checking that the candidate votes add up to the valid votes and valid + invalid = voters | |

Retrieved 2026-10-12. Both rounds add up exactly (19 244 and 17 274 valid votes).

The three files are not in git since 2026-12-22: they name the losing
candidates, who are named in GERDA's restricted twin only (Vincent's decision for
all 2026 elections). `00_mv_parse.py` needs them on disk; a clone builds the
public files from the tracked copy `../mv_parsed_public.csv`.
Elected: Junge, Frank Michael (SPD), 68.2 % in the runoff.
