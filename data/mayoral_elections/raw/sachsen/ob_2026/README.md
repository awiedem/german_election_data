# Sachsen 2026: Oberbürgermeisterwahlen not yet in the Bürgermeisteratlas

Added 2026-12-22. The Bürgermeisteratlas of the Statistisches Landesamt
(edition 2001-2025) ends with 2025. Seven Große Kreisstädte elected their
Oberbürgermeister in 2026; their results are transcribed by hand from the
cities' own result documents into `sn_ob_2026_transcribed.csv`, which
`code/mayoral_elections/sn_ob_2026.R` reads (sourced by the Sachsen blocks of
01 and 01b). Replace these rows with the atlas once its 2026 edition appears.

## Table

One row per candidate and round: `ags`, `ags_name` (as in the atlas),
`election_date`, `round` (a second Wahlgang is `stichwahl`), `status` (the
atlas's VE = first round that needs a second Wahlgang, EE = final),
`eligible_voters`, `number_voters`, `invalid_votes`, `valid_votes`, `person`
(links a second-round candidate to the same person's first-round row),
`party` (Wahlvorschlag), `candidate_name`, `candidate_votes`, `source_file`.

Names: only the elected person is named, as "Surname, Given name". Losing party
candidates are unnamed, as in the atlas. The atlas also names losing
Einzelbewerber and write-in persons; here they stay unnamed until Vincent
decides (their Wahlvorschlag, which carries the person's surname, is entered as
the list type `EB` or `EV`). `sn_ob_2026.R` stops unless every round's
candidate votes add up to its valid votes, voters equal valid plus invalid
votes, every date is a Sunday, a first round without an absolute majority has
its second round and every second-round candidate stood in the first round.

## Sources

Copies in `sources/` (gitignored: they name losing candidates, and the
Hohenstein-Ernstthal notice prints addresses). Retrieved 2026-12-22.

| Gemeinde | rounds | document | URL | SHA-256 |
|---|---|---|---|---|
| Aue-Bad Schlema 14521035 | 10.05., 07.06.2026 | endgültige Ergebnisse, 1. and 2. Wahlgang (PDF) | https://www.aue-badschlema.de/de/datei/anzeigen/id/89107,33/gesamtergebnis_aue-bad_schlema_endgueltig_1_wahlgang_obm.pdf ; https://www.aue-badschlema.de/de/datei/anzeigen/id/89106,33/gesamtergebnis_aue-bad_schlema_endgueltig_2_wahlgang_obm.pdf | `68166f3bb949c8bc63e7a9afe6ab0ae00e660bd12efd4e6ef5b494ffb0affa89` ; `610234d277494a531bb49ab77fcec0395b48d0abe7deb5303a2802ff9ac68afc` |
| Döbeln 14522080 | 10.05.2026 | city result app, data file (Endergebnis, status endgültig, 22 of 22 districts, Stand 18.05.2026) | https://www.doebeln.de/ftp/wahlen/wahlen/APP/bw2026.js | `aae5dd1d3bfede17be138773a45295433f4838f503a555d10c7a71a63805f80d` |
| Oelsnitz/Vogtl. 14523300 | 22.03.2026 | Wahlamt result page (Endergebnis) | https://www.oelsnitz.de/wahlen/OB2026/ | `4762d38a19172e529a232c2e3b4d3f2de544ec73aacd769e65c8ff05e41abd4d` |
| Hohenstein-Ernstthal 14524120 | 06.09.2026 | Amtsblatt-Sonderausgabe 09/2026, Bekanntmachung des Ergebnisses (Gemeindewahlausschuss) | https://hohenstein-ernstthal.de/fileadmin/user_upload/pdf/amtsblatt/2026-09_Wahl-HOT-Amtsblatt.pdf | `ebd12c2afda84e698d5f312ede01912d499bfd24831199bb7381ccb97bc98e98` |
| Werdau 14524300 | 10.05.2026 | Öffentliche Bekanntmachung des Wahlergebnisses (Gemeindewahlausschuss, 12.05.2026) | https://www.werdau.de/de/_wahlen.html | `74702f3473562f00ef9e97242a556371a351be9615f0fb24300f878e1300401d` |
| Görlitz 14626110 | 10.05., 31.05.2026 | Wahlergebnis 1. and 2. Wahlgang (Stadtverwaltung, SB Wahlen/Statistik) | https://www.goerlitz.de/uploads/Wahl2026/Ergebnisse_OBW2026_Homepage.pdf | `b1638d433bd173f038d26d851bb21db11b67d18df75522b65d36fedfab63aa32` |
| Görlitz (Wahlvorschläge) | | Sonderamtsblatt 2, Bekanntmachung der zugelassenen Wahlvorschläge | https://www.goerlitz.de/uploads/04-Aktuelles-Dokumente/Amtsblatt/Amtsblatt2026/Sonderamtsblatt_2.pdf | `c6581ac2e12396a966347147fa7c661a94631403e64702ac08299f3e0b6ef178` |
| Coswig 14627010 | 04.10.2026 | city result page (Endergebnis) | https://www.coswig.de/files/coswig/rathaus/stadtpolitik/wahlen/obm-wahl2026/ergebnisse.html | `23f6172fe856caffb03670ff0f3ac9eee432dc8a47211366116aca57eb92e79b` |

Gaps kept as gaps:

- **Aue-Bad Schlema**: the official result reports print the candidates'
  names but no Wahlvorschlag, so `party` is empty for all five (the MV Parchim
  2022 precedent: not filled from the press).
- **Dippoldiswalde 14628060** (10.05.2026) is left out: the city published the
  admitted Wahlvorschläge (`sources/dippo_wahlen.html`, SHA-256
  `b4a6845306db784e34794ea33ab68a91ed544c7f0cc93f2ff5f07337a9b1a2df`), but its
  result portal (wahlen.dippoldiswalde.de) showed only a placeholder on
  2026-12-22, and no official count was found.

Licence: none of the documents prints a usage or reproduction clause (searched
for Nachdruck, Vervielfältigung, Quellenangabe, Copyright, ©; the web pages
carry only the portal vendor's or the Wahlamt's © line and photo credits).
