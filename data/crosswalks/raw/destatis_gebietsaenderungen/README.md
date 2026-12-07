# Destatis: Gebietsänderungen der Gemeinden

`gebietsaenderungen_2010.xlsx` is the Destatis list "Gebietsänderungen vom 01.01. bis 31.12.2010" from the Gemeindeverzeichnis (published April 2011), downloaded unchanged on 1 December 2026. `_source_manifest.csv` gives the URL, retrieval time, size and SHA-256.

One row per change: dissolved or ceding Gemeinde (AGS, name), type of change (1 = Auflösung, 2 = Teilausgliederung, 3 = Schlüsseländerung, 4 = Namensänderung), area and population moved, receiving or new Gemeinde (AGS, name), and the legal and statistical effective dates.

Used by `code/municipality_elections/00_st_2009_same_territory.R` to find which Sachsen-Anhalt Gemeinden were merged on 01.01.2010 into the Gemeinden that elected a new council in late 2009. The 2009 list is not on the Destatis site (the URL returns 404), so mergers that took effect during 2009 are found another way; see that script.
