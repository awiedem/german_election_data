# ParlGov 2024 release: German parties

`view_party_germany.csv` holds the 59 rows of ParlGov's `view_party` table with
`country_name == "Germany"`, with every column and value as published. It is the
ParlGov input of `code/crosswalks/03_partycodes.R` (party names, families,
positions and IDs in other datasets).

- **Source:** Döring, Holger, Constantin Huber and Philip Manow. ParlGov 2024
  release. Harvard Dataverse, doi:10.7910/DVN/2VZ5ZC, file `view_party.csv`
  (datafile 10437089), downloaded 2026-09-28.
- **Full file** (not in the repository): SHA-256
  `e8368a513046218aaa43301fa3db0073ad1f7e47ba25266e34f5b6acafd21371`, 258,195 bytes.
- **Subset:** written by `code/crosswalks/03a_pin_party_sources.R`; SHA-256
  `66b245bc2b8eeb2d2ea04769a00c5ce258cadee640eb7f2ab0a736ccde6d441a` as written
  (line endings may differ after a git checkout).

This is the version behind the crosswalk of December 2024: it reproduces the
ParlGov values of all its 24 linked rows. The live Dataverse file has changed
since (AfD `left_right` 8.8 instead of 8.7), so the script reads this subset instead of downloading it.
