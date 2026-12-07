# PolPaL snapshot of 2026-12-04: German parties

PolPaL (Political Party Links) is the GESIS successor to Party Facts. It gives each
party one ID, which is the Party Facts ID where Party Facts has the party, and
links rows of other party datasets (ParlGov, MARPOR, CHES and others) to it.
These files are the PolPaL input of `code/crosswalks/03_partycodes.R`.

| File | Rows | Content |
|---|---|---|
| `PolPaL_entities_DEU.csv` | 98 | Rows of `PolPaL_entities.csv` whose `countries` include `DEU`: ID, names, type, Wikipedia and Wikidata |
| `PolPaL_entries_parlgov-2024_DEU.csv` | 427 | German rows of PolPaL's ParlGov 2024 parties and elections files: each ParlGov party (and election) with the PolPaL ID it links to, and the link's start and end years |

- **Source:** https://polpal.org, public download endpoints
  (`https://polpal.org/api/downloads/...`), downloaded 2026-12-04. PolPaL has no
  versioned release or DOI yet; this is a snapshot of the live database.
- **Citation:** Bederke, P., & Kaftan, L. (2026). *PolPaL - Political Party Links
  (2026-12-04)*. https://polpal.org
- **Licence:** data under the Open Data Commons Attribution License (ODC-By 1.0).
  Attribution is required: cite PolPaL as above when using these files or the
  `polpal_id` columns of the party crosswalk.
- **Subsets:** written by `code/crosswalks/03a_pin_party_sources.R`, values copied
  as text. SHA-256 of the full downloads (not in the repository):
  - `PolPaL_entities.csv`: `ed5070a3bd814d405fdd39181cbdc2a90cdeefabaf29f0e3dd80e4db23e36980`
  - `entries/PolPaL_entries_parlgov-parties-2024.csv`: `042b23ffe1e8c2e0e0b0b78bd619f15808574fd1c00698f50fd446be0f3a39cc`
  - `entries/PolPaL_entries_parlgov-elections-2024.csv`: `9df15fec3d751031cbe9332bc4aad541c2c3b7c4de1cdebe22d332e80f095060`
- SHA-256 of the subsets as written (line endings may differ after a git checkout):
  - `PolPaL_entities_DEU.csv`: `daf6c572a51d08ed7bc92115e60b455a400d5f85a4b15273fa12b4378ffb1bd5`
  - `PolPaL_entries_parlgov-2024_DEU.csv`: `7e62506f90266d911ea61ab7dabdbf3a69f387aa8f951259fcd8fc7dfecd5f48`

Several German entities (DKP 9629, Die Grauen – Für alle Generationen 9630,
Volt 9943, Team Todenhöfer 9944 and the minor parties 10079–10098) had no public
dataset row linked to them on the download date.
