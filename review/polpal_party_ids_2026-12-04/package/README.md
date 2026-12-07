# gerda package: party crosswalk with PolPaL IDs (for Hanno)

The party crosswalk in GERDA (`data/crosswalks/party_crosswalk.rds`) now has
PolPaL party IDs and a few ParlGov corrections. The package ships the old table as
`lookup_table` in `R/sysdata.rda` (115 rows x 22 columns, identical to the 2024
crosswalk). Nothing here has been applied to the gerda repository.

To update the package, from the root of the gerda repository:

1. `git apply <this folder>/gerda_party_crosswalk_polpal.patch`
   (roxygen text of `party_crosswalk()`, `man/party_crosswalk.Rd`, tests, NEWS,
   README). It applies cleanly to gerda `4fedbcf`.
2. `Rscript <this folder>/update_lookup_table.R <german_election_data>/data/crosswalks/party_crosswalk.rds`
   replaces `lookup_table` (121 rows x 25 columns) and keeps the four other objects
   in `sysdata.rda` unchanged, with xz compression as before.
3. `devtools::document()` and `devtools::test()`. The Rd file in the patch was made
   with roxygen2 8.0.0; regenerate it with your roxygen version if you prefer.

What changes for users:

- New destinations `polpal_id`, `polpal_id_earlier`, `polpal_id_since`, stored as
  doubles like the ParlGov IDs. The function fills unmatched names with
  `NA_real_`, so an integer column would have come back as integer or double
  depending on the input.
- Changed values: `dkp` is no longer the KPD (all ParlGov destinations now `NA`);
  `b90_gr` is ParlGov 255 (the 1990 East list), so its `left_right` changes from
  2.93 to 2.5. New ParlGov matches for `rep`, `dvu`, `bfb`, `bp`, `familie`,
  `graue`. Six new rows (the 2025 parties). All other ParlGov values unchanged.
- The patch also renames two destination groups in the help page. "External
  ideology scores" becomes "IDs in other datasets, as recorded by ParlGov":
  `cmp`, `ees`, `chess` etc. hold the party's IDs in those datasets (CDU `cmp` =
  41521), not scores. "Identifiers" becomes "ParlGov IDs", to set it apart from
  the PolPaL group.
- PolPaL is licensed under ODC-By 1.0, which requires attribution. The patch adds
  an `@source` section with both citations. Consider adding PolPaL to
  `inst/CITATION` or the README as well.

Checked in a scratch clone of gerda `4fedbcf` with the patch and the new
`sysdata.rda` (SHA-256 `8d615481…`): `devtools::test(filter = "party_crosswalk")`
passes, the three examples run, and `tools::checkRd()` reports nothing. A full
`R CMD check` was not run.
