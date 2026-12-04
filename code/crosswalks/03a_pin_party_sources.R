# Pin the German rows of ParlGov and PolPaL used by 03_partycodes.R
# Vincent Heddesheimer, 2026-12-04
#
# Reads full downloads kept outside the repository and writes the German subsets
# to data/crosswalks/raw/. Values are copied as text, unchanged. Only needed when
# the sources are updated; 03_partycodes.R reads the subsets.
#
#   PARLGOV_VIEW_PARTY  path to ParlGov's view_party.csv (2024 release,
#                       Harvard Dataverse doi:10.7910/DVN/2VZ5ZC, datafile 10437089)
#   POLPAL_DIR          folder of a PolPaL download (PolPaL_entities.csv and
#                       entries/PolPaL_entries_parlgov-*-2024.csv)
# See the README in each output folder for checksums.

pacman::p_load(tidyverse, here)
here::i_am("code/crosswalks/03a_pin_party_sources.R")

read_text <- function(f) read_csv(f, col_types = cols(.default = col_character()), na = character())

# ParlGov: Germany rows of view_party
parlgov_file <- Sys.getenv("PARLGOV_VIEW_PARTY")
if (nzchar(parlgov_file)) {
  parlgov_de <- read_text(parlgov_file) %>% filter(country_name == "Germany")
  stopifnot(nrow(parlgov_de) > 0, !anyDuplicated(parlgov_de$party_id))
  write_csv(parlgov_de, here("data", "crosswalks", "raw", "parlgov_2024", "view_party_germany.csv"), na = "")
}

# PolPaL: German entities, and PolPaL's links of German ParlGov parties
polpal_dir <- Sys.getenv("POLPAL_DIR")
if (nzchar(polpal_dir)) {
  out <- here("data", "crosswalks", "raw", "polpal_2026-12-04")
  has_deu <- function(x) vapply(strsplit(x, "||", fixed = TRUE), function(v) "DEU" %in% v, logical(1))
  read_text(file.path(polpal_dir, "PolPaL_entities.csv")) %>%
    filter(has_deu(countries)) %>%
    write_csv(file.path(out, "PolPaL_entities_DEU.csv"), na = "")
  bind_rows(
    read_text(file.path(polpal_dir, "entries", "PolPaL_entries_parlgov-parties-2024.csv")),
    read_text(file.path(polpal_dir, "entries", "PolPaL_entries_parlgov-elections-2024.csv"))
  ) %>%
    filter(countrycodePolpal == "DEU") %>%
    write_csv(file.path(out, "PolPaL_entries_parlgov-2024_DEU.csv"), na = "")
}
