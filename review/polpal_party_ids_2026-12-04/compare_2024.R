# Before/after review of the party crosswalk (PolPaL IDs, ParlGov fixes), 2026-12-04
# Run from the repository root of the branch build:
#   Rscript <this file> <old crosswalk .rds> <new crosswalk .rds> <federal_muni_raw.rds> <out dir>
suppressMessages(pacman::p_load(dplyr, readr, tidyr, stringr, purrr))
a <- commandArgs(TRUE)
old <- readRDS(a[1]); new <- readRDS(a[2]); raw <- readRDS(a[3]); out <- a[4]
polpal <- read_csv("data/crosswalks/raw/polpal_2026-12-04/PolPaL_entities_DEU.csv",
                   col_types = cols(.default = "c")) %>% mutate(polpalId = as.integer(polpalId))
pname <- function(id) ifelse(is.na(id), NA, paste0(id, " ", polpal$nameShort[match(id, polpal$polpalId)]))

# 1. Columns
cat("Old rows", nrow(old), "cols", ncol(old), "; new rows", nrow(new), "cols", ncol(new), "\n")
cat("Columns added:", setdiff(names(new), names(old)), "; dropped:", setdiff(names(old), names(new)), "\n")
cat("Rows added:", setdiff(new$party_gerda, old$party_gerda), "; dropped:", setdiff(old$party_gerda, new$party_gerda), "\n")

# 2. ParlGov columns: unchanged wherever the ParlGov ID is unchanged
pg_cols <- setdiff(names(old), "party_gerda")
j <- inner_join(old, new, by = "party_gerda", suffix = c(".old", ".new"))
same_id <- j %>% filter(coalesce(party_id.old, -1) == coalesce(party_id.new, -1))
diff_cells <- map_int(pg_cols, function(cn) {
  x <- same_id[[paste0(cn, ".old")]]; y <- same_id[[paste0(cn, ".new")]]
  sum(!(is.na(x) & is.na(y)) & (is.na(x) != is.na(y) | x != y), na.rm = TRUE)
})
cat("Rows with unchanged ParlGov ID:", nrow(same_id), "; cells that differ:", sum(diff_cells), "\n")
stopifnot(sum(diff_cells) == 0)
changed <- j %>% filter(coalesce(party_id.old, -1) != coalesce(party_id.new, -1)) %>%
  transmute(party_gerda, parlgov_old = paste(party_id.old, party_name_short.old),
            parlgov_new = paste(party_id.new, party_name_short.new),
            family_old = family_name_short.old, family_new = family_name_short.new,
            left_right_old = left_right.old, left_right_new = left_right.new)
cat("\nParlGov IDs changed:\n"); print(as.data.frame(changed))

# 3. Votes per column (raw counts) and years
pr <- names(raw)[which(names(raw) == "cdu"):which(names(raw) == "zentrum")]
vv <- raw %>% group_by(election_year) %>% summarise(valid = sum(valid_votes), across(all_of(pr), ~ sum(.x, na.rm = TRUE)))
long <- vv %>% pivot_longer(all_of(pr), names_to = "party_gerda", values_to = "votes") %>% filter(votes > 0)
yrs <- long %>% group_by(party_gerda) %>% summarise(raw_years = paste(election_year, collapse = " "), raw_votes = sum(votes))

# 4. Full table
how <- function(r) {
  case_when(
    !is.na(r$party_id) & !is.na(r$polpal_id) & r$party_gerda %in% c("familie") ~ "ParlGov by ID; PolPaL by name (ParlGov party not linked in PolPaL)",
    r$party_gerda %in% c("graue", "die_grauen") ~ "ParlGov by ID (fits up to 2005 only); polpal_id_earlier through PolPaL's links of the ParlGov party; polpal_id (2017, 2021) by name",
    !is.na(r$party_id) & !is.na(r$polpal_id) ~ "ParlGov by ID; PolPaL through PolPaL's links of the ParlGov party",
    !is.na(r$party_id) ~ "ParlGov by ID; no PolPaL entity",
    !is.na(r$polpal_id) ~ "PolPaL by name, checked by hand",
    TRUE ~ "no ID"
  )
}
tab <- new %>%
  left_join(old %>% select(party_gerda, parlgov_id_2024 = party_id), by = "party_gerda") %>%
  left_join(yrs, by = "party_gerda") %>%
  transmute(party_gerda, raw_years, raw_votes,
            parlgov_id_2024, parlgov_id = party_id, parlgov_short = party_name_short,
            polpal = pname(polpal_id), polpal_earlier = pname(polpal_id_earlier), polpal_id_since,
            match = how(new))
write_csv(tab, file.path(out, "party_columns_ids.csv"), na = "")
cat("\nColumns with ParlGov ID: 2024", sum(!is.na(old$party_id)), "-> now", sum(!is.na(new$party_id)),
    "; with PolPaL ID:", sum(!is.na(new$polpal_id)), "of", nrow(new), "\n")
cat("Raw-file columns (", length(pr), "): ParlGov 2024", sum(pr %in% old$party_gerda[!is.na(old$party_id)]),
    "-> now", sum(pr %in% new$party_gerda[!is.na(new$party_id)]),
    "; PolPaL", sum(pr %in% new$party_gerda[!is.na(new$polpal_id)]), "\n")

# 5. Coverage per election: share of valid votes (raw counts) in columns with an ID
idcols <- function(cw, col) cw$party_gerda[!is.na(cw[[col]])]
cov <- vv %>% transmute(
  election_year,
  parlgov_2024 = rowSums(across(any_of(idcols(old, "party_id")))) / valid,
  parlgov_new = rowSums(across(any_of(idcols(new, "party_id")))) / valid,
  polpal_new = rowSums(across(any_of(idcols(new, "polpal_id")))) / valid,
  party_cols_sum = rowSums(across(all_of(pr))) / valid
) %>% mutate(across(-election_year, ~ round(100 * .x, 2)))
write_csv(cov, file.path(out, "coverage_by_election.csv"))
cat("\nCoverage (% of valid votes, raw counts):\n"); print(as.data.frame(cov))
