# One-off: apply three fixes to the published files without a full rebuild.
#   Rscript --vanilla code/checks/fix_published_columns_2026-12.R   (from the repository root)
#   federal_muni_harm_21*  drop `ags_21`, which is NA in every row
#   ags_crosswalks         `ags` as 8-character string instead of number
#   state_harm             drop the rows without `ags`, one empty row per year
# The first two fixes are also in the build scripts (02_federal_muni_harm_21.R,
# 01_ags_crosswalk.R). The legacy state_harm is no longer built from scratch:
# 02_state_harm.R stops at its mapping audit, and rebuild_bb_legacy.R starts from
# the published file.
# Each .csv must first be reproduced exactly from its .rds; otherwise nothing is written.
# Afterwards re-export the Excel files: python3 code/export_excel.py

library(data.table)
library(readr)

drop_ags_21 <- function(d) {
  stopifnot("ags_21" %in% names(d), all(is.na(d$ags_21)))
  d[, setdiff(names(d), "ags_21")]
}
ags_to_character <- function(d) {
  stopifnot(is.numeric(d$ags), !anyNA(d$ags))
  new <- sprintf("%08.0f", d$ags)
  stopifnot(all(nchar(new) == 8), all(as.numeric(new) == d$ags))
  d$ags <- new
  d
}
drop_empty_rows <- function(d) {
  x <- d[is.na(d$ags), ]
  counts <- c("eligible_voters", "number_voters", "valid_votes", "total_vote_share")
  other <- setdiff(names(d), c(counts, "election_year", "flag_unsuccessful_naive_merge",
                               "flag_total_votes_incongruent"))
  stopifnot(nrow(x) > 0, all(x[counts] == 0), all(is.na(x[other])))
  d[!is.na(d$ags), ]
}

fed <- "data/federal_elections/municipality_level/final/federal_muni_harm_21"
jobs <- list(
  list(stem = fed, fix = drop_ags_21, scipen = 999),
  list(stem = paste0(fed, "_proportional"), fix = drop_ags_21, scipen = 999),
  list(stem = paste0(fed, "_raked"), fix = drop_ags_21, scipen = 999),
  list(stem = "data/crosswalks/final/ags_crosswalks", fix = ags_to_character, scipen = 999),
  list(stem = "data/state_elections/final/state_harm", fix = drop_empty_rows, scipen = 0)
)
only <- commandArgs(trailingOnly = TRUE) # optional: file names without extension
if (length(only)) jobs <- Filter(function(j) basename(j$stem) %in% only, jobs)
stopifnot(length(jobs) > 0)

md5 <- function(f) unname(tools::md5sum(f))
for (j in jobs) {
  options(scipen = j$scipen)
  rds <- paste0(j$stem, ".rds"); csv <- paste0(j$stem, ".csv")
  old <- read_rds(rds)
  tmp <- tempfile(fileext = ".csv")
  fwrite(old, tmp)
  if (md5(tmp) != md5(csv)) stop(csv, " is not what fwrite() gives for ", rds)
  new <- j$fix(old)
  # Every kept cell is unchanged, apart from the type of `ags` in the crosswalk.
  keep <- if (nrow(new) < nrow(old)) !is.na(old$ags) else rep(TRUE, nrow(old))
  same <- setdiff(names(new), if (is.numeric(old$ags)) "ags")
  stopifnot(identical(as.list(old[keep, same]), as.list(new[, same])))
  write_rds(new, rds, compress = "gz")
  fwrite(new, csv)
  cat(sprintf("%s: %d x %d -> %d x %d\n", basename(j$stem),
              nrow(old), ncol(old), nrow(new), ncol(new)))
}
