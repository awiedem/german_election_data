### Compare the proportional and raked joint mail-in allocations (issue #10)
# Reads the default federal files and their _raked versions and reports, by
# election year, how much the raked allocation changes municipal results.
# Run after both pipeline variants (see code/shared/mailin_raking.R).
# Writes data/federal_elections/municipality_level/additional/federal_mailin_raking_comparison.csv.

set.seed(20261201)
library(data.table)

fin <- "data/federal_elections/municipality_level/final"
main <- c("cdu_csu", "spd", "gruene", "fdp", "linke_pds", "afd", "bsw")
keys <- c("ags", "election_year")
same_cols <- c("eligible_voters", "number_voters", "valid_votes", "invalid_votes", "turnout")

compare <- function(file) {
  p <- as.data.table(readRDS(file.path(fin, paste0(file, ".rds"))))
  r <- as.data.table(readRDS(file.path(fin, paste0(file, "_raked.rds"))))
  stopifnot(nrow(p) == nrow(r), identical(names(p), names(r)))
  setkeyv(p, keys); setkeyv(r, keys)
  stopifnot(identical(p$ags, r$ags), identical(p$election_year, r$election_year))
  for (v in intersect(same_cols, names(p))) {
    d <- max(abs(p[[v]] - r[[v]]), na.rm = TRUE)
    if (d > 1e-9) stop(file, ": ", v, " differs between methods (max ", d, ")")
  }
  parties <- intersect(main, names(p))
  dif <- as.matrix(r[, ..parties]) - as.matrix(p[, ..parties])
  joint <- if ("unique_mailin" %in% names(p)) p$unique_mailin == 0 else rep(TRUE, nrow(p))
  changed <- rowSums(abs(dif) > 1e-9, na.rm = TRUE) > 0
  out <- rbindlist(lapply(split(seq_len(nrow(p)), p$election_year), function(i) {
    a <- abs(dif[i, , drop = FALSE]) * 100
    ch <- changed[i]
    am <- a[ch, , drop = FALSE]
    sdp <- function(d, rows) mean(apply(as.matrix(d[rows, ..parties]), 2, sd, na.rm = TRUE), na.rm = TRUE) * 100
    data.table(
      file = file,
      election_year = p$election_year[i[1]],
      n_rows = length(i),
      n_joint = sum(joint[i], na.rm = TRUE),
      n_changed = sum(ch),
      mae_pp_changed = if (any(ch)) round(mean(am, na.rm = TRUE), 3) else 0,
      p95_pp_changed = if (any(ch)) round(quantile(am, 0.95, na.rm = TRUE), 3) else 0,
      max_pp = round(max(a, na.rm = TRUE), 2),
      share_changed_over_1pp = round(mean(apply(a, 1, max, na.rm = TRUE) > 1, na.rm = TRUE), 4),
      sd_main_pp_prop = if (any(ch)) round(sdp(p, i[ch]), 3) else NA,
      sd_main_pp_raked = if (any(ch)) round(sdp(r, i[ch]), 3) else NA,
      share_incongruent_prop = if ("flag_total_votes_incongruent" %in% names(p)) round(mean(p$flag_total_votes_incongruent[i], na.rm = TRUE), 4) else NA,
      share_incongruent_raked = if ("flag_total_votes_incongruent" %in% names(r)) round(mean(r$flag_total_votes_incongruent[i], na.rm = TRUE), 4) else NA
    )
  }))
  # Party vote counts per county and year are preserved up to rounding
  if ("county" %in% names(p)) {
    cnt <- function(d) d[, lapply(.SD, function(s) sum(s * valid_votes, na.rm = TRUE)),
                         by = .(county, election_year), .SDcols = parties]
    cp <- cnt(p); cr <- cnt(r)
    dev <- as.matrix(cr[, ..parties]) - as.matrix(cp[, ..parties])
    rel <- abs(dev) / pmax(as.matrix(cp[, ..parties]), 1)
    cat(sprintf("%s: county-party vote counts, max abs diff %.1f votes, max relative diff %.5f\n",
                file, max(abs(dev), na.rm = TRUE), max(rel, na.rm = TRUE)))
  }
  out
}

res <- rbindlist(lapply(c("federal_muni_unharm", "federal_muni_harm_21", "federal_muni_harm_25"), compare))
print(res, nrows = 200)
fwrite(res, "data/federal_elections/municipality_level/additional/federal_mailin_raking_comparison.csv")

# Persistence check on 2025 boundaries: correlation of AfD shares 2021 -> 2025
# and SD of the 2021 -> 2025 change, among small municipalities
h <- lapply(c("", "_raked"), function(s) as.data.table(readRDS(file.path(fin, paste0("federal_muni_harm_25", s, ".rds")))))
for (k in 1:2) {
  w <- dcast(h[[k]][election_year %in% c(2021, 2025)], ags ~ election_year, value.var = "afd")
  setnames(w, c("ags", "y21", "y25"))
  small <- h[[k]][election_year == 2025 & eligible_voters < 2000, ags]
  ws <- w[ags %in% small & !is.na(y21) & !is.na(y25)]
  cat(sprintf("%s: AfD 2021-2025, municipalities < 2000 eligible (n = %d): cor %.4f, SD of change %.3f pp\n",
              c("proportional", "raked")[k], nrow(ws), cor(ws$y21, ws$y25), sd(ws$y25 - ws$y21) * 100))
}
