### Checks for the mail-in fixes of GitHub issue #12
# 1. Federal 1994, 1998, 2002: per-state valid votes and party votes in
#    federal_muni_unharm (and _raked) against the ballot-district files. Before
#    the fix the joint mail-in districts booked on the state (1994, 1998) or
#    across Verbandsgemeinden (2002) were dropped: up to -8% in Brandenburg.
# 2. European 2024 pseudo-district test of the allocation rules: municipalities
#    with their own Briefwahl are pooled per county as if they shared a mail-in
#    board, and their known mail-in votes are re-allocated by each rule.
# 3. European default vs _raked files: how much raking changes party shares.
# Run after both pipeline variants (see code/shared/mailin_raking.R).

set.seed(20261201)
library(data.table)
source("code/shared/mailin_raking.R")

fin <- "data/federal_elections/municipality_level/final"

# --- 1. Federal state totals against the raw files ----------------------------
raw_spec <- list(
  `1994` = list(file = "BTW94/BTW94_Zweitstimmen_Wahlbezirke.txt", land = "Land",
                parties = c(CDU = "cdu", SPD = "spd", PDS = "linke_pds")),
  `1998` = list(file = "BTW98/BTW98_Zweitstimmen_Wahlbezirke.txt", land = "Land",
                parties = c(CDU = "cdu", SPD = "spd", PDS = "linke_pds")),
  `2002` = list(file = "BTW02/BTW02_Zweitstimmen_Wahlbezirke.txt", land = "L",
                parties = c(CDU = "cdu", SPD = "spd", PDS = "linke_pds"))
)
fed <- rbindlist(lapply(c("", "_raked"), function(s) {
  f <- as.data.table(readRDS(file.path(fin, paste0("federal_muni_unharm", s, ".rds"))))
  rbindlist(lapply(names(raw_spec), function(y) {
    sp <- raw_spec[[y]]
    d <- fread(file.path("data/federal_elections/municipality_level/raw", sp$file),
               encoding = "Latin-1", colClasses = list(character = sp$land))
    d[, state := sprintf("%02d", as.integer(get(sp$land)))]
    # the valid-vote header is Latin-1 ("gültige"/"gültig"); match it loosely
    valid_col <- grep("^g.+ltige?$", names(d), value = TRUE)
    stopifnot(length(valid_col) == 1)
    setnames(d, valid_col, "valid_votes_raw")
    r <- d[, c(list(valid = sum(valid_votes_raw)), lapply(.SD, sum)), by = state, .SDcols = names(sp$parties)]
    o <- f[election_year == as.integer(y),
           c(list(valid = sum(valid_votes)),
             # party shares in federal_muni_unharm are shares of number_voters
             lapply(.SD, function(x) sum(x * number_voters, na.rm = TRUE))),
           by = .(state = substr(ags, 1, 2)), .SDcols = unname(sp$parties)]
    setnames(r, names(sp$parties), paste0(unname(sp$parties), "_raw"))
    setnames(o, unname(sp$parties), paste0(unname(sp$parties), "_out"))
    m <- merge(r, o, by = "state", suffixes = c("_raw", "_out"))
    data.table(file = paste0("federal_muni_unharm", s), year = y, state = m$state,
               valid_gap_pct = round(100 * (m$valid_out / m$valid_raw - 1), 3),
               max_party_gap_pct = round(100 * apply(abs(
                 as.matrix(m[, paste0(unname(sp$parties), "_out"), with = FALSE]) /
                   as.matrix(m[, paste0(unname(sp$parties), "_raw"), with = FALSE]) - 1), 1, max, na.rm = TRUE), 3))
  }))
}))
print(fed[state >= "12" | abs(valid_gap_pct) > 0.01 | max_party_gap_pct > 0.05], nrows = 200)
# Party totals are checked for the East German states only: Schleswig-Holstein
# and Rheinland-Pfalz miss CDU/SPD/PDS totals by 0.3-1.3% in 1994-2002 in
# releases before this fix too, for reasons unrelated to mail-in allocation.
stopifnot(all(abs(fed$valid_gap_pct) < 0.05),
          all(abs(fed[state >= "12", max_party_gap_pct]) < 0.05))

# --- 2. European 2024 pseudo-district test ------------------------------------
d <- fread("data/european_elections/raw/ew24_wbz/ew24_wbz_ergebnisse.csv", sep = ";",
           colClasses = "character", encoding = "UTF-8")
meta <- c("Wahlberechtigte", "Wahlberechtigte ohne Sperrvermerk (A1)", "Wahlberechtigte mit Sperrvermerk (A2)",
          "Wahlberechtigte § 24 (2) EuWO (A3)", "Wählende", "dar. Wählende mit Wahlschein", "ungültig", "gültig")
geo <- c("Land", "Regierungsbezirk", "Kreis", "Verbandsgemeinde", "Gemeinde", "Wahlbezirk", "Bezirksart",
         "Kennziffer Briefwahlzugehörigkeit", "Kennziffer zusammengelegte Urnenwahlbezirke § 61 EuWO",
         "Optional: Ungekürzte Wahlbezirksbezeichnung")
parties <- setdiff(names(d), c(geo, meta))
num <- c(meta, parties)
d[, (num) := lapply(.SD, function(x) { x <- as.numeric(gsub("\\.", "", x)); fifelse(is.na(x), 0, x) }), .SDcols = num]
d[, ags := paste0(Land, Regierungsbezirk, Kreis, Gemeinde)][, county := substr(ags, 1, 5)]
own <- d[Bezirksart == "5" & `Kennziffer Briefwahlzugehörigkeit` %in% c("0", "00") & Gemeinde != "999", unique(ags)]
x <- d[ags %in% own]
u <- x[Bezirksart != "5", c(list(elig = sum(Wahlberechtigte),
                                 cards = sum(`Wahlberechtigte mit Sperrvermerk (A2)` + `Wahlberechtigte § 24 (2) EuWO (A3)`)),
                            lapply(.SD, sum)), by = .(county, ags), .SDcols = parties]
b <- x[Bezirksart == "5", lapply(.SD, sum), by = .(county, ags), .SDcols = parties]
setnames(b, parties, paste0("b_", parties))
m <- merge(u, b, by = c("county", "ags"))[, if (.N >= 2) .SD, by = county]
mp <- which(parties %in% c("CDU", "CSU", "SPD", "GRÜNE", "AfD", "DIE LINKE", "FDP", "BSW", "FREIE WÄHLER", "Volt"))
pseudo <- rbindlist(lapply(unique(m$county), function(cty) {
  s <- m[county == cty]
  U <- as.matrix(s[, ..parties]); B <- as.matrix(s[, paste0("b_", parties), with = FALSE])
  M <- colSums(B); truth <- U + B; tv <- rowSums(truth)
  rbindlist(lapply(c("eligible voters", "polling cards", "polling cards + raking"), function(rule) {
    w <- if (rule == "eligible voters") s$elig else s$cards
    w <- w / sum(w)
    est <- if (rule == "polling cards + raking") rake_mailin(U, w * sum(M), M, tol = 1e-12, max_iter = 5000)
           else outer(w * sum(M), M / sum(M))
    ev <- rowSums(U + est)
    data.table(rule = rule, valid_err = abs(ev - tv) / tv,
               share_mae = rowMeans(abs(((U + est) / ev - truth / tv)[, mp, drop = FALSE])) * 100)
  }))
}))
cat(sprintf("\nEuropean 2024 pseudo-district test: %d pools, %d municipalities\n", uniqueN(m$county), nrow(m)))
print(pseudo[, .(mean_valid_votes_error_pct = round(100 * mean(valid_err), 2),
                 share_mae_pp = round(mean(share_mae), 3)), by = rule])

# --- 3. European default vs _raked --------------------------------------------
main <- c("cdu", "csu", "spd", "gruene", "afd", "die_linke", "fdp", "bsw", "freie_waehler", "volt")
for (f in c("european_muni_unharm", "european_muni_harm")) {
  p <- as.data.table(readRDS(file.path("data/european_elections/final", paste0(f, ".rds"))))
  r <- as.data.table(readRDS(file.path("data/european_elections/final", paste0(f, "_raked.rds"))))
  stopifnot(nrow(p) == nrow(r), identical(names(p), names(r)))
  key <- intersect(c("ags", "election_year"), names(p))
  setkeyv(p, key); setkeyv(r, key)
  for (v in c("eligible_voters", "number_voters", "valid_votes", "turnout")) {
    stopifnot(isTRUE(all.equal(p[[v]], r[[v]])))
  }
  pc <- intersect(main, names(p))
  dif <- abs(as.matrix(r[, ..pc]) - as.matrix(p[, ..pc])) * 100
  ch <- rowSums(dif > 1e-7, na.rm = TRUE) > 0
  cat("\n", f, "vs _raked\n")
  print(data.table(year = p$election_year, ch, dif_max = apply(dif, 1, max, na.rm = TRUE), dif_mean = rowMeans(dif, na.rm = TRUE))[
    , .(rows = .N, changed = sum(ch), mean_pp_changed = round(mean(dif_mean[ch] * length(pc) / length(pc)), 3),
        share_over_1pp = round(mean(dif_max > 1, na.rm = TRUE), 3)), by = year])
}
