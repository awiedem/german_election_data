### Checks for the mail-in fixes of GitHub issue #12
# 1. Federal 1994, 1998, 2002: per-state valid votes and party votes in
#    federal_muni_unharm (and _proportional) against the ballot-district files. Before
#    the fix the joint mail-in districts booked on the state (1994, 1998) or
#    across Verbandsgemeinden (2002) were dropped: up to -8% in Brandenburg.
# 1b. Polling-card test of the 1994 and 1998 pools: mail-in voters of a pool
#    divided by the polling-card holders (A2 + A3) of its members.
# 1c. Federal 1983-1990 and 2005-2025: state party totals against the raw files.
# 2. European 2024 pseudo-district test of the allocation rules: municipalities
#    with their own Briefwahl are pooled per county as if they shared a mail-in
#    board, and their known mail-in votes are re-allocated by each rule.
# 3. European default (raked) vs _proportional files: how much raking changes
#    party shares.
# Run after both pipeline variants (see code/shared/mailin_raking.R).

set.seed(20261201)
library(data.table)
source("code/shared/mailin_raking.R")

fin <- "data/federal_elections/municipality_level/final"

# --- 1. Federal state totals against the raw files ----------------------------
raw_dir <- "data/federal_elections/municipality_level/raw"
raw_files <- c(`1994` = "BTW94/BTW94_Zweitstimmen_Wahlbezirke.txt",
               `1998` = "BTW98/BTW98_Zweitstimmen_Wahlbezirke.txt",
               `2002` = "BTW02/BTW02_Zweitstimmen_Wahlbezirke.txt")
# main parties: column in the final files -> candidate columns in the raw files
main_parties <- list(cdu = "CDU", csu = "CSU", spd = "SPD", fdp = "FDP",
                     gruene = c("GRÜNE", "GR\xdcNE"), linke_pds = "PDS", rep = "REP")
read_raw <- function(y) {
  d <- fread(file.path(raw_dir, raw_files[[y]]), encoding = "Latin-1")
  land <- intersect(c("Land", "L"), names(d))[1]
  # header is Latin-1 ("gültige"/"gültig"); match it loosely
  valid_col <- grep("^g.+ltige?$", names(d), value = TRUE)
  stopifnot(length(valid_col) == 1)
  r <- data.table(state = sprintf("%02d", as.integer(d[[land]])), valid = d[[valid_col]])
  for (p in names(main_parties)) {
    col <- if (p == "gruene") grep("^GR.+NE$", names(d), value = TRUE)
           else grep(paste0("^", main_parties[[p]][1], "$"), names(d), value = TRUE, ignore.case = TRUE)
    stopifnot(length(col) == 1)
    r[[p]] <- d[[col]]
  }
  melt(r[, lapply(.SD, sum), by = state], id.vars = "state", value.name = "raw", variable.factor = FALSE)
}
fed <- rbindlist(lapply(c("", "_proportional"), function(s) {
  f <- as.data.table(readRDS(file.path(fin, paste0("federal_muni_unharm", s, ".rds"))))
  rbindlist(lapply(names(raw_files), function(y) {
    o <- f[election_year == as.integer(y)]
    # party shares in federal_muni_unharm are shares of number_voters
    o <- o[, c(list(valid = sum(valid_votes)),
               lapply(.SD, function(x) sum(x * number_voters, na.rm = TRUE))),
           by = .(state = substr(ags, 1, 2)), .SDcols = names(main_parties)]
    o <- melt(o, id.vars = "state", value.name = "out", variable.factor = FALSE)
    # full join: a state or party missing on either side is an error
    m <- merge(read_raw(y), o, by = c("state", "variable"), all = TRUE)
    stopifnot(!anyNA(m$raw), !anyNA(m$out), uniqueN(m$state) == 16)
    m[, `:=`(file = paste0("federal_muni_unharm", s), year = y,
             gap = out - raw, gap_pct = 100 * (out / raw - 1))]
  }))
}))
stopifnot(all(fed[raw == 0, abs(out) < 0.5]))
fed <- fed[raw > 0]
cat("Largest gap per file, year and variable (%)\n")
print(dcast(fed[, .(g = round(max(abs(gap_pct)), 3)), by = .(file, year, variable)], file + year ~ variable, value.var = "g"))
print(fed[order(-abs(gap_pct))][1:10])
# Valid votes and the large parties tightly; small parties (under 50,000 votes in
# the state) with a looser limit.
stopifnot(all(abs(fed[variable == "valid", gap_pct]) < 0.05),
          all(abs(fed[variable != "valid" & raw >= 50000, gap_pct]) < 0.05),
          all(abs(fed[variable != "valid" & raw < 50000, gap_pct]) < 0.25))

# --- 1b. Polling-card test of the 1994 and 1998 pools --------------------------
# Mail-in voters of a pool divided by its members' polling-card holders (A2 + A3).
# Too low: members whose postal votes are counted elsewhere. Too high: members
# missing. Uses the pools of 01_federal_muni_unharm.R through the same function.
source("code/shared/federal_mailin_pools.R")
src <- readLines("code/federal_elections/municipality_level/01_federal_muni_unharm.R")
pool_call <- function(y) {
  i <- grep(paste0("^pools", y, " <- federal_wk_pools"), src)
  e <- parse(text = src[i:(i + 12)], n = 1)[[1]]
  e[[3]]
}
ratios <- rbindlist(lapply(c("94", "98"), function(y) {
  d <- fread(file.path(raw_dir, raw_files[[paste0("19", y)]]), encoding = "Latin-1")
  d[, ags := sprintf("%02d%d%02d%03d", as.integer(Land), as.integer(RB), as.integer(Kreis), as.integer(Gemeinde))]
  e <- pool_call(y)
  pools <- eval(e, setNames(list(as.data.frame(d)), paste0("df", y)))
  r <- as.data.table(pools$raw)
  r[, own := any(Bezirksart == 5), by = ags]
  r[, pool := pools$map$pool[match(ags, pools$map$ags)]]
  r[is.na(pool), pool := substr(ags, 1, 5)]
  q <- r[, .(voters = sum(B[endsWith(ags, "999")]),
             cards = sum((A2 + A3)[!own & !endsWith(ags, "999")])), by = pool]
  q[voters > 0, .(year = paste0("19", y), pool, voters, cards, ratio = round(voters / cards, 2))]
}))
cat("\nPolling-card test (East German pools outside 0.85-1.02)\n")
print(ratios[substr(pool, 1, 2) >= "12" & !data.table::between(ratio, 0.85, 1.02)])
print(ratios[, .(pools = .N, min = min(ratio), max = max(ratio)), by = .(year, state_wk = substr(pool, 3, 3) == "W")])
# Tested: the Wahlkreis pools and Sachsen-Anhalt 1994. The other county pools are
# not touched here; those printed above (Thüringen 1994, Sachsen 1998) are off in
# earlier releases too.
tested <- ratios[substr(pool, 3, 3) == "W" | (year == "1994" & substr(pool, 1, 2) == "15")]
stopifnot(nrow(tested) > 49, all(tested$ratio > 0.80), all(tested$ratio < 1.02))

# --- 1c. All other years: main parties against the raw files -------------------
# SPD, FDP, Greens, AfD, NPD, REP and DIE LINKE/PDS per state, where reported.
other_files <- c(`1983` = "BTW83/BTW83_Zweitstimmen_Wahlbezirke.txt", `1987` = "BTW87/BTW87_Zweitstimmen_Wahlbezirke.txt",
                 `1990` = "BTW90/BTW90_Zweitstimmen_Wahlbezirke.csv", `2005` = "BTW05/BTW05_Zweitstimmen_Wahlbezirke.txt",
                 `2009` = "BTW09/BTW09_Zweitstimmen Wahlbezirke.txt", `2013` = "BTW13/BTW13_Zweitstimmen_Wahlbezirke.txt",
                 `2017` = "BTW17/btw17_wbz_zweitstimmen.csv", `2021` = "BTW21/btw21_wbz_ergebnisse.csv",
                 `2025` = "BTW25/btw25_wbz_ergebnisse.csv")
party_rx <- c(spd = "^SPD$", fdp = "^FDP$", gruene = "^GR.+NE$", afd = "^AfD$", npd = "^NPD$",
              rep = "^REP$", linke_pds = "^(PDS|DIE LINKE|Die Linke)$")
read_other <- function(y) {
  f <- file.path(raw_dir, other_files[[y]])
  if (y == "2025") {
    d <- fread(f, header = FALSE, encoding = "UTF-8", colClasses = "character", fill = TRUE)
    h <- which(d[[2]] == "Land")[1]
    nm <- as.character(unlist(d[h])); d <- d[-seq_len(h)]
    keep <- c(2, grep(" - Zweitstimmen$", nm)); d <- d[, ..keep]
    setnames(d, sub(" - Zweitstimmen$", "", nm[keep]))
  } else if (y == "2021") {
    # same second-vote columns as 01_federal_muni_unharm.R
    d <- fread(f, encoding = "UTF-8", colClasses = "character"); d <- d[, c(2, 65:106), with = FALSE][Land != "" & grepl("^[0-9]+$", Land)]
  } else {
    d <- fread(f, encoding = if (y == "1990") "UTF-8" else "Latin-1", colClasses = "character")
  }
  land <- intersect(c("Land", "Ld"), names(d))[1]
  r <- data.table(state = sprintf("%02d", as.integer(d[[land]])))
  for (p in names(party_rx)) {
    col <- grep(party_rx[[p]], names(d))
    # 1990: gruene also holds the Bündnis 90/Grüne list
    if (y == "1990" && p == "gruene") col <- c(col, which(names(d) == "B90/Gr"))
    else if (length(col) > 1) stop(y, " ", p, ": ", length(col), " columns")
    if (length(col) > 0) r[[p]] <- rowSums(sapply(col, function(k) as.numeric(sub(",00$", "", d[[k]]))), na.rm = TRUE)
  }
  r <- melt(r[, lapply(.SD, sum, na.rm = TRUE), by = state], id.vars = "state", value.name = "raw", variable.factor = FALSE)
  stopifnot(all(c("spd", "fdp", "gruene") %in% r$variable))
  r[raw > 0]
}
oth <- rbindlist(lapply(c("", "_proportional"), function(s) {
  f <- as.data.table(readRDS(file.path(fin, paste0("federal_muni_unharm", s, ".rds"))))
  rbindlist(lapply(names(other_files), function(y) {
    o <- f[election_year == as.integer(y), lapply(.SD, function(x) sum(x * number_voters, na.rm = TRUE)),
           by = .(state = substr(ags, 1, 2)), .SDcols = names(party_rx)]
    o <- melt(o, id.vars = "state", value.name = "out", variable.factor = FALSE)
    m <- merge(read_other(y), o, by = c("state", "variable"), all.x = TRUE)
    stopifnot(!anyNA(m$out))
    m[, `:=`(file = paste0("federal_muni_unharm", s), year = y, gap = out - raw, gap_pct = 100 * (out / raw - 1))]
  }))
}))
print(dcast(oth[raw > 2000, .(g = round(max(abs(gap_pct)), 3)), by = .(file, year, variable)], file + year ~ variable, value.var = "g"))
print(oth[raw > 2000][order(-abs(gap_pct))][1:14])
stopifnot(setequal(unique(oth$year), names(other_files)),
          all(oth[raw >= 50000, abs(gap_pct)] < 0.06),
          all(oth[raw > 2000, abs(gap_pct)] < 0.4))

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

# --- 3. European default (raked) vs _proportional ---------------------------
main <- c("cdu", "csu", "spd", "gruene", "afd", "die_linke", "fdp", "bsw", "freie_waehler", "volt")
for (f in c("european_muni_unharm", "european_muni_harm")) {
  p <- as.data.table(readRDS(file.path("data/european_elections/final", paste0(f, "_proportional.rds"))))
  r <- as.data.table(readRDS(file.path("data/european_elections/final", paste0(f, ".rds"))))
  stopifnot(nrow(p) == nrow(r), identical(names(p), names(r)))
  key <- intersect(c("ags", "election_year"), names(p))
  stopifnot(length(key) == 2, !anyDuplicated(p, by = key), !anyDuplicated(r, by = key))
  setkeyv(p, key); setkeyv(r, key)
  # same rows, and the same NA in both files
  stopifnot(identical(p[, ..key], r[, ..key]),
            all(sapply(names(p), function(v) identical(is.na(p[[v]]), is.na(r[[v]])))))
  for (v in c("eligible_voters", "number_voters", "valid_votes", "turnout")) {
    stopifnot(isTRUE(all.equal(p[[v]], r[[v]])))
  }
  pc <- intersect(main, names(p))
  dif <- abs(as.matrix(r[, ..pc]) - as.matrix(p[, ..pc])) * 100
  ch <- rowSums(dif > 1e-7, na.rm = TRUE) > 0
  cat("\n", f, "(raked) vs _proportional\n")
  print(data.table(year = p$election_year, ch, dif_max = apply(dif, 1, max, na.rm = TRUE), dif_mean = rowMeans(dif, na.rm = TRUE))[
    , .(rows = .N, changed = sum(ch), mean_pp_changed = round(mean(dif_mean[ch] * length(pc) / length(pc)), 3),
        share_over_1pp = round(mean(dif_max > 1, na.rm = TRUE), 3)), by = year])
}
