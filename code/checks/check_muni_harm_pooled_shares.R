### Party shares of merged municipalities in municipal_harm / municipal_harm_25
# December 2026. Until then 02_municipal_harm.R and 03_municipal_harm_25.R
# averaged the predecessors' party shares with weight pop_cw alone, which is 1
# for every whole municipality that merged: a village of 200 voters counted as
# much as the town it joined, and Land-level "other" came out up to 21 points
# too high in East Germany. The build now pools the shares over the voters
# (pop_cw * number_voters, code/municipality_elections/pool_party_shares.R).
#
# This check rebuilds the expected shares from municipal_unharm and the
# crosswalks, without the build's arithmetic. It applies the two documented
# harm-only adjustments to municipal_unharm first (Sachsen-Anhalt 2009
# territory that voted twice counted once; joint lists credited to a party), by
# sourcing the same helpers as the build.
#
# 0. Coverage. Every state and year of municipal_unharm from 1990 on is in the
#    harmonised file, so a dropped state-year cannot slip past the inner joins
#    below.
# 1. Row level. Harmonised rows made of two or more WHOLE predecessors
#    (pop_cw = 1, joined at the election year, all with a voter count), whose
#    electorate, voters and valid votes equal the sum of those predecessors
#    (which shows the predecessor set is complete), must carry the predecessors'
#    pooled shares: sum(share_i * voters_i) / sum(voters_i), NA counted as 0.
#    Tolerance 1e-9. Rows that go through manual AGS remaps, crosswalk-year
#    fallbacks or partial weights fail the completeness test and are skipped;
#    at least 2,000 rows per file must be tested (about 2,600 are), so the
#    check cannot pass vacuously. A candidate target missing from the file
#    fails.
# 1b. Fallback rows. The same for merged rows where a predecessor has no voter
#    count (Brandenburg 1993, Mecklenburg-Vorpommern 1994; a merger containing a
#    withheld count would land here too): the shares are pooled over
#    eligible_voters if every predecessor has them, else over the crosswalk
#    population, else with equal weights. Completeness is tested on the summed
#    electorate and valid votes (NA as 0, as the build sums them). At least 40
#    rows per file (47 are).
# 2. Land level. Per state and year, the voter-weighted party shares of the
#    harmonised file equal those of municipal_unharm within 0.25 points. This
#    covers the rows check 1 skips. A harmonised row whose voter count is
#    unknown (withheld counts) drops out of the harmonised side, so its
#    predecessors are dropped from the municipal_unharm side too (through the
#    crosswalk up to the file's last harmonised year, by AGS after it; for
#    2022-2024 in municipal_harm, which go through the 2025 chain, the AGS
#    match is an approximation). The identity is exact where every predecessor
#    has a voter count; where some have none it is not (largest gap:
#    Brandenburg 1993, 0.07 points, whose targets pool by population). Every
#    state-year with voters in municipal_unharm from 1990 on must be compared.
#
# Calibration: checks 1, 1b and 2 fail on the build of ea5b8c3 (row level:
# about 2,500 of 2,600 tested rows off, by up to 76 points; fallback rows: 46
# of 47 off, by up to 65 points; Land level: up to 21.1 points) and all checks
# pass after the fix. Mutation tests (December 2026): dropping Thueringen 2009
# from municipal_harm fails checks 0 and 1; blanking every voter count of
# Thueringen 2009 in municipal_harm fails check 2; withholding the voter count of a
# 504-voter Gemeinde in the Magdeburg 1994 merger passes check 2 (it fails
# check 1b until the build re-pools that target over eligible_voters, as 02
# does), where the earlier version of check 2 was off by 1.68 points.
#
# Usage: Rscript code/checks/check_muni_harm_pooled_shares.R [final_dir]

pacman::p_load(data.table, stringr, here)
setwd(here())   # the sourced helpers read data/municipal_elections/metadata/ relative to the root

args <- commandArgs(trailingOnly = TRUE)
final_dir <- if (length(args) > 0) args[1] else here("data", "municipal_elections", "final")
fails <- character(0)
report <- function(name, ok, detail = "") {
  cat(sprintf("[%s] %s %s\n", if (ok) "PASS" else "FAIL", name, detail))
  if (!ok) fails <<- c(fails, name)
}
pad8 <- function(x) str_pad(as.character(x), 8, pad = "0")
pos  <- function(x) !is.na(x) & x > 0

share_cols <- c("cdu_csu", "spd", "linke_pds", "gruene", "afd", "piraten", "fdp",
                "die_partei", "freie_wahler", "bsw", "npd_heimat", "freie_sachsen",
                "iii_weg", "other")
counts <- c("eligible_voters", "number_voters", "valid_votes")

# The two documented harm-only adjustments, applied as the build applies them:
# Sachsen-Anhalt 2009 territory that voted twice is counted once, and a few
# joint lists are credited to a party (metadata/*.csv).
source(here("code", "municipality_elections", "st_2009_same_territory.R"))
source(here("code", "municipality_elections", "harm_joint_list_credits.R"))
u <- as.data.frame(readRDS(file.path(final_dir, "municipal_unharm.rds")))
u <- drop_st_2009_same_territory(u)
u <- apply_joint_list_credits(
  u, here("data", "municipal_elections", "metadata", "harm_joint_list_credits.csv"))
u <- as.data.table(u)
u[, ags := pad8(ags)]
u[, election_year := as.integer(election_year)]
stopifnot(all(share_cols %in% names(u)))
for (p in share_cols) set(u, j = p, value = fcoalesce(as.numeric(u[[p]]), 0))

cw21 <- fread(here("data", "crosswalks", "final", "ags_crosswalks.csv"),
              select = c("ags", "year", "ags_21", "pop_cw", "population"))
cw21[, `:=`(ags = pad8(ags), target = pad8(ags_21), year = as.integer(year))]
cw25 <- as.data.table(readRDS(here("data", "crosswalks", "final", "ags_1990_to_2025_crosswalk.rds")))
cw25 <- cw25[, .(ags = pad8(ags), year = as.integer(year), target = pad8(ags_25), pop_cw,
                 population = as.numeric(population))]

files <- list(
  municipal_harm    = list(cw = cw21[, .(ags, year, target, pop_cw, population)], last = 2020L),
  municipal_harm_25 = list(cw = cw25, last = 2024L)
)

for (f in names(files)) {
  h <- as.data.table(readRDS(file.path(final_dir, paste0(f, ".rds"))))
  stopifnot(is.character(h$ags))
  h[, election_year := as.integer(election_year)]
  for (p in share_cols) set(h, j = p, value = fcoalesce(as.numeric(h[[p]]), 0))
  cat("\n==", f, "==", nrow(h), "rows\n")

  # 0. Coverage ---------------------------------------------------------------
  need <- unique(u[election_year >= 1990, .(state = substr(ags, 1, 2), election_year)])
  have <- unique(h[, .(state = substr(ags, 1, 2), election_year)])
  miss_sy <- need[!have, on = .(state, election_year)]
  report(paste0(f, ": 0 every state-year of municipal_unharm (1990+) present"),
         nrow(miss_sy) == 0,
         sprintf("(%d state-years; %d missing%s)", nrow(need), nrow(miss_sy),
                 if (nrow(miss_sy)) paste0(": ", paste(miss_sy$state, miss_sy$election_year, collapse = ", ")) else ""))

  # 1. Row level --------------------------------------------------------------
  last <- files[[f]]$last
  e <- merge(u[election_year >= 1990 & election_year <= last],
             files[[f]]$cw, by.x = c("ags", "election_year"), by.y = c("ags", "year"))
  e <- e[pop_cw > 0]
  g <- e[, .(n = .N, whole = all(abs(pop_cw - 1) < 1e-9),
             dup = anyDuplicated(ags) > 0,
             voters_ok = all(pos(number_voters))),
         by = .(target, election_year)]
  cand <- g[n >= 2 & whole & !dup & voters_ok]
  miss_c <- cand[!h, on = .(target = ags, election_year)]
  ec <- e[cand[, .(target, election_year)], on = .(target, election_year)]
  exp <- ec[, c(lapply(.SD[, counts, with = FALSE], sum),
                lapply(.SD[, share_cols, with = FALSE], function(s) sum(s * number_voters) / sum(number_voters))),
            by = .(target, election_year), .SDcols = c(counts, share_cols)]
  cmp <- merge(exp, h, by.x = c("target", "election_year"), by.y = c("ags", "election_year"),
               suffixes = c("_exp", ""))
  complete <- Reduce(`&`, lapply(counts, function(cn) {
    a <- cmp[[paste0(cn, "_exp")]]; b <- cmp[[cn]]
    !is.na(a) & !is.na(b) & abs(a - b) <= 1e-6 * pmax(1, abs(a))
  }))
  t <- cmp[complete]
  dev <- as.matrix(t[, paste0(share_cols, "_exp"), with = FALSE]) - as.matrix(t[, share_cols, with = FALSE])
  t[, max_dev := apply(abs(dev), 1, max)]
  cat(sprintf("merged rows: %d candidates (>= 2 whole predecessors with voters), %d complete and tested\n",
              nrow(cand), nrow(t)))
  bad <- t[max_dev > 1e-9][order(-max_dev)]
  report(paste0(f, ": 1 pooled shares of merged rows"),
         nrow(t) >= 2000 && nrow(bad) == 0 && nrow(miss_c) == 0,
         sprintf("(%d tested, %d off; largest %.2f points; %d candidate targets missing from the file)",
                 nrow(t), nrow(bad), if (nrow(bad)) 100 * bad$max_dev[1] else 0, nrow(miss_c)))
  if (nrow(miss_c)) print(miss_c[1:min(10, .N)])
  if (nrow(bad)) {
    show <- bad[1:min(10, .N), .(ags = target, election_year, ags_name,
                                  cdu_exp = round(100 * cdu_csu_exp, 1), cdu = round(100 * cdu_csu, 1),
                                  other_exp = round(100 * other_exp, 1), other = round(100 * other, 1),
                                  max_dev_points = round(100 * max_dev, 1))]
    print(show)
  }

  # 1b. Fallback rows ---------------------------------------------------------
  gf <- g[n >= 2 & whole & !dup & !voters_ok]
  miss_f <- gf[!h, on = .(target = ags, election_year)]
  ef <- e[gf[, .(target, election_year)], on = .(target, election_year)]
  ef[, b := if (all(pos(eligible_voters))) as.numeric(eligible_voters)
            else if (all(pos(population))) as.numeric(population)
            else rep(1, .N), by = .(target, election_year)]
  expf <- ef[, c(list(eligible_voters = sum(eligible_voters, na.rm = TRUE),
                      valid_votes = sum(valid_votes, na.rm = TRUE),
                      base = if (all(pos(eligible_voters))) "eligible_voters"
                             else if (all(pos(population))) "population" else "equal"),
                 lapply(.SD, function(s) sum(s * b) / sum(b))),
             by = .(target, election_year), .SDcols = share_cols]
  cmpf <- merge(expf, h, by.x = c("target", "election_year"), by.y = c("ags", "election_year"),
                suffixes = c("_exp", ""))
  completef <- Reduce(`&`, lapply(c("eligible_voters", "valid_votes"), function(cn) {
    a <- cmpf[[paste0(cn, "_exp")]]; b <- cmpf[[cn]]
    !is.na(a) & !is.na(b) & abs(a - b) <= 1e-6 * pmax(1, abs(a))
  }))
  tf <- cmpf[completef]
  devf <- as.matrix(tf[, paste0(share_cols, "_exp"), with = FALSE]) - as.matrix(tf[, share_cols, with = FALSE])
  tf[, max_dev := if (.N) apply(abs(devf), 1, max) else numeric(0)]
  cat(sprintf("fallback rows: %d candidates, %d complete and tested (base: %s)\n", nrow(gf), nrow(tf),
              paste(names(table(tf$base)), table(tf$base), sep = " ", collapse = ", ")))
  badf <- tf[max_dev > 1e-9][order(-max_dev)]
  report(paste0(f, ": 1b pooled shares of merged rows without voter counts"),
         nrow(tf) >= 40 && nrow(badf) == 0 && nrow(miss_f) == 0,
         sprintf("(%d tested, %d off; largest %.2f points; %d candidate targets missing from the file)",
                 nrow(tf), nrow(badf), if (nrow(badf)) 100 * badf$max_dev[1] else 0, nrow(miss_f)))
  if (nrow(badf)) {
    print(badf[1:min(10, .N), .(ags = target, election_year, ags_name, base,
                                 other_exp = round(100 * other_exp, 1), other = round(100 * other, 1),
                                 max_dev_points = round(100 * max_dev, 1))])
  }

  # 2. Land level -------------------------------------------------------------
  # Rows with an unknown voter count drop out of the harmonised side; drop their
  # predecessors from the municipal_unharm side as well.
  na_t <- h[is.na(number_voters) & pos(valid_votes), .(target = ags, election_year)]
  map <- rbind(
    merge(u[election_year <= last, .(ags, election_year)], files[[f]]$cw[pop_cw > 0],
          by.x = c("ags", "election_year"), by.y = c("ags", "year"))[, .(ags, election_year, target)],
    u[election_year > last, .(ags, election_year, target = ags)])
  drop_u <- unique(map[na_t, on = .(target, election_year), nomatch = 0L][, .(ags, election_year)])
  cat(sprintf("Land level: %d harmonised rows with an unknown voter count; %d municipal_unharm rows dropped with them\n",
              nrow(na_t), nrow(drop_u)))
  land <- function(d) {
    d <- d[!is.na(number_voters) & number_voters > 0]
    d[, c(list(voters = sum(number_voters)),
          lapply(.SD, function(s) sum(s * number_voters) / sum(number_voters))),
      by = .(state = substr(ags, 1, 2), election_year), .SDcols = share_cols]
  }
  lu <- land(u[!drop_u, on = .(ags, election_year)]); lh <- land(h)
  lc <- merge(lh, lu, by = c("state", "election_year"), suffixes = c("", "_u"))
  ld <- abs(as.matrix(lc[, share_cols, with = FALSE]) - as.matrix(lc[, paste0(share_cols, "_u"), with = FALSE]))
  lc[, max_dev := apply(ld, 1, max)]
  worst <- lc[order(-max_dev)][1]
  # every state-year with voters in municipal_unharm (1990+) must be compared:
  # one whose harmonised rows all lost their voter count would otherwise drop
  # out of the inner join above. The required set is taken before drop_u, so a
  # state-year whose predecessors were all dropped with it is still required.
  miss_l <- land(u)[election_year >= 1990][!lh, on = .(state, election_year)]
  report(paste0(f, ": 2 Land-level shares equal municipal_unharm"),
         all(lc$max_dev <= 0.0025) && nrow(miss_l) == 0,
         sprintf("(%d state-years; largest gap %.2f points, state %s %d; %d state-years without voters in the file%s)",
                 nrow(lc), 100 * worst$max_dev, worst$state, worst$election_year, nrow(miss_l),
                 if (nrow(miss_l)) paste0(": ", paste(miss_l$state, miss_l$election_year, collapse = ", ")) else ""))
  if (any(lc$max_dev > 0.0025)) {
    print(lc[max_dev > 0.0025][order(-max_dev)][1:min(10, .N),
             .(state, election_year, other = round(100 * other, 1), other_unharm = round(100 * other_u, 1),
               max_dev_points = round(100 * max_dev, 1))])
  }
}

cat("\n")
if (length(fails)) stop(length(fails), " check(s) failed: ", paste(fails, collapse = "; "))
cat("All checks passed.\n")
