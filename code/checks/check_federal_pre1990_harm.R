# Checks for the 1980, 1983 and 1987 rows of the harmonized federal
# municipality files (GitHub issue #13). Run after 02_federal_muni_harm_21.R and
# 03_federal_muni_harm_25.R, for both mail-in methods. Stops on the first
# failure. A release gate: 03 has no vote reconciliation of its own.
#
#   Rscript code/checks/check_federal_pre1990_harm.R

pacman::p_load(data.table)
source("code/shared/federal_pre1990.R")

dir <- "data/federal_elections/municipality_level/final"
years <- gerda_pre1990_years
changes <- gerda_pre1990_changes()
parties <- c("cdu", "csu", "spd", "fdp", "gruene", "npd", "dkp")
required <- c("ags", "election_year", "eligible_voters", "number_voters", "valid_votes",
              "total_votes", "turnout", "area", "population", "flag_covars_carried_forward",
              "flag_unsuccessful_naive_merge", parties)

# Successor codes of every pinned change, one row per (source, year, successor)
tg_rows <- changes[type != "drop", .(target = strsplit(targets, ";")[[1]]),
                   by = .(ags, election_year)]

# West German territory of 1990 by target code, from each file's own crosswalk
west_targets <- function(target) {
  if (target == "21") {
    cw <- fread("data/crosswalks/final/ags_crosswalks.csv", colClasses = list(character = "ags"))
    cw <- cw[year == 1990, .(src = sprintf("%08d", as.integer(ags)), tgt = sprintf("%08d", as.integer(ags_21)))]
  } else {
    cw <- as.data.table(readRDS("data/crosswalks/final/ags_1990_to_2025_crosswalk.rds"))
    cw <- cw[year == 1990, .(src = ags, tgt = ags_25)]
  }
  unique(cw[substr(src, 1, 2) %in% sprintf("%02d", 1:10), tgt])
}

# 1990 population of a code (sum of its crosswalk parts), for the fixtures
cw21 <- fread("data/crosswalks/final/ags_crosswalks.csv", colClasses = list(character = "ags"))[year == 1990]
cw21[, ags := sprintf("%08d", as.integer(ags))]
pop90 <- cw21[, .(pop = sum(population), n_edges = .N), by = ags]

for (suffix in c("", "_proportional")) {
  un_all <- as.data.table(readRDS(file.path(dir, paste0("federal_muni_unharm", suffix, ".rds"))))
  un <- un_all[election_year %in% years]
  # the pinned Kreis rows without voters are left out of the harmonized files
  un <- un[!paste(ags, election_year) %in% changes[type == "drop", paste(ags, election_year)]]

  for (target in c("21", "25")) {
    f <- paste0("federal_muni_harm_", target, suffix)
    h_all <- as.data.table(readRDS(file.path(dir, paste0(f, ".rds"))))
    cat("\n==", f, "\n")

    # 0. the columns tested below exist
    miss_cols <- setdiff(required, names(h_all))
    if (length(miss_cols)) stop("missing columns: ", paste(miss_cols, collapse = ", "))
    h <- h_all[election_year %in% years]

    # 1. all three elections present, one row per municipality and year
    stopifnot(setequal(unique(h$election_year), years), nrow(h) > 3 * 8000)
    stopifnot(!anyDuplicated(h[, .(ags, election_year)]), all(nchar(h$ags) == 8))
    cat("rows per year:", paste(h[, .N, by = election_year][order(election_year), paste(election_year, N)], collapse = ", "), "\n")

    # 2. West Germany only: no Berlin and no East German Land
    stopifnot(all(substr(h$ags, 1, 2) %in% sprintf("%02d", 1:10)))

    # 3. counts reconcile with the unharmonized file per Land and year
    #    (harmonization moves votes, it never creates or loses them; no West
    #    German territory changed Land in the 1980s). The full join catches a
    #    Land-year missing on either side.
    for (var in c("eligible_voters", "number_voters", "valid_votes")) {
      stopifnot(!anyNA(h[[var]]))
      a <- un[, .(u = sum(get(var), na.rm = TRUE)), by = .(st = substr(ags, 1, 2), election_year)]
      b <- h[, .(h = sum(get(var))), by = .(st = substr(ags, 1, 2), election_year)]
      m <- merge(a, b, by = c("st", "election_year"), all = TRUE)
      m[, d := abs(h - u)]
      if (any(is.na(m$d) | m$d > pmax(5, 1e-5 * m$u))) {
        print(m[is.na(d) | d > pmax(5, 1e-5 * u)])
        stop(var, " does not reconcile")
      }
    }
    cat("[OK] eligible voters, voters and valid votes reconcile per Land and year\n")

    # 4. party votes reconcile nationally (shares are of number_voters in the
    #    unharmonized file and of total_votes in the harmonized ones)
    for (party_col in parties) {
      a <- un[, .(u = sum(get(party_col) * number_voters, na.rm = TRUE)), by = election_year]
      b <- h[, .(h = sum(get(party_col) * total_votes, na.rm = TRUE)), by = election_year]
      m <- merge(a, b, by = "election_year", all = TRUE)
      # the main parties stood in all three elections (the DKP did not in 1987)
      stopifnot(nrow(m) == length(years),
                !party_col %in% c("cdu", "csu", "spd", "fdp", "gruene") || all(m$u > 0))
      if (any(is.na(m$h) | abs(m$h - m$u) > pmax(50, 1e-4 * m$u))) {
        print(m)
        stop(party_col, " votes do not reconcile")
      }
    }
    cat("[OK] party votes reconcile nationally:", paste(parties, collapse = ", "), "\n")

    # 5. no covariates before 1990
    stopifnot(all(is.na(h$population)), all(is.na(h$area)),
              !anyNA(h$flag_covars_carried_forward), all(h$flag_covars_carried_forward == 0))
    cat("[OK] area and population are NA\n")

    # 6. every successor of a pinned change has a row in that year
    miss <- tg_rows[!paste(target, election_year) %in% h[, paste(ags, election_year)]]
    if (nrow(miss)) { print(miss); stop("a target of a pinned change has no row") }
    cat("[OK] all", nrow(tg_rows), "targets of the pinned code changes have rows\n")

    # 6b. ... and carries flag_unsuccessful_naive_merge = 1 (the flag was
    #     dropped in the harmonisation until 2026-12 and was NA here)
    fl <- merge(tg_rows, h[, .(target = ags, election_year, flag_unsuccessful_naive_merge)],
                by = c("target", "election_year"))
    stopifnot(nrow(fl) == nrow(tg_rows))
    if (!all(fl$flag_unsuccessful_naive_merge %in% 1)) {
      print(fl[!flag_unsuccessful_naive_merge %in% 1]); stop("a target of a pinned change is not flagged")
    }
    cat("[OK] all", nrow(fl), "targets of the pinned code changes are flagged\n")

    # 6c. the flag is 0/1 in every 1980s row
    stopifnot(all(h$flag_unsuccessful_naive_merge %in% c(0, 1)))

    # 6d. allocation fixtures, computed independently from the unharmonized
    #     file and the 1990 crosswalk populations. The successors involved have
    #     a single crosswalk edge in 1990 and no 1980s row of their own, so
    #     each harmonized count is the source's count times its share.
    fix <- list(
      list(src = "10044118", year = 1980, tg = c("10044118", "10044122", "10044123")), # Schwalbach -> Bous, Ensdorf
      list(src = "07340056", year = 1987, tg = c("07340501", "07340502")),             # Wieslautern dissolved
      list(src = "09278192", year = 1983, tg = c("09278192", "09278140"))              # Straßkirchen -> Irlbach
    )
    for (x in fix) {
      stopifnot(all(pop90[ags %in% x$tg, n_edges] == 1))
      stopifnot(!any(paste(x$tg, x$year) %in% un[ags != x$src, paste(ags, election_year)]))
      share <- pop90[match(x$tg, ags), pop] / sum(pop90[match(x$tg, ags), pop])
      src <- un_all[ags == x$src & election_year == x$year]
      stopifnot(nrow(src) == 1)
      for (var in c("eligible_voters", "valid_votes")) {
        got <- h[match(paste(x$tg, x$year), paste(ags, election_year)), get(var)]
        expect <- src[[var]] * share
        if (any(is.na(got) | abs(got - expect) > 1)) {
          print(data.frame(target = x$tg, got, expect)); stop("split fixture ", x$src, " ", x$year, " ", var)
        }
      }
    }
    # merge fixture: Delve 1980 = Delve + Schwienhusen
    dv <- un_all[election_year == 1980 & ags %in% c("01051020", "01051106"), sum(valid_votes)]
    stopifnot(abs(h[ags == "01051020" & election_year == 1980, valid_votes] - dv) <= 1)
    cat("[OK] split and merge fixtures (Schwalbach 1980, Wieslautern 1987, Straßkirchen 1983, Delve 1980)\n")

    # 7. turnout and shares are proportions. The lowest 1980s turnout, Böllen
    #    1980 (23 of 78 eligible voters, plus one postal vote), is the source's
    #    own figure and is printed the same way by the Statistisches Landesamt
    #    Baden-Württemberg (Statistik von Baden-Württemberg, Band 290, Heft 2,
    #    1981, p. 244).
    stopifnot(!anyNA(h$turnout), all(h$turnout > 0.25 & h$turnout <= 1))
    share_cols <- setdiff(names(h)[match("cdu", names(h)):match("zentrum", names(h))],
                          c("cdu_csu", "far_right", "far_left", "far_left_w_linke"))
    sm <- as.matrix(h[, ..share_cols])
    stopifnot(all(sm >= 0 & sm <= 1, na.rm = TRUE), all(rowSums(!is.na(sm)) > 0))
    sh <- rowSums(sm, na.rm = TRUE)
    stopifnot(all(abs(sh - 1) < 1e-6 | h$total_votes == 0))
    cat("[OK] turnout in (0.25, 1], every party share in [0, 1], shares sum to 1\n")

    # 8. coverage: every target unit with a 1990 row that contains West German
    #    territory of 1990 has a row in each 1980s election (Amt Neuhaus, in
    #    Niedersachsen since 1993 but East German in the 1980s, has none)
    west <- intersect(h_all[election_year == 1990, ags], west_targets(target))
    stopifnot(length(west) > 8000, !"03355049" %in% west)
    for (y in years) {
      miss <- setdiff(west, h[election_year == y, ags])
      if (length(miss)) { print(head(miss, 20)); stop(length(miss), " West German units without a row in ", y) }
    }
    cat("[OK] coverage:", length(west), "West German units have a row in every 1980s election\n")
  }
}
cat("\nAll checks passed.\n")
