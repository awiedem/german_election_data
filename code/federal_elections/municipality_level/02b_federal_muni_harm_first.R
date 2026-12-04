### Bundestag first votes on 2021 and 2025 municipality boundaries, 1980-2025
# GitHub issue #11. Reads federal_muni_unharm_first (01b) and writes
# federal_muni_harm_21_first and federal_muni_harm_25_first.
#
# One row per 2021 (2025) municipality, election and constituency (wkr_nr).
# Harmonisation moves municipalities, never constituencies: every source row
# keeps its wkr_nr, so a target row adds up the parts of the target municipality
# that voted in one constituency, and (election_year, wkr_nr, party) still
# identifies one constituency candidate. A 2021 municipality whose territory
# voted in two constituencies has two rows (flag_wkr_split). The state and
# county columns follow the target municipality; in 1990 a few municipalities
# lie in another Land on 2021 boundaries than their constituency (Amt Neuhaus).
#
# Weights are the second-vote files' (02_federal_muni_harm_21.R,
# 03_federal_muni_harm_25.R), taken from code/shared/federal_harm_map.R.
# Counts are population-weighted sums. Shares are recomputed from the weighted
# party votes over the weighted valid votes, so they are vote-weighted and add
# up to 1. Counts are rounded; number_voters = valid_votes + invalid_votes.

rm(list = ls())
options(scipen = 999)

pacman::p_load(data.table, dplyr, readr, readxl, haschaR)
conflicted::conflict_prefer("filter", "dplyr")

source("code/shared/mailin_raking.R")
source("code/shared/harmonization_audit.R") # gerda_flag_max()
source("code/shared/federal_pre1990.R")
source("code/shared/federal_harm_map.R")
mailin_suffix <- gerda_mailin_suffix()
if (mailin_suffix != "") stop("02b: first votes are built with the default mail-in allocation only")
dir_final <- "data/federal_elections/municipality_level/final/"

un <- read_rds(paste0(dir_final, "federal_muni_unharm_first", mailin_suffix, ".rds"))
# two Kreis rows of 1980 and 1983 with eligible voters but no voters belong to
# no Gemeinde (dropped by 02/03 too)
un <- as.data.table(gerda_pre1990_drop(as.data.frame(un)))

share_cols <-names(un)[seq(match("turnout", names(un)) + 1, match("far_left_w_linke", names(un)))]
party_cols <- setdiff(share_cols, c("other", "cdu_csu", "far_right", "far_left", "far_left_w_linke"))
stopifnot(length(party_cols) > 100, "cdu" %in% party_cols, "other" %in% share_cols)

# shares of valid votes -> votes
for (sc in share_cols) set(un, j = sc, value = un[[sc]] * un$valid_votes)
count_cols <- c("eligible_voters", "invalid_votes", "valid_votes")

election_dates <- unique(un[, .(election_year, election_date)])

# ags_name of the target municipality, as in 02 and 03 (2021 crosswalk names).
# 03 leaves the four municipalities created after 2021 without a name; they
# take their name from the 2025 crosswalk here.
cw_names <- read_rds("data/crosswalks/final/ags_crosswalks.rds")
cw_names <- data.table(ags = as.character(cw_names$ags_21), ags_name = cw_names$ags_name_21)
cw_names <- unique(cw_names[!is.na(ags_name)], by = "ags")
cw_names_25 <- as.data.table(read_rds("data/crosswalks/final/ags_1990_to_2025_crosswalk.rds"))
cw_names_25 <- unique(cw_names_25[year == 2024 & !ags_25 %in% cw_names$ags, .(ags = ags_25, ags_name = ags_name_25)])
stopifnot(!anyDuplicated(cw_names_25$ags))
cw_names <- rbind(cw_names, cw_names_25)

harmonise <- function(target) {
  tcol <- paste0("ags_", target)
  mp <- as.data.table(federal_harm_map(un, target))
  x <- merge(un[, c("ags", "election_year", "wkr_nr", count_cols, share_cols,
                    "flag_pooled", "flag_no_mailin_district"), with = FALSE],
             mp[, c("ags", "election_year", tcol, "pop_cw", "flag_unsuccessful_naive_merge"), with = FALSE],
             by = c("ags", "election_year"), allow.cartesian = TRUE)
  # the map covers exactly the source codes, and every source row is kept
  stopifnot(setequal(paste(un$ags, un$election_year), paste(mp$ags, mp$election_year)),
            nrow(unique(x[, .(ags, election_year, wkr_nr)])) == nrow(un),
            !anyNA(x[[tcol]]), !anyNA(x$pop_cw))

  # every source row that carries votes hands out exactly 100 % of them
  w <- x[, .(w = sum(pop_cw), v = valid_votes[1]), by = .(ags, election_year, wkr_nr)]
  bad <- w[abs(w - 1) > 0.01 & !is.na(v) & v > 0]
  if (nrow(bad)) { print(bad); stop("source rows whose weights do not sum to 1") }

  keys <- c(tcol, "election_year", "wkr_nr")
  # weighted, unrounded sums; a column that is NA in every contributing row
  # stays NA (a party without a candidate in the constituency, a pooled donor)
  vcols <- c(count_cols, share_cols)
  wx <- x[, c(keys, vcols), with = FALSE]
  nn <- x[, c(keys, vcols), with = FALSE]
  for (v in vcols) {
    set(wx, j = v, value = x[[v]] * x$pop_cw)
    set(nn, j = v, value = as.integer(!is.na(x[[v]])))
  }
  agg <- wx[, lapply(.SD, sum, na.rm = TRUE), by = keys, .SDcols = vcols]
  cnt <- nn[, lapply(.SD, sum), by = keys, .SDcols = vcols]
  stopifnot(identical(agg[, ..keys], cnt[, ..keys]))
  for (v in vcols) set(agg, i = which(cnt[[v]] == 0L), j = v, value = NA_real_)

  fl <- x[, .(flag_pooled = gerda_flag_max(flag_pooled, pop_cw),
              flag_no_mailin_district = gerda_flag_max(flag_no_mailin_district, pop_cw),
              flag_unsuccessful_naive_merge = gerda_flag_max(flag_unsuccessful_naive_merge, pop_cw)),
          by = keys]
  h <- merge(agg, fl, by = keys, sort = FALSE)

  # internal check: constituency totals are unchanged (unrounded)
  tot_h <- h[, lapply(.SD, sum, na.rm = TRUE), by = .(election_year, wkr_nr), .SDcols = vcols]
  tot_u <- un[, lapply(.SD, sum, na.rm = TRUE), by = .(election_year, wkr_nr), .SDcols = vcols]
  tt <- merge(melt(tot_h, id.vars = c("election_year", "wkr_nr"), value.name = "h"),
              melt(tot_u, id.vars = c("election_year", "wkr_nr"), value.name = "u"),
              by = c("election_year", "wkr_nr", "variable"), all = TRUE)
  if (tt[, any(is.na(h) | is.na(u) | abs(h - u) > 1e-6 * pmax(1, u))]) {
    print(tt[is.na(h) | is.na(u) | abs(h - u) > 1e-6 * pmax(1, u)])
    stop("constituency totals changed in harmonisation")
  }

  # shares of the weighted valid votes, then rounded counts
  for (sc in share_cols) set(h, j = sc, value = fifelse(h$valid_votes > 0, h[[sc]] / h$valid_votes, NA_real_))
  for (v in count_cols) set(h, j = v, value = round(h[[v]]))
  h[, number_voters := valid_votes + invalid_votes]
  h[, turnout := fifelse(eligible_voters > 0, number_voters / eligible_voters, NA_real_)]
  h[, flag_naive_turnout_above_1 := as.integer(!is.na(turnout) & turnout > 1)]
  h[, flag_wkr_split := as.integer(.N > 1), by = c(tcol, "election_year")]
  setnames(h, tcol, "ags")

  h <- merge(h, election_dates, by = "election_year", all.x = TRUE)
  h <- merge(h, cw_names, by = "ags", all.x = TRUE)
  h[, state := substr(ags, 1, 2)]
  h[, state_name := haschaR::state_id_to_names(state)]
  h[, county := substr(ags, 1, 5)]
  setcolorder(h, c("ags", "election_year", "election_date", "ags_name", "state_name", "state", "county", "wkr_nr",
                   "eligible_voters", "number_voters", "valid_votes", "invalid_votes", "turnout",
                   share_cols, "flag_no_mailin_district", "flag_wkr_split", "flag_pooled",
                   "flag_naive_turnout_above_1", "flag_unsuccessful_naive_merge"))
  setorder(h, election_year, ags, wkr_nr)

  # Checks ---------------------------------------------------------------------
  stopifnot(
    !anyDuplicated(h[, .(election_year, ags, wkr_nr)]),
    is.character(h$ags), all(nchar(h$ags) == 8), !anyNA(h$ags),
    all(nchar(h$wkr_nr) == 3), !anyNA(h$election_date), !anyNA(h$ags_name),
    setequal(unique(h$election_year), unique(un$election_year))
  )
  s1 <- h[valid_votes > 0, rowSums(.SD, na.rm = TRUE), .SDcols = c(party_cols, "other")]
  stopifnot(all(abs(s1 - 1) < 1e-9))
  # rows without votes are targets made up of pooled donors only
  stopifnot(all(h[is.na(valid_votes), flag_pooled] == 1))
  # national totals equal the unharmonised file up to rounding
  nat <- merge(h[, .(h = sum(valid_votes, na.rm = TRUE), n = .N), by = election_year],
               un[, .(u = sum(valid_votes, na.rm = TRUE)), by = election_year], by = "election_year")
  print(nat)
  stopifnot(all(abs(nat$h - nat$u) <= nat$n / 2))
  # a party is NA in a whole constituency or nowhere in it
  pc <- melt(h[valid_votes > 0, c("election_year", "wkr_nr", party_cols), with = FALSE],
             id.vars = c("election_year", "wkr_nr"), variable.factor = FALSE)
  pc <- pc[, .(na = sum(is.na(value)), n = .N), by = .(election_year, wkr_nr, variable)]
  stopifnot(all(pc$na == 0 | pc$na == pc$n))

  out <- paste0(dir_final, "federal_muni_harm_", target, "_first", mailin_suffix)
  write_rds(h, paste0(out, ".rds"), compress = "gz")
  fwrite(h, paste0(out, ".csv"))
  cat(sprintf("%s: %d rows, %d columns, %d municipality-years split across constituencies\n",
              basename(out), nrow(h), ncol(h), h[flag_wkr_split == 1, uniqueN(paste(ags, election_year))]))
  invisible(h)
}

h21 <- harmonise("21")
h25 <- harmonise("25")
