### Bundestag first votes (Erststimmen) per municipality and constituency, 1980-2025
# GitHub issue #11. One row per municipality, election and constituency
# (Wahlkreis): a municipality split across constituencies has one row per
# constituency, so every party column belongs to one constituency candidate and
# (election_year, wkr_nr, party) identifies that candidate. 1987 is missing: the
# Bundeswahlleiterin publishes no first-vote file for it.
#
# Joint mail-in districts follow the second-vote files (01_federal_muni_unharm.R):
# the same pools (county; Wahlkreis pools and Verwaltungsgemeinschaften
# 1990-1998; county and VG 2002; county and Briefwahlbezirk 2005-2025), the same
# weights (polling-card holders A2 + A3; A2 in 1983) and the same rounding
# (apply_mailin_raking()). A joint mail-in district counts the ballots of one
# constituency, so its first votes go only to member municipalities in that
# constituency: every pool is split by Wahlkreis.
#
# Source limits:
# - 1990 and 1994: many municipalities' postal votes are added to their
#   ballot-box row instead of a row of their own (Hessen, most of
#   Baden-Württemberg and part of Lower Saxony in both years, Saarland 1990,
#   Bayern 1994), and Lower Saxony 1990 and Bayern 1994 spread some joint mail-in
#   districts over their members. The second-vote polling-district file tells
#   which (mailin_wbz()).
# - 1980-1998 come as municipality-level files. In 1998 a municipality's own
#   mail-in votes are part of its ballot-box row, so Verwaltungsgemeinschaften
#   cannot be pooled as in the second-vote file; their members without a mail-in
#   district get flag_no_mailin_district.
# - Every joint mail-in district needs a member municipality in its pool and
#   constituency; the run stops otherwise (none does).
# - flag_no_mailin_district is set per row: a municipality split across
#   constituencies can have a joint district in one and none in the other.
#
# Mail-in allocation as in the second-vote file: GERDA_MAILIN_METHOD = "raked"
# (default) or "proportional" (writes federal_muni_unharm_first_proportional
# and reads the second-vote file of the same method). Raking runs within each
# pool's part in one constituency, starting from the members' in-person first
# votes. See code/shared/mailin_raking.R.

rm(list = ls())
options(scipen = 999)

pacman::p_load(data.table, dplyr, readr, haschaR)
conflicted::conflict_prefer("filter", "dplyr")

source("code/shared/mailin_raking.R")
source("code/shared/federal_mailin_pools.R")
source("code/shared/federal_first_votes_read.R")
mailin_suffix <- gerda_mailin_suffix()

years <- c(1980, 1983, 1990, 1994, 1998, 2002, 2005, 2009, 2013, 2017, 2021, 2025)

# Joint mail-in districts: municipality code 999 (1983-2005), 996-999 (2009,
# 2013), 9xx (2017-2025), as in 01_federal_muni_unharm.R
is_board <- function(ags, year) {
  # last three characters: pooled codes such as "12000W056999" are longer
  g <- substr(ags, nchar(ags) - 2, nchar(ags))
  if (year <= 2005) g == "999" else if (year <= 2013) g %in% c("996", "997", "998", "999") else substr(g, 1, 1) == "9"
}

# 1998: the first-vote file is a municipality file without polling-district
# types, so where a municipality's postal votes are counted is read off the
# second-vote polling-district file, which counts the same voters:
# - in its own row: first-vote voters = all its second-vote voters;
# - in a joint district (code 999), or it has none: first-vote voters = its
#   second-vote voters outside mail-in districts. This includes the members of
#   three Verbandsgemeinden of Kreis 07338, which the second-vote file books on
#   each member and the first-vote file on the county's joint districts;
# - in the row of another member of its Verwaltungsgemeinschaft: the members
#   that federal_vg_pools() links in the second-vote file. The first-vote file
#   cannot separate that member's postal votes from its ballot-box votes, so they
#   stay there and the other members get flag_no_mailin_district.
# Lower Saxony's first-vote file already spreads the joint mail-in districts of
# the Samtgemeinden over their members (more voters than at the polling
# stations, no 999 rows); those rows are kept as published.
mailin_1998 <- function(d) {
  z <- fread("data/federal_elections/municipality_level/raw/BTW98/BTW98_Zweitstimmen_Wahlbezirke.txt",
             encoding = "Latin-1", select = c("Wahlkreis", "Land", "RB", "Kreis", "VG", "Gemeinde", "Bezirksart", "A", "A2", "A3", "B"))
  z[, ags := sprintf("%02d%d%02d%03d", as.integer(Land), as.integer(RB), as.integer(Kreis), as.integer(Gemeinde))]
  w <- z[!endsWith(ags, "999"), .(b_all = sum(B), b_5 = sum(B[Bezirksart == 5])), by = ags]
  f <- d[!endsWith(ags, "999"), .(b = sum(B)), by = ags]
  m <- merge(f, w, by = "ags", all = TRUE)
  # Berlin: the first-vote file has East and West Berlin, the second-vote file
  # the Bezirke (both count their own postal votes)
  bad <- m[substr(ags, 1, 2) != "11" & (is.na(b) | is.na(b_all) | b < b_all - b_5)]
  if (nrow(bad)) { print(bad); stop("1998: first-vote voters below the second-vote ballot-box voters, or a code in one file only") }
  m <- m[!is.na(b)]
  member <- m[!is.na(b_all) & b == b_all - b_5, ags]
  zz <- as.data.frame(z)
  wk <- federal_wk_pools(zz, wk = "Wahlkreis", ba = "Bezirksart")
  zz <- wk$raw
  zz$pool <- coalesce(wk$map$pool[match(zz$ags, wk$map$ags)], substr(zz$ags, 1, 5))
  vg <- suppressMessages(federal_vg_pools(zz, vg = "VG", ba = "Bezirksart", cards = zz$A2 + zz$A3, voters = "B"))
  orphans <- intersect(vg$map$ags[!endsWith(vg$map$ags, "999")], w[b_5 == 0, ags])
  message(sprintf("1998: %d municipalities count postal votes in their own row, %d in a joint district or have none (%d of them with postal districts of their own in the second-vote file), %d in another VG member's row",
                  nrow(f) - length(member), length(member), length(intersect(member, w[b_5 > 0, ags])), length(orphans)))
  list(own = setdiff(f$ags, member), orphans = orphans)
}

# 1983-1994: the first-vote files give a municipality's postal votes a row of
# their own (Bezirksart 5), add them to its ballot-box row, or leave them in a
# joint mail-in district (code 999). The Hinweise zur Wahlbezirksstatistik 1990
# say the first two both occur, without saying where. The second-vote
# polling-district file counts the same voters by district type, so a
# municipality's first-vote voters outside rows of its own with Bezirksart 5 (b)
# are compared with its second-vote voters in all districts (b_all) and in
# mail-in districts (b_5):
# - b = b_all - b_5: its postal votes are in a joint district, or it has none.
#   It is a member of its pool.
# - b > b_all - b_5: its row holds postal votes, its own (b = b_all) or a share
#   of its Samtgemeinde's or Verwaltungsgemeinschaft's that the source has
#   already spread (b between the two or above b_all: Lower Saxony 1990, Bayern
#   1994). It gets no share of a joint district.
# - b < b_all - b_5 stops the run.
# 1983 needs no comparison (every municipality without a row of its own with
# Bezirksart 5 matches the first case) but runs it as a check.
# 1990: pairs of municipalities that the two files split differently are
# compared as a pair (the three villages counted in a neighbour, Waldorf and
# Theisbergstegen, and three pairs whose electorates add up).
# `d`: first-vote rows after the pools, with the column `board`. Returns the
# municipalities whose own postal votes the first-vote file holds.
mailin_pairs_1990 <- c("01058171" = "01058130", "07131081" = "07131025", "07336098" = "07336097",
                       "08237074" = "08237073", "12031300" = "12031310", "14049100" = "14049010",
                       "15336630" = "15336360", "16024020" = "16024030")
mailin_wbz <- function(d, year) {
  rw <- "data/federal_elections/municipality_level/raw/"
  if (year == 1983) {
    z <- fread(paste0(rw, "BTW83/BTW83_Zweitstimmen_Wahlbezirke.txt"), encoding = "Latin-1",
               select = c("Land", "RB", "Kreis", "GEM", "BZA", "B"))
    z[, ags := sprintf("%02d%d%02d%03d", as.integer(Land), as.integer(RB), as.integer(Kreis), as.integer(GEM))]
    setnames(z, "BZA", "ba")
  } else if (year == 1990) {
    z <- fread(paste0(rw, "BTW90/BTW90_Zweitstimmen_Wahlbezirke.csv"),
               select = c("Land", "Regierungsbezirk", "Kreis", "Verbandsgemeinde und Gemeinde", "Bezirksart", "Wähler (B)"))
    # last three digits of "Verbandsgemeinde und Gemeinde" = Gemeinde (as in 01)
    gem <- as.integer(z$`Verbandsgemeinde und Gemeinde`) %% 1000L
    z[, ags := sprintf("%02d%d%02d%03d", as.integer(Land), as.integer(Regierungsbezirk), as.integer(Kreis), gem)]
    setnames(z, c("Bezirksart", "Wähler (B)"), c("ba", "B"))
  } else {
    z <- fread(paste0(rw, "BTW94/BTW94_Zweitstimmen_Wahlbezirke.txt"), encoding = "Latin-1",
               select = c("Land", "RB", "Kreis", "Gemeinde", "Bezirksart", "B"))
    z[, ags := sprintf("%02d%d%02d%03d", as.integer(Land), as.integer(RB), as.integer(Kreis), as.integer(Gemeinde))]
    setnames(z, "Bezirksart", "ba")
  }
  grp <- function(a) if (year == 1990) fcoalesce(unname(mailin_pairs_1990[a]), a) else a
  w <- z[!endsWith(ags, "999"), .(b_all = sum(B), b_5 = sum(B[ba == 5])), by = .(g = grp(ags))]
  f <- d[board == FALSE, .(b = sum(B[ba != 5]), b5f = sum(B[ba == 5])), by = .(ags)]
  f[, g := grp(ags)]
  fg <- f[, .(b = sum(b), b5f = sum(b5f)), by = g]
  m <- merge(fg, w, by = "g", all = TRUE)
  bad <- m[is.na(b_all) | (is.na(b) & b_all > 0) | (!is.na(b) & b < b_all - b_5)]
  if (nrow(bad)) { print(bad); stop(year, ": first-vote voters below the second-vote ballot-box voters") }
  m <- m[!is.na(b)]
  m[, cls := fcase(b5f > 0, "own row",
                   b == b_all - b_5, "joint district or none",
                   b == b_all, "in its ballot-box row",
                   default = "spread by the source")]
  message(sprintf("%d: postal votes %s", year,
                  paste(m[, .N, by = cls][, sprintf("%s: %d", cls, N)], collapse = ", ")))
  f[g %in% m[cls != "joint district or none", g], ags]
}

# Integers in proportion to wt (summing to 1) that add up to `total` exactly
lr_alloc <- function(total, wt) {
  raw <- total * wt
  base <- floor(raw)
  k <- round(total - sum(base))
  if (k > 0) {
    o <- order(raw - base, decreasing = TRUE)[seq_len(k)]
    base[o] <- base[o] + 1
  }
  base
}

build_year <- function(year) {
  d <- federal_first_vote_read(year)
  parties <- attr(d, "parties")
  d[, county := substr(ags, 1, 5)]
  d[, pool := county]

  # 1994: Lower Saxony's first-vote file has no polling-card counts (A2 = A3 = 0
  # in every row), so its joint mail-in districts would be split equally among
  # their members. The counts come from the second-vote polling-district file,
  # which counts the same electorate (checked on A per municipality and
  # constituency).
  if (year == 1994) {
    ni <- substr(d$ags, 1, 2) == "03" & !endsWith(d$ags, "999")
    stopifnot(all(d$A2[ni] == 0), all(d$A3[ni] == 0), all(d$ba[ni] != 5))
    z <- fread("data/federal_elections/municipality_level/raw/BTW94/BTW94_Zweitstimmen_Wahlbezirke.txt",
               encoding = "Latin-1", select = c("Wahlkreis", "Land", "RB", "Kreis", "Gemeinde", "A", "A2", "A3"))
    z <- z[as.integer(Land) == 3]
    z[, ags := sprintf("%02d%d%02d%03d", as.integer(Land), as.integer(RB), as.integer(Kreis), as.integer(Gemeinde))]
    zc <- z[!endsWith(ags, "999"), .(A = sum(A), A2 = sum(A2), A3 = sum(A3)), by = .(key = paste(ags, sprintf("%03d", as.integer(Wahlkreis))))]
    k <- paste(d$ags, d$wkr)[ni]
    m <- match(k, zc$key)
    stopifnot(!anyDuplicated(k), !anyNA(m), all(d$A[ni] == zc$A[m]), setequal(k, zc$key))
    d[which(ni), `:=`(A2 = zc$A2[m], A3 = zc$A3[m])]
  }

  # Pools as in the second-vote file -------------------------------------------
  if (year %in% c(1994, 1998)) {
    # state-level joint districts pooled per Wahlkreis (federal_wk_pools())
    ba_own <- d$ba
    if (year == 1998) {
      m98 <- mailin_1998(d)
      ba_own[d$ags %in% m98$own] <- 5L
    }
    d[, ba_own := ba_own]
    # (names wkp/vgp: inside d[...], `vg` would be the column)
    fx <- federal_wk_pool_fixes[[as.character(year)]]
    wkp <- federal_wk_pools(d, wk = "wkr", ba = "ba_own", fix = fx)
    d <- as.data.table(wkp$raw)
    d[, pool := coalesce(wkp$map$pool[match(ags, wkp$map$ags)], substr(ags, 1, 5))]
    # federal_wk_pools() gives a municipality the pool of the constituency where
    # most of its voters are. A first-vote row belongs to one constituency, so
    # each row takes the Wahlkreis pool of its own constituency, on the same
    # conditions: no own mail-in district, no joint district of the county in
    # that constituency, not excluded or moved by the fixes.
    w_pools <- unique(wkp$map$pool[grepl("W", wkp$map$pool)])
    is999 <- endsWith(d$ags, "999")
    cell <- paste(substr(d$ags, 1, 5), as.integer(d$wkr))
    county_cells <- unique(cell[is999 & !grepl("W", d$ags)])
    excluded <- if (is.null(fx$exclude)) character() else paste(fx$exclude$county, fx$exclude$wk)
    moved <- wkp$map$ags[!grepl("W", wkp$map$pool) & !endsWith(wkp$map$ags, "999")]
    own_any <- unique(d$ags[!is999 & d$ba_own == 5])
    rp <- paste0(substr(d$ags, 1, 2), "W", d$wkr)
    per_row <- !is999 & !d$ags %in% c(moved, own_any) & !cell %in% c(county_cells, excluded) & rp %in% w_pools
    n_changed <- sum(per_row & d$pool != rp)
    d[per_row, pool := rp[per_row]]
    # rows of a mapped municipality in a constituency with a county joint
    # district go to the county pool
    back <- !is999 & grepl("W", d$pool) & cell %in% county_cells
    d[back, pool := substr(ags, 1, 5)]
    message(sprintf("%d: %d rows take the Wahlkreis pool of their own constituency, %d the county pool",
                    year, n_changed, sum(back)))
  }
  if (year %in% c(1990, 1994)) {
    # Verwaltungsgemeinschaften (federal_vg_pools()); own mail-in rows of linked
    # VGs become joint districts of the VG
    vgp <- federal_vg_pools(d, vg = "vg", ba = "ba", cards = d$A2 + d$A3, voters = "B")
    d <- as.data.table(vgp$raw)
    d[, pool := coalesce(vgp$map$pool[match(ags, vgp$map$ags)], pool)]
  }

  d[, board := is_board(ags, year)]
  # 1990: Kreis 07338 books five joint mail-in districts on Gemeinde 000 (no
  # electorate); the second-vote file spreads them over the county
  if (year == 1990) {
    k000 <- d$ags == "07338000"
    stopifnot(sum(k000) == 5, all(d$ba[k000] == 5), all(d$A[k000] == 0))
    d[k000, board := TRUE]
  }
  own <- unique(d$ags[!d$board & d$ba == 5])
  if (year %in% c(1983, 1990, 1994)) {
    own <- mailin_wbz(d, year)
    # 1994: the Wahlkreis pools above read own mail-in districts off Bezirksart
    # 5. A municipality that holds its postal votes in its ballot-box row is
    # not a member either; if it was the only one of a joint district, the
    # check on joint districts without members below stops the run.
    if (year == 1994) {
      n_bb <- uniqueN(d$ags[grepl("W", d$pool) & !d$board & d$ags %in% setdiff(own, d$ags[d$ba == 5])])
      if (n_bb > 0) message(sprintf("1994: %d municipalities in Wahlkreis pools hold their postal votes in their ballot-box row", n_bb))
    }
  }
  if (year == 1998) own <- m98$own
  if (year == 2002) own <- setdiff(own, "16073077")  # has its own and a joint mail-in district (as in 01)
  d[, own := ags %in% own]

  if (year == 2002) {
    # joint districts across Verbandsgemeinden (federal_vg_cross_pools())
    x <- d[, .(n = .N), by = .(ags, VG = as.integer(vg))]
    x[, unique_mailin := as.integer(ags %in% own)]
    x2 <- federal_vg_cross_pools(as.data.frame(x))
    d[, vg := as.character(x2$VG[match(paste(ags, as.integer(vg)), paste(x$ags, x$VG))])]
    d[, pool := paste(county, as.integer(vg))]
  }
  if (year >= 2005) d[, pool := paste(county, bwbez)]
  # a joint district is booked on its pool's county code with 999; its pool key
  # must match the members'
  if (year == 2002) d[board == TRUE, pool := paste(county, as.integer(vg))]

  # Aggregate ------------------------------------------------------------------
  vars <- c("A", "A2", "A3", "B", "ungültige", "gültige", parties)
  d[, w := A2 + if (year == 1983) 0 else A3]
  d[is.na(w), w := 0]
  # (data.table evaluates j oddly on an empty i with by: 1980 has no joint districts)
  boards <- if (any(d$board)) {
    d[board == TRUE, lapply(.SD, sum, na.rm = TRUE), by = .(pool, wkr), .SDcols = vars]
  } else {
    d[0, c("pool", "wkr", vars), with = FALSE]
  }
  rows <- d[board == FALSE, c(lapply(.SD, sum, na.rm = TRUE), .(w = sum(w[ba != 5]))),
            by = .(ags, wkr, pool, own), .SDcols = vars]

  # Members: municipalities without a mail-in district of their own, in the same
  # pool and constituency as a joint district
  rows[, unique_mailin := as.integer(own)]
  mem <- rows[own == FALSE]
  mem[, cell := paste(pool, wkr)]
  boards[, cell := paste(pool, wkr)]
  mem[, linked := cell %in% boards$cell]
  if (year == 1998) mem[ags %in% m98$orphans, linked := FALSE]
  lost <- boards[!cell %in% mem[linked == TRUE, cell]]
  if (nrow(lost)) {
    print(lost[, .(pool, wkr, B, gültige)])
    stop(year, ": joint mail-in districts without a member in their pool and constituency")
  }
  mem[linked == TRUE, wt := if (sum(w) > 0) w / sum(w) else 1 / .N, by = cell]

  if (any(mem$linked)) {
    # Parties: apply_mailin_raking(), as in 01 (it needs the valid-vote variable
    # followed by the parties)
    alloc_vars <- c("gültige", parties)
    long <- melt(mem[linked == TRUE, c("ags", "wkr", "pool", "cell", "wt", alloc_vars), with = FALSE],
                 id.vars = c("ags", "wkr", "pool", "cell", "wt"), measure.vars = alloc_vars,
                 variable.name = "var", value.name = "ags_value", variable.factor = FALSE)
    bl <- melt(boards[, c("cell", alloc_vars), with = FALSE], id.vars = "cell", measure.vars = alloc_vars,
               variable.name = "var", value.name = "mailin_value", variable.factor = FALSE)
    long <- merge(long, bl, by = c("cell", "var"), all.x = TRUE, sort = FALSE)
    long[, var := factor(var, levels = alloc_vars)]
    setorder(long, cell, ags, var)
    long[, var := as.character(var)]
    long[, `:=`(blocked_weight = wt, unique_mailin = 0L)]
    long[, weighted_value := round(mailin_value * blocked_weight)]
    long[, ags_value_v2 := ags_value + weighted_value]
    long <- as.data.table(apply_mailin_raking(as.data.frame(long), pool = c("pool", "wkr")))
    add <- dcast(long[var %in% parties], ags + wkr + pool ~ var, value.var = "weighted_value")
    m <- match(paste(mem$ags, mem$wkr, mem$pool), paste(add$ags, add$wkr, add$pool))
    for (pc in parties) {
      a <- add[[pc]][m]
      set(mem, j = pc, value = fifelse(is.na(a), mem[[pc]], coalesce(mem[[pc]], 0) + a))
    }
    # Invalid votes: largest remainder within each joint district, so its total
    # is kept exactly. Valid votes and voters follow from the parts, so every row
    # keeps voters = invalid + valid and valid = sum of the parties, as the source
    # rows do.
    mem[linked == TRUE, inv_add := lr_alloc(boards$ungültige[match(cell[1], boards$cell)], wt), by = cell]
    mem[linked == TRUE, ungültige := ungültige + inv_add]
    mem[linked == TRUE, gültige := rowSums(.SD, na.rm = TRUE), .SDcols = parties]
    mem[linked == TRUE, B := ungültige + gültige]
    mem[, inv_add := NULL]
  }
  # a row without a joint district: a member whose pool has none in its
  # constituency (all members in 1980, which has no joint districts)
  mem[, nomail := as.integer(!linked)]
  out <- rbind(rows[own == TRUE, c("ags", "wkr", vars), with = FALSE][, nomail := 0L],
               mem[, c("ags", "wkr", vars, "nomail"), with = FALSE])
  # city states are one municipality in GERDA
  out[substr(ags, 1, 2) == "11", ags := "11000000"]
  out[substr(ags, 1, 2) == "02", ags := "02000000"]
  # flagged if no part of the municipality in that constituency has postal votes
  out <- out[, c(lapply(.SD, sum, na.rm = TRUE), .(flag_no_mailin_district = min(nomail))),
             by = .(ags, wkr), .SDcols = vars]
  out[, election_year := year]

  # checks: every vote of the source is placed, except the districts above
  chk <- c("A", "B", "ungültige", "gültige", parties)
  src <- c(A = sum(d$A[!d$board], na.rm = TRUE), unlist(d[, lapply(.SD, sum, na.rm = TRUE), .SDcols = chk[-1]]))
  got <- unlist(out[, lapply(.SD, sum, na.rm = TRUE), .SDcols = chk])
  gap <- src - got
  if (gap[["A"]] != 0 || gap[["ungültige"]] != 0) stop(year, ": eligible voters or invalid votes not kept")
  if (any(abs(gap) > 5 * nrow(boards) + 5)) {
    print(gap[abs(gap) > 0])
    stop(year, ": first votes do not add up to the source")
  }
  message(sprintf("%d: %d rows, %d municipalities, %d split across constituencies; max party gap %d votes",
                  year, nrow(out), uniqueN(out$ags), sum(duplicated(out$ags)), as.integer(max(abs(gap)))))
  setnames(out, c("A", "B", "ungültige", "gültige"), c("eligible_voters", "number_voters", "invalid_votes", "valid_votes"))
  out[, c("A2", "A3") := NULL]
  setattr(out, "parties", parties)
  out
}

res <- lapply(years, build_year)

# Party names ------------------------------------------------------------------
# As in the constituency file (federal_wkr_unharm, normalise_party()), so that
# (election_year, wkr_nr, party) means the same in both. "Übrige" (Wählergruppen
# and Einzelbewerber; "Sonstige" in 1980, "WGr/EB" in 2013) is `other`, as there;
# so is the 2021 column "sonstige". The 1980-1990 files report CDU and CSU as one
# column (cdu_csu). Labels that normalise_party() does not know are mapped here
# to the constituency file's names.
source("code/federal_elections_wahlkreis/_normalise_party.R")
party_premap <- c(
  "Übrige" = "other", "ÜBRIGE" = "other", "WGr/EB" = "other", "Sonstige" = "other", "sonstige" = "other",
  "CDU/CSU" = "cdu_csu", "B90/Gr" = "gruene", "OEDP" = "odp", "FRAUEN" = "die_frauen",
  "FP D" = "fp_deutschl", "FP Deutschland" = "fp_deutschl",
  "HUMANWIRTSCHAFTSPARTEI" = "humanwirtschafts_partei", "Bergpartei" = "b"
)
raw_names <- unique(unlist(lapply(res, attr, "parties")))
party_map <- setNames(vapply(raw_names, function(x) {
  if (x %in% names(party_premap)) party_premap[[x]] else suppressMessages(normalise_party(x))
}, character(1)), raw_names)
print(sort(table(party_map), decreasing = TRUE)[1:5])

long <- rbindlist(lapply(res, function(o) {
  p <- attr(o, "parties")
  melt(o[, c("election_year", "ags", "wkr", p), with = FALSE], id.vars = c("election_year", "ags", "wkr"),
       variable.name = "party_raw", value.name = "votes", variable.factor = FALSE)
}))
long[, party := party_map[party_raw]]
stopifnot(!anyNA(long$party))
# Labels whose party depends on the year (party glossary in the
# Bundeswahlleiterin's "Ergebnisse früherer Bundestagswahlen"):
# - "FRAUEN" in 1990 is the FRAUENPARTEI (`frauen`); in 2002 the same label is
#   the Feministische Partei DIE FRAUEN (`die_frauen`, as "DIE FRAUEN" in 1998,
#   2005 and 2017).
# - "Solidarität" in 1994 is the Bürgerrechtsbewegung Solidarität (`bueso`, the
#   label "BüSo" from 1998 on), not the DEUTSCHE SOLIDARITÄT of 1987
#   (`solidaritaet` in the constituency file).
year_map <- data.table(election_year = c(1990, 1994), party_raw = c("FRAUEN", "Solidarität"),
                       party_year = c("frauen", "bueso"))
stopifnot(nrow(unique(long[year_map, on = .(election_year, party_raw), nomatch = 0L][, .(election_year, party_raw)])) == nrow(year_map))
long[year_map, party := i.party_year, on = .(election_year, party_raw)]
# labels that collapse into one name within a year (1990 Grüne + B90/Gr; 2021
# Die Grauen + Graue Panther, as in the constituency file)
coll <- unique(long[, .(election_year, party, party_raw)])[, .(n = .N, raw = paste(party_raw, collapse = " + ")), by = .(election_year, party)][n > 1]
print(coll)
long <- long[, .(votes = sum(votes, na.rm = TRUE)), by = .(election_year, ags, wkr, party)]
# A party with no votes in the whole constituency had no candidate there: NA,
# not 0, so that every non-missing cell belongs to a candidate
long[, wkr_votes := sum(votes), by = .(election_year, wkr, party)]
long[wkr_votes == 0, votes := NA_real_]
long[, wkr_votes := NULL]

meta <- rbindlist(lapply(res, function(o) o[, .(election_year, ags, wkr, eligible_voters, number_voters,
                                                invalid_votes, valid_votes, flag_no_mailin_district)]))
stopifnot(!anyDuplicated(meta[, .(election_year, ags, wkr)]))

# CDU and CSU
wide <- dcast(long, election_year + ags + wkr ~ party, value.var = "votes")
wide[, state := substr(ags, 1, 2)]
wide[, cdu_csu := fcoalesce(cdu_csu, fifelse(state == "09", csu, cdu))]
wide[is.na(cdu) & state != "09", cdu := cdu_csu]
wide[is.na(csu) & state == "09", csu := cdu_csu]
wide[, state := NULL]
party_cols <- sort(setdiff(names(wide), c("election_year", "ags", "wkr", "other", "cdu_csu")))

# Far right and far left, as in the second-vote files
far_right_p <- intersect(c("afd", "npd", "rep", "die_rechte", "dvu", "iii_weg", "fap", "ddd", "dsu"), party_cols)
far_left_p <- intersect(c("dkp", "kpd", "mlpd", "sgp", "psg", "kbw", "v", "spad", "bsa"), party_cols)
wide[, far_right := rowSums(.SD, na.rm = TRUE), .SDcols = far_right_p]
wide[, far_left := rowSums(.SD, na.rm = TRUE), .SDcols = far_left_p]
wide[, far_left_w_linke := rowSums(.SD, na.rm = TRUE), .SDcols = c("linke_pds", far_left_p)]

df <- merge(meta, wide, by = c("election_year", "ags", "wkr"), all.x = TRUE, sort = FALSE)
named <- df[, rowSums(.SD, na.rm = TRUE), .SDcols = c(party_cols, "other")]
stopifnot(all(named == df$valid_votes))
stopifnot(all(df$number_voters == df$valid_votes + df$invalid_votes))

# Shares of valid votes (as in the constituency file; the second-vote
# municipality files divide by number_voters)
share_cols <- c(party_cols, "other", "cdu_csu", "far_right", "far_left", "far_left_w_linke")
# (set(), not get(): the 1980 party V is a column called `v`)
for (sc in share_cols) set(df, j = sc, value = fifelse(df$valid_votes > 0, df[[sc]] / df$valid_votes, NA_real_))
df[, turnout := fifelse(eligible_voters > 0, number_voters / eligible_voters, NA_real_)]
df[, flag_naive_turnout_above_1 := as.integer(!is.na(turnout) & turnout > 1)]
df[, flag_wkr_split := as.integer(.N > 1), by = .(election_year, ags)]
setnames(df, "wkr", "wkr_nr")

# Gemeinden counted inside a neighbour (2021, 2025) ----------------------------
# As in the second-vote file (flag_pooled): donors are rows with NA counts and
# shares, also where the source has no row for them; donors and receivers carry
# flag_pooled = 1. The second-vote file defines the sets.
sv <- as.data.table(read_rds(paste0("data/federal_elections/municipality_level/final/federal_muni_unharm", mailin_suffix, ".rds")))
pooled <- sv[flag_pooled == 1, .(election_year, ags, donor = is.na(valid_votes))]
num_cols <- c("eligible_voters", "number_voters", "invalid_votes", "valid_votes", share_cols, "turnout")
is_donor <- paste(df$election_year, df$ags) %in% pooled[donor == TRUE, paste(election_year, ags)]
stopifnot(all(df[is_donor, eligible_voters] == 0))
df[is_donor, (num_cols) := NA]
# donors without a row: the constituency of their county (a pooled donor is
# counted in a neighbour's polling district, so it lies in that constituency)
missing <- pooled[donor == TRUE & !paste(election_year, ags) %in% paste(df$election_year, df$ags)]
cty_wkr <- unique(df[, .(election_year, county = substr(ags, 1, 5), wkr_nr)])[, .(n = .N, wkr_nr = wkr_nr[1]), by = .(election_year, county)]
missing[, county := substr(ags, 1, 5)]
missing <- merge(missing, cty_wkr, by = c("election_year", "county"), all.x = TRUE)
# where the county spans several constituencies: the constituency of the
# receiver whose Leitband name lists the donor ("Y (einschl. X, ...)"; matched
# on the donor name's first six letters within the county, as in 01)
leitband_receivers <- function(year) {
  f <- sprintf("data/federal_elections/municipality_level/raw/BTW%02d/btw%02d_wbz_leitband.csv", year %% 100, year %% 100)
  l <- readLines(f, warn = FALSE, encoding = "UTF-8")
  if (year == 2025) l <- iconv(l, "latin1", "UTF-8")
  l <- gsub('"', "", sub("^\ufeff", "", l))
  l <- l[startsWith(l, "60;")]
  x <- tstrsplit(l, ";")
  r <- data.table(wkr_nr = x[[2]], ags = paste0(x[[3]], x[[4]], x[[5]], x[[7]]), name = trimws(x[[9]]))
  r[grepl("einschl", name)]
}
donor_names <- rbind(
  as.data.table(read_rds("data/covars_municipality/final/ags_area_pop_emp.rds"))[year == 2021, .(election_year = 2021, ags = ags_21, dname = ags_name_21)],
  unique(as.data.table(read_rds("data/crosswalks/final/crosswalk_ags_2024_to_2025.rds"))[, .(election_year = 2025, ags = ags_25, dname = ags_name_25)])
)
donor_names <- unique(donor_names, by = c("election_year", "ags"))
multi <- missing[n != 1]
multi <- merge(multi, donor_names, by = c("election_year", "ags"), all.x = TRUE)
stopifnot(!anyNA(multi$dname))
multi[, wkr_rec := mapply(function(y, a, nm) {
  r <- leitband_receivers(y)[startsWith(ags, substr(a, 1, 5))]
  stub <- substr(sub(",.*$", "", nm), 1, 6)
  w <- unique(r[grepl(stub, name, fixed = TRUE), wkr_nr])
  if (length(w) == 1) w else NA_character_
}, election_year, ags, dname)]
if (anyNA(multi$wkr_rec) || any(is.na(missing$n))) {
  print(multi[is.na(wkr_rec)])
  stop("pooled donors whose constituency could not be found")
}
missing[n != 1, wkr_nr := multi$wkr_rec[match(missing[n != 1, paste(election_year, ags)], multi[, paste(election_year, ags)])]]
cat(sprintf("Pooled donors without a row: %d, %d placed through their receiver\n", nrow(missing), nrow(multi)))
df <- rbind(df, missing[, .(election_year, ags, wkr_nr, flag_wkr_split = 0L, flag_naive_turnout_above_1 = 0L)], fill = TRUE)
# 1990: the first-vote file counts three East German villages inside a
# neighbour (the second-vote file has them separately; the electorates add up)
pooled_1990 <- data.table(donor = c("12031300", "15336630", "16024020"),
                          receiver = c("12031310", "15336360", "16024030"))
r90 <- df[election_year == 1990 & ags %in% pooled_1990$receiver, .(ags, wkr_nr, eligible_voters)]
s90 <- sv[election_year == 1990, .(ags, eligible_voters)]
stopifnot(nrow(r90) == 3, !any(pooled_1990$donor %in% df[election_year == 1990, ags]),
          all(r90$eligible_voters[match(pooled_1990$receiver, r90$ags)] ==
                s90$eligible_voters[match(pooled_1990$donor, s90$ags)] + s90$eligible_voters[match(pooled_1990$receiver, s90$ags)]))
df <- rbind(df, data.table(election_year = 1990, ags = pooled_1990$donor,
                           wkr_nr = r90$wkr_nr[match(pooled_1990$receiver, r90$ags)],
                           flag_wkr_split = 0L, flag_naive_turnout_above_1 = 0L), fill = TRUE)
pooled <- rbind(pooled, data.table(election_year = 1990, ags = unlist(pooled_1990), donor = rep(c(TRUE, FALSE), each = 3)))
df[, flag_pooled := as.integer(paste(election_year, ags) %in% pooled[, paste(election_year, ags)])]
cat(sprintf("Pooled Gemeinden: %s\n", paste(capture.output(print(df[flag_pooled == 1, .N, by = election_year])), collapse = " ")))

# Names and dates ---------------------------------------------------------------
election_dates <- c("1980" = "1980-10-05", "1983" = "1983-03-06", "1990" = "1990-12-02", "1994" = "1994-10-16",
                    "1998" = "1998-09-27", "2002" = "2002-09-22", "2005" = "2005-09-18", "2009" = "2009-09-27",
                    "2013" = "2013-09-22", "2017" = "2017-09-24", "2021" = "2021-09-26", "2025" = "2025-02-23")
df[, election_date := as.Date(election_dates[as.character(election_year)])]
nm <- unique(sv[, .(election_year, ags, ags_name)])
df <- merge(df, nm, by = c("election_year", "ags"), all.x = TRUE, sort = FALSE)
df[, state := substr(ags, 1, 2)]
df[, state_name := haschaR::state_id_to_names(state)]
df[, county := substr(ags, 1, 5)]

setcolorder(df, c("ags", "election_year", "election_date", "ags_name", "state_name", "state", "county", "wkr_nr",
                  "eligible_voters", "number_voters", "valid_votes", "invalid_votes", "turnout",
                  party_cols, "other", "cdu_csu", "far_right", "far_left", "far_left_w_linke",
                  "flag_no_mailin_district", "flag_wkr_split", "flag_pooled", "flag_naive_turnout_above_1"))
setorder(df, election_year, ags, wkr_nr)

# Checks -------------------------------------------------------------------------
stopifnot(
  !anyDuplicated(df[, .(election_year, ags, wkr_nr)]),
  is.character(df$ags), all(nchar(df$ags) == 8),
  is.character(df$wkr_nr), all(nchar(df$wkr_nr) == 3),
  !anyNA(df$election_date)
)
s1 <- df[!is.na(valid_votes) & valid_votes > 0, rowSums(.SD, na.rm = TRUE), .SDcols = c(party_cols, "other")]
stopifnot(all(abs(s1 - 1) < 1e-9))
# same municipalities and electorates as the second-vote file
# (by row presence: pooled donors have NA counts in both files; the 1990
# differences are listed in code/checks/check_federal_first_votes.R)
cmp <- merge(df[, .(eligible = sum(eligible_voters), in_fv = TRUE), by = .(election_year, ags)],
             sv[election_year %in% years, .(election_year, ags, sv_eligible = eligible_voters, in_sv = TRUE)],
             by = c("election_year", "ags"), all = TRUE)
cat("Municipalities only in the first-vote file:", sum(is.na(cmp$in_sv)),
    "| only in the second-vote file:", sum(is.na(cmp$in_fv)),
    "| electorate differs:", cmp[!is.na(eligible) & !is.na(sv_eligible), sum(eligible != sv_eligible)], "\n")

write_rds(df, paste0("data/federal_elections/municipality_level/final/federal_muni_unharm_first", mailin_suffix, ".rds"), compress = "gz")
fwrite(df, paste0("data/federal_elections/municipality_level/final/federal_muni_unharm_first", mailin_suffix, ".csv"))
cat(sprintf("federal_muni_unharm_first%s: %d rows, %d columns\n", mailin_suffix, nrow(df), ncol(df)))
