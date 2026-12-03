# Joint mail-in districts of the 1994, 1998 and 2002 federal elections that the
# ballot-district files book where the county or county-VG join of
# 01_federal_muni_unharm.R cannot find their members (GitHub issue #12, audit
# item H4). Until December 2026 their votes were dropped: 4-8% of valid votes in
# Brandenburg and Mecklenburg-Vorpommern, 1-4% in Sachsen, Sachsen-Anhalt and
# Thüringen.

# 1994 and 1998: Brandenburg, Mecklenburg-Vorpommern, Sachsen (1994),
# Sachsen-Anhalt (1994) and one Baden-Württemberg board (1998) book their joint
# mail-in districts on the state (Kreis 00, Gemeinde 999), several per Wahlkreis,
# with no code saying which municipalities they serve. They are pooled per state
# and Wahlkreis and go to the municipalities of that Wahlkreis that have no
# mail-in district of their own and whose county has no joint mail-in district
# in that Wahlkreis. (Until the review of PR #15 the county was excluded in every
# Wahlkreis, which overloaded Wahlkreise 290 and 294 in Sachsen-Anhalt 1994.)
# A municipality split across Wahlkreise counts in the one where it
# has most eligible voters.
#
# `raw`: ballot-district rows with columns ags, A and the Wahlkreis and
# Bezirksart columns named by `wk` and `ba`. Returns `raw` with each state-level
# row booked on a code of its own per Wahlkreis (state, "000W", Wahlkreis,
# "999"; it still ends in 999 and keeps the state's county code "xx000"), and
# `map`, the pool of those codes and of their member municipalities. Every other
# municipality keeps its county as pool.
#
# `fix` lists corrections found with the polling-card test (mail-in voters of a
# pool divided by its members' A2 + A3, normally 0.8-1.05):
#   board:   joint boards booked on the wrong county (columns county, wk, to);
#            the boards and that county's members in the Wahlkreis move to `to`
#   exclude: county-Wahlkreis cells whose postal votes are counted in mail-in
#            districts of other municipalities of the county (columns county, wk)
# `n_codes` in the result is the number of joint mail-in codes in the source.
federal_wk_pools <- function(raw, wk, ba, fix = list()) {
  n_codes <- length(unique(raw$ags[endsWith(raw$ags, "999")]))
  moved <- data.frame(ags = character(), pool = character())
  for (k in seq_len(NROW(fix$board))) {
    f <- fix$board[k, ]
    hit <- substr(raw$ags, 1, 5) == f$county & as.integer(raw[[wk]]) %in% f$wk
    is_board <- hit & endsWith(raw$ags, "999")
    has_own <- unique(raw$ags[raw[[ba]] == 5])
    mem <- setdiff(unique(raw$ags[hit & !is_board]), has_own)
    stopifnot(any(is_board), length(mem) > 0)
    raw$ags[is_board] <- paste0(f$to, "999")
    moved <- rbind(moved, data.frame(ags = mem, pool = f$to))
  }
  stopifnot(!anyDuplicated(moved$ags))
  ags <- raw$ags
  is999 <- endsWith(ags, "999")
  state_pool <- is999 & substr(ags, 3, 5) == "000"
  wk_id <- paste0(substr(ags, 1, 2), "W", raw[[wk]])
  # county-Wahlkreis cells with a joint board of their own
  cell <- paste(substr(ags, 1, 5), as.integer(raw[[wk]]))
  county_cells <- unique(cell[is999 & !state_pool])
  excluded <- if (is.null(fix$exclude)) character() else paste(fix$exclude$county, fix$exclude$wk)
  stopifnot(all(excluded %in% cell))
  pools <- unique(wk_id[state_pool])

  m <- data.table::data.table(ags = ags, wk_id = wk_id, cell = cell, A = raw$A, own = raw[[ba]] == 5)[!is999]
  m <- m[, .(A = sum(A), own = any(own)), by = .(ags, wk_id, cell)]
  m[, own := any(own), by = ags]
  m <- m[order(ags, -A)][!duplicated(ags)]
  m <- m[!own & !cell %in% c(county_cells, excluded) & !ags %in% moved$ags & wk_id %in% pools]
  if (!all(pools %in% m$wk_id)) {
    stop("federal_wk_pools: no member municipality for ",
         paste(setdiff(pools, m$wk_id), collapse = ", "))
  }

  raw$ags[state_pool] <- paste0(substr(ags[state_pool], 1, 5), "W", raw[[wk]][state_pool], "999")
  map <- unique(data.frame(ags = raw$ags[state_pool], pool = wk_id[state_pool]))
  map <- rbind(map, data.frame(ags = m$ags, pool = m$wk_id), moved)
  message(sprintf("State-level joint mail-in districts: %d Wahlkreis pools, %d valid-vote rows, %d member municipalities",
                  length(pools), sum(state_pool), nrow(m)))
  list(raw = raw, map = map, n_codes = n_codes)
}

# 2002: a joint board whose municipalities belong to different
# Verbandsgemeinden carries a VG code of its own (Hinweise zur
# Wahlbezirksstatistik): the first two digits are shared with its member
# municipalities' VG codes, the last two are 99. Such boards (186, in
# Brandenburg, Sachsen, Sachsen-Anhalt, Thüringen, Baden-Württemberg,
# Schleswig-Holstein and Mecklenburg-Vorpommern) match no municipality on
# (county, VG). Their members are the municipalities of the county without a
# mail-in district of their own whose VG code starts with the same two digits
# and that do not belong to a board matched on (county, VG). They are given the
# board's VG code, so the (county, VG) join finds them.
#
# `df`: one row per (ags, VG) with integer VG and unique_mailin.
federal_vg_cross_pools <- function(df) {
  county <- substr(df$ags, 1, 5)
  is999 <- endsWith(df$ags, "999")
  key <- paste(county, df$VG)
  pool_key <- unique(key[is999])
  member <- !is999 & df$unique_mailin == 0
  matched <- pool_key %in% key[member]

  cross <- unique(data.frame(county = county, VG = df$VG)[is999 & !key %in% pool_key[matched], ])
  if (any(cross$VG %% 100 != 99)) {
    stop("federal_vg_cross_pools: unmatched joint boards without a xx99 VG code: ",
         paste(paste(cross$county, cross$VG)[cross$VG %% 100 != 99], collapse = ", "))
  }
  cross_key <- paste(cross$county, cross$VG %/% 100)
  stopifnot(!anyDuplicated(cross_key))
  prefix_key <- paste(county, df$VG %/% 100)
  hit <- member & !key %in% pool_key[matched] & prefix_key %in% cross_key
  if (!all(cross_key %in% prefix_key[hit])) {
    stop("federal_vg_cross_pools: no member municipality for ",
         paste(paste(cross$county, cross$VG)[!cross_key %in% prefix_key[hit]], collapse = ", "))
  }
  df$VG[hit] <- cross$VG[match(prefix_key[hit], cross_key)]
  message(sprintf("Joint boards across Verbandsgemeinden: %d boards, %d member municipalities",
                  nrow(cross), sum(hit)))
  df
}
