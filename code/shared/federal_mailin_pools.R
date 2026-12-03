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
# Corrections used in 1994 (see the comment in the 1994 block of
# 01_federal_muni_unharm.R).
federal_wk_pool_fixes <- list(
  "1994" = list(
    board = data.frame(county = c("15352", "15370"), wk = c(295, 283), to = c("15260", "15363")),
    exclude = data.frame(county = c("14083", "14089"), wk = 312)
  ),
  "1998" = list()
)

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

# 1987-1998: Verwaltungsgemeinschaften. A municipality without a mail-in
# district of its own whose pool (county, or Wahlkreis pool of
# federal_wk_pools()) has no joint mail-in district either gets no postal votes
# from the joint-district rule: they are counted in another municipality's own
# mail-in district, which the source does not name. Where such a municipality
# and one with its own mail-in district belong to the same
# Verwaltungsgemeinschaft or Verwaltungsverband (VG code; Bayern 1987 and 1998,
# Baden-Württemberg 1987-1994, Sachsen 1998), the VG's mail-in districts are
# treated as one joint district of all its members, provided the polling-card
# test confirms it: the VG's mail-in voters divided by its members' polling-card
# holders (A2 + A3) lie in [lo, hi] (a municipality with a mail-in district of
# its own has about 0.96). VGs outside that range are left alone. A VG with a
# member of another joint district is never linked.
#
# `raw`: ballot-district rows with ags, pool and the columns named by `vg`,
# `ba` (Bezirksart), `cards` (vector of A2 + A3) and `voters` (B). Returns `raw`
# with the mail-in rows of the linked VGs booked on a joint code (county, "V",
# VG, "999"), `map`, the pool of those codes and of all members of the linked
# VGs, and `vgs`, the test for every VG that has both kinds of municipality.
federal_vg_pools <- function(raw, vg, ba, cards, voters, lo = 0.8, hi = 1.1) {
  d <- data.table::data.table(ags = raw$ags, vg = as.integer(raw[[vg]]), ba = as.integer(raw[[ba]]),
                              cards = cards, voters = raw[[voters]], pool = raw$pool)
  is999 <- endsWith(d$ags, "999")
  board_pools <- unique(d$pool[is999])
  own_ags <- unique(d$ags[!is999 & d$ba == 5])
  m <- d[!is999, .(n_vg = data.table::uniqueN(vg), vg = vg[1], pool = pool[1],
                   cards = sum(cards[ba != 5]), b5 = sum(voters[ba == 5])), by = ags]
  stopifnot(all(m$n_vg == 1))
  m[, own := ags %in% own_ags]
  m[, orphan := !own & !pool %in% board_pools]
  m[, cty := substr(ags, 1, 5)]
  v <- m[vg != 0, .(n_own = sum(own), n_orphan = sum(orphan), n_other = sum(!own & !orphan),
                    b5 = sum(b5), cards = sum(cards)), by = .(cty, vg)]
  v <- v[n_own > 0 & n_orphan > 0]
  v[, ratio := b5 / cards]
  v[, linked := n_other == 0 & cards > 0 & ratio >= lo & ratio <= hi]
  v[, code := sprintf("%sV%03d", cty, vg)]

  lk <- v[linked == TRUE]
  key_l <- paste(lk$cty, lk$vg)
  mem <- m[paste(cty, vg) %in% key_l]
  mem[, pool := lk$code[match(paste(cty, vg), key_l)]]
  hit <- !endsWith(raw$ags, "999") & as.integer(raw[[ba]]) == 5 & raw$ags %in% mem$ags
  raw$ags[hit] <- paste0(lk$code[match(paste(substr(raw$ags[hit], 1, 5), as.integer(raw[[vg]][hit])), key_l)], "999")
  map <- rbind(data.frame(ags = mem$ags, pool = mem$pool),
               data.frame(ags = paste0(lk$code, "999"), pool = lk$code))
  stopifnot(!anyDuplicated(map$ags))
  message(sprintf(paste("Verwaltungsgemeinschaften: %d of %d VGs with municipalities lacking postal votes",
                        "linked (%d municipalities without, %d with a mail-in district of their own)"),
                  nrow(lk), nrow(v), sum(lk$n_orphan), sum(lk$n_own)))
  list(raw = raw, map = map, vgs = v)
}

# Municipalities without a mail-in district of their own that no joint mail-in
# district could be linked to: their postal votes are counted in another
# municipality's district, so their counts come from polling stations only.
# `long`: a year block in long format after the join of the joint districts
# (columns ags, unique_mailin, mailin_value).
mailin_unlinked <- function(long) {
  x <- long[!endsWith(long$ags, "999") & long$unique_mailin == 0, c("ags", "mailin_value")]
  sort(unique(x$ags[!x$ags %in% x$ags[!is.na(x$mailin_value)]]))
}

# County shares of the state-level joint mail-in districts of 1994 and 1998.
# The Kreis files book these postal votes on pseudo-counties (12999, 13999,
# 14999, 15999 in 1994; 12999, 13999 in 1998), which have no crosswalk entry, so
# 02_federal_cty_harm.R dropped them until December 2026 (4-8% of valid votes in
# Brandenburg and Mecklenburg-Vorpommern). Each Wahlkreis pool of
# federal_wk_pools() goes to the counties of its member municipalities in
# proportion to their polling-card holders (A2 + A3), as in the municipality
# files, party by party.
#
# Returns one row per (state, county, var): the votes this gives the county,
# with var = number_voters, valid_votes, invalid_votes or a party (names
# cleaned with janitor::make_clean_names(), so GRÜNE is "grune", PDS "pds").
federal_state_pool_county_votes <- function(year) {
  yy <- substr(year, 3, 4)
  raw <- data.table::fread(sprintf("data/federal_elections/municipality_level/raw/BTW%s/BTW%s_Zweitstimmen_Wahlbezirke.txt", yy, yy),
                           encoding = "Latin-1")
  raw$ags <- sprintf("%02d%d%02d%03d", as.integer(raw$Land), as.integer(raw$RB), as.integer(raw$Kreis), as.integer(raw$Gemeinde))
  p <- federal_wk_pools(raw, wk = "Wahlkreis", ba = "Bezirksart", fix = federal_wk_pool_fixes[[as.character(year)]])
  r <- data.table::as.data.table(p$raw)
  wk_map <- data.table::as.data.table(p$map)[grepl("W", pool)]
  r[, pool := wk_map$pool[match(ags, wk_map$ags)]]
  r <- r[!is.na(pool)]
  parties <- names(r)[(match("gültige", names(r)) + 1):(match("ags", names(r)) - 1)]
  cols <- c("B", "gültige", "ungültige", parties)
  boards <- data.table::melt(r[endsWith(ags, "999"), lapply(.SD, sum), by = pool, .SDcols = cols],
                             id.vars = "pool", variable.name = "src", value.name = "votes", variable.factor = FALSE)
  cards <- r[!endsWith(ags, "999"), .(cards = sum(A2 + A3)), by = .(pool, county = substr(ags, 1, 5))]
  stopifnot(setequal(unique(boards$pool), cards$pool), all(cards[, sum(cards), by = pool]$V1 > 0))
  cards[, share := cards / sum(cards), by = pool]
  v <- merge(cards, boards, by = "pool", allow.cartesian = TRUE)
  v <- v[, .(votes = sum(votes * share)), by = .(state = substr(county, 1, 2), county, src)]
  clean <- setNames(janitor::make_clean_names(cols), cols)
  v[, var := data.table::fcase(src == "B", "number_voters", src == "gültige", "valid_votes",
                               src == "ungültige", "invalid_votes", default = clean[src])]
  v[order(county, var), .(state, county, var, votes)]
}
