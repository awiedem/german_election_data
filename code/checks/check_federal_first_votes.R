# Checks for the first-vote municipality file federal_muni_unharm_first
# (GitHub issue #11). Run after 01b_federal_muni_unharm_first.R. Stops on the
# first failure.
#
#   Rscript code/checks/check_federal_first_votes.R
#
# Checks the default (raked) files; with GERDA_MAILIN_METHOD=proportional, the
# _proportional files of both votes (see code/shared/mailin_raking.R).
#
# 1. Structure: keys, codes, shares, voters = valid + invalid.
# 2. Against the second-vote file: same municipalities and electorates; voters
#    per municipality close (1983-1994); no new turnout above 1.
# 3. Against the official constituency results (federal_wkr_unharm, 2002-2025):
#    votes per constituency and party.
# 4. Against the official county results (raw btwYYYYkreis.csv; 1990-1998 hold
#    first votes; 1980-1987 hold second votes only): first votes per county,
#    invalid votes exactly. 1980 and 1983: against the official constituency
#    results (raw btw80_kerg.csv, btw83_kerg.csv), per constituency and party.
# 5. Links to a candidate list, if GERDA_CANDIDATES_FILE points to one: every
#    constituency x party with first votes for one of the seven parties has
#    exactly one direct candidate. Reads only election year, constituency, party
#    and the direct-candidate indicator; writes nothing. Skipped otherwise.
# 6. The harmonised files federal_muni_harm_21_first / _25_first (02b): the
#    mapping helper reproduces the second-vote harmonised files exactly; same
#    municipalities and electorates as those files; constituency x party totals
#    unchanged.

pacman::p_load(data.table, dplyr, readr, readxl, haschaR)

fail <- function(...) stop(sprintf(...), call. = FALSE)
ok <- function(...) cat("OK  ", sprintf(...), "\n")

source("code/shared/mailin_raking.R")
sfx <- gerda_mailin_suffix()
fv <- as.data.table(readRDS(paste0("data/federal_elections/municipality_level/final/federal_muni_unharm_first", sfx, ".rds")))
sv <- as.data.table(readRDS(paste0("data/federal_elections/municipality_level/final/federal_muni_unharm", sfx, ".rds")))
years <- c(1980, 1983, 1990, 1994, 1998, 2002, 2005, 2009, 2013, 2017, 2021, 2025)

meta_cols <- c("ags", "election_year", "election_date", "ags_name", "state_name", "state", "county", "wkr_nr",
               "eligible_voters", "number_voters", "valid_votes", "invalid_votes", "turnout",
               "flag_no_mailin_district", "flag_wkr_split", "flag_pooled", "flag_naive_turnout_above_1")
derived <- c("cdu_csu", "far_right", "far_left", "far_left_w_linke")
party_cols <- setdiff(names(fv), c(meta_cols, derived))
stopifnot(all(meta_cols %in% names(fv)), all(derived %in% names(fv)))

# votes per row and party (long), from shares
votes_long <- function(x) {
  l <- melt(x[!is.na(valid_votes), c("election_year", "ags", "wkr_nr", "valid_votes", party_cols), with = FALSE],
            id.vars = c("election_year", "ags", "wkr_nr", "valid_votes"),
            variable.name = "party", value.name = "share", variable.factor = FALSE)
  l[!is.na(share), .(election_year, ags, wkr_nr, party, votes = share * valid_votes)]
}
vl <- votes_long(fv)

# 1. Structure -------------------------------------------------------------------
if (!identical(sort(unique(fv$election_year)), years)) fail("election years: %s", paste(unique(fv$election_year), collapse = " "))
if (anyDuplicated(fv[, .(election_year, ags, wkr_nr)])) fail("duplicate (election_year, ags, wkr_nr)")
if (!is.character(fv$ags) || any(nchar(fv$ags) != 8)) fail("ags not 8-character strings")
if (!is.character(fv$wkr_nr) || any(nchar(fv$wkr_nr) != 3)) fail("wkr_nr not 3-character strings")
x <- fv[!is.na(valid_votes)]
if (any(x$number_voters != x$valid_votes + x$invalid_votes)) fail("number_voters != valid + invalid")
s <- x[valid_votes > 0, rowSums(.SD, na.rm = TRUE), .SDcols = c(party_cols)]
if (any(abs(s - 1) > 1e-9)) fail("party shares do not add up to 1 in %d rows", sum(abs(s - 1) > 1e-9))
if (any(abs(vl$votes - round(vl$votes)) > 1e-6)) fail("shares x valid votes are not whole votes")
vl[, votes := round(votes)]
# NA rows are exactly the pooled donors
na_rows <- fv[is.na(valid_votes)]
if (any(na_rows$flag_pooled != 1)) fail("rows without votes that are not pooled donors")
# a party is NA in a whole constituency or in none of its rows (rows without
# valid votes have no shares)
z <- vl[, .(n = .N), by = .(election_year, wkr_nr, party)]
rows_wkr <- fv[valid_votes > 0, .(n_rows = .N), by = .(election_year, wkr_nr)]
z <- merge(z, rows_wkr, by = c("election_year", "wkr_nr"))
if (any(z$n != z$n_rows)) fail("parties missing in part of a constituency: %d cells", sum(z$n != z$n_rows))
# split municipalities flagged
sp <- fv[, .(n = .N, f = max(flag_wkr_split)), by = .(election_year, ags)]
if (any((sp$n > 1) != (sp$f == 1))) fail("flag_wkr_split does not match the rows")
ok("structure: %d rows, %d party columns, %d municipality-years split across constituencies",
   nrow(fv), length(party_cols), sum(sp$n > 1))

# 2. Second-vote file ------------------------------------------------------------
a <- fv[, .(fe = if (all(is.na(eligible_voters))) NA_real_ else sum(eligible_voters, na.rm = TRUE), in_fv = TRUE),
        by = .(election_year, ags)]
b <- sv[election_year %in% years, .(election_year, ags, se = eligible_voters, in_sv = TRUE)]
m <- merge(a, b, by = c("election_year", "ags"), all = TRUE)
only_fv <- m[is.na(in_sv)]
only_sv <- m[is.na(in_fv)]
# pooled donors: NA in the first-vote file; the 1990 ones are counted in a
# neighbour by the first-vote file only
donors90 <- m[in_fv & in_sv & is.na(fe) & !is.na(se)]
if (!setequal(donors90[, paste(election_year, ags)], c("1990 12031300", "1990 15336630", "1990 16024020"))) {
  print(donors90); fail("unexpected rows without votes")
}
diff_e <- m[!is.na(fe) & !is.na(se) & fe != se]
# Known (1990): the second-vote polling-district file books two RP villages on a
# neighbour, and four municipalities split their polling districts differently;
# each pair adds up.
known_only_fv <- c("1990 07131081", "1990 07336098")
known_diff <- c("1990 01058130", "1990 01058171", "1990 07131025", "1990 07336097",
                "1990 08237073", "1990 08237074")
if (!setequal(only_fv[, paste(election_year, ags)], known_only_fv)) {
  print(only_fv); fail("municipalities only in the first-vote file")
}
if (nrow(only_sv)) { print(only_sv); fail("municipalities only in the second-vote file") }
receivers90 <- c("1990 12031310", "1990 15336360", "1990 16024030")
if (!setequal(diff_e[, paste(election_year, ags)], c(known_diff, receivers90))) {
  print(diff_e); fail("electorates differ from the second-vote file")
}
# each pair separately
pair_of <- c("01058171" = "01058130", "07131081" = "07131025", "07336098" = "07336097", "08237074" = "08237073",
             "12031300" = "12031310", "15336630" = "15336360", "16024020" = "16024030")
pairs <- m[paste(election_year, ags) %in% c(known_only_fv, known_diff, receivers90, donors90[, paste(election_year, ags)])]
pairs[, g := fcoalesce(unname(pair_of[ags]), ags)]
pg <- pairs[, .(fe = sum(fe, na.rm = TRUE), se = sum(se, na.rm = TRUE), n = .N), by = g]
if (nrow(pg) != 7 || any(pg$n != 2) || any(pg$fe != pg$se)) { print(pg); fail("1990 known differences do not add up per pair") }
tot <- merge(fv[, .(fe = sum(eligible_voters, na.rm = TRUE)), by = election_year],
             sv[election_year %in% years, .(se = sum(eligible_voters, na.rm = TRUE)), by = election_year])
if (any(tot$fe != tot$se)) { print(tot); fail("national electorate differs from the second-vote file") }
ok("second-vote file: same municipalities and electorates (1990: %d known differences that add up)",
   length(known_only_fv) + length(known_diff))

# Voters against the second-vote file. Where a municipality's postal votes sit
# in its ballot-box row and the script reads it as a member of a joint mail-in
# district (or the weights are missing), it gets postal votes twice. Calibrated
# on the builds of 2026-12-03: before the classification of 1983-1994 (mailin_wbz())
# Baden-Württemberg 1990 averaged 14.4 voters per municipality off, and Lower
# Saxony 1994 58.8 before its polling-card counts were taken from the
# second-vote file. Exempt: Bayern 1994 (the first-vote file itself spreads
# Verwaltungsgemeinschaften's postal votes over their members) and Thüringen 1994
# (the second-vote county pools give municipalities a share of joint districts of
# another constituency).
vv <- merge(fv[!is.na(eligible_voters), .(fb = sum(number_voters), fe = sum(eligible_voters)), by = .(election_year, ags)],
            sv[, .(election_year, ags, sb = number_voters, se = eligible_voters)], by = c("election_year", "ags"))
vs <- vv[election_year %in% c(1983, 1990, 1994), .(d = mean(abs(fb - sb))), by = .(election_year, state = substr(ags, 1, 2))]
vs_bad <- vs[d > 5 & !paste(election_year, state) %in% c("1994 09", "1994 16")]
if (nrow(vs_bad)) { print(vs_bad); fail("first-vote voters far from second-vote voters") }
# turnout above 1 that the second-vote file does not have. Known: Grosselfingen
# 1983 (its county's only joint mail-in district is coded to its constituency,
# where it is nearly the only member) and six 1998 municipalities that hold the
# postal votes of their Verwaltungsgemeinschaft (see 01b)
known_t1 <- c("1983 08417023", "1998 09181142", "1998 09671152", "1998 14173080", "1998 14177010",
              "1998 14193270", "1998 14374390")
t1 <- vv[fe > 0 & se > 0 & fb / fe > 1 & sb / se <= 1]
if (!setequal(t1[, paste(election_year, ags)], known_t1)) { print(t1); fail("first-vote turnout above 1") }
ok("second-vote file: voters per municipality within 5 on average per state 1983-1994 (max %.1f; Bayern and Thüringen 1994 exempt); %d known turnouts above 1",
   max(vs[!paste(election_year, state) %in% c("1994 09", "1994 16"), d]), length(known_t1))

# 3. Constituency file, 2002-2025 --------------------------------------------------
wl <- as.data.table(readRDS("data/federal_elections/wahlkreis_level/final/federal_wkr_unharm_long.rds"))[stimme == "erststimme"]
lv <- vl[election_year >= 2002, .(votes = sum(votes)), by = .(election_year, wkr_nr, party)]
# the constituency file reaches back to 1949; 1980 and 1983 are checked in 4b
lw <- wl[votes > 0 & election_year >= 2002, .(votes_w = sum(votes)), by = .(election_year, wkr_nr, party)]
cw <- merge(lv, lw, by = c("election_year", "wkr_nr", "party"), all = TRUE)
cw[, d := fcoalesce(votes, 0) - fcoalesce(votes_w, 0)]
# Berlin 2021: the constituency file holds the result after the repeat election
# of 11 February 2024; the polling-district file the count of 26 September 2021.
berlin21 <- cw$election_year == 2021 & cw$wkr_nr %in% sprintf("%03d", 75:86)
bad <- cw[!berlin21 & (is.na(votes) | is.na(votes_w) | abs(d) > 25)]
if (nrow(bad)) { print(bad); fail("first votes differ from the constituency file") }
print(cw[!berlin21, .(cells = .N, exact = sum(d == 0), max_abs = max(abs(d)), sum_abs = sum(abs(d))), by = election_year])
ok("constituency file 2002-2025: every constituency x party within 25 votes (Berlin 2021 excepted)")
el <- merge(fv[election_year >= 2002, .(A = sum(eligible_voters, na.rm = TRUE)), by = .(election_year, wkr_nr)],
            unique(wl[, .(election_year, wkr_nr, Aw = eligible_voters)]), by = c("election_year", "wkr_nr"))
el <- el[!(election_year == 2021 & wkr_nr %in% sprintf("%03d", 75:86))]
if (any(el$A != el$Aw)) { print(el[A != Aw]); fail("electorate per constituency differs") }
ok("constituency file 2002-2025: electorates identical")

# 4. County files, 1983-1998 -------------------------------------------------------
read_kreis_first <- function(year) {
  l <- iconv(readLines(sprintf("data/federal_elections/county_level/raw/btw%dkreis.csv", year), warn = FALSE), "latin1", "UTF-8")
  h <- strsplit(l[5], ";")[[1]]
  ballot <- strsplit(l[6], ";")[[1]]
  ballot <- c(ballot, rep("", length(h) - length(ballot)))
  rows <- l[7:length(l)]
  rows <- rows[grepl("^[A-Z]{2};[0-9]{5};", rows)]
  x <- as.data.table(do.call(rbind, lapply(strsplit(rows, ";"), function(r) c(r, rep("", length(h) - length(r)))[seq_along(h)])))
  first <- which(ballot == "Erststimmen")
  if (!length(first)) return(NULL)
  out <- data.table(county = x[[2]])
  for (k in first) out[[h[k]]] <- as.numeric(gsub("[^0-9]", "", x[[k]]))
  out
}
map_k <- c("Gültige" = "valid_votes", "Ungültige" = "invalid_votes", "CDU" = "cdu", "CSU" = "csu", "SPD" = "spd", "FDP" = "fdp", "F.D.P." = "fdp",
           "GRÜNE" = "gruene", "B90/Gr" = "gruene", "PDS" = "linke_pds")
for (y in c(1990, 1994, 1998)) {
  k <- read_kreis_first(y)
  if (is.null(k)) fail("%d: no first votes in the county file", y)
  keep <- intersect(names(map_k), names(k))
  k <- melt(k[, c("county", keep), with = FALSE], id.vars = "county", variable.name = "var",
            value.name = "official", variable.factor = FALSE)
  k[, var := map_k[var]]
  k <- k[, .(official = sum(official, na.rm = TRUE)), by = .(county, var)]
  g <- rbind(vl[election_year == y & party %in% k$var, .(county = substr(ags, 1, 5), var = party, v = votes)],
             fv[election_year == y & !is.na(valid_votes), .(county = substr(ags, 1, 5), var = "valid_votes", v = valid_votes)],
             fv[election_year == y & !is.na(valid_votes), .(county = substr(ags, 1, 5), var = "invalid_votes", v = invalid_votes)])
  g <- g[, .(gerda = sum(v)), by = .(county, var)]
  # Berlin and Hamburg are one municipality in GERDA
  k[substr(county, 1, 2) == "11", county := "11000"]
  k <- k[, .(official = sum(official)), by = .(county, var)]
  cc <- merge(k, g, by = c("county", "var"), all = TRUE)
  cc[, d := fcoalesce(gerda, 0) - fcoalesce(official, 0)]
  # The county files book the state-level joint mail-in districts of 1994 and
  # 1998 on pseudo-counties xx999, which GERDA spreads over the state's
  # municipalities (federal_wk_pools()): compare those states in total.
  pseudo <- unique(substr(cc$county[endsWith(cc$county, "999")], 1, 2))
  cc[, unit := fifelse(substr(county, 1, 2) %in% pseudo, substr(county, 1, 2), county)]
  cu <- cc[, .(official = sum(official, na.rm = TRUE), gerda = sum(gerda, na.rm = TRUE)), by = .(unit, var)]
  cu[, d := gerda - official]
  # apply_mailin_raking() rounds each member's mail-in total on its own, so a
  # state pool of a few hundred members can gain or lose ~0.01% of its votes
  cu[, tol := fifelse(nchar(unit) == 2, pmax(50, 2e-4 * official), 50)]
  print(cu[nchar(unit) == 2 & d != 0])
  bad <- cu[abs(d) > tol]
  if (nrow(bad)) { print(bad[order(-abs(d))]); fail("%d: first votes differ from the county file", y) }
  # invalid votes are allocated exactly (largest remainder), so they must match
  # (this confirms, e.g., the 1994 village whose 246 first votes were all invalid
  # and the 7.5 % invalid in Kreis 12064 in 1998)
  if (cu[var == "invalid_votes", any(d != 0)]) { print(cu[var == "invalid_votes" & d != 0]); fail("%d: invalid first votes differ from the county file", y) }
  ok("county file %d: invalid votes exact; valid votes and CDU/CSU/SPD/FDP/GRÜNE/PDS within 50 votes in all %d counties (states %s compared in total, within 0.02%%); max %d",
     y, uniqueN(cu$unit), if (length(pseudo)) paste(pseudo, collapse = ", ") else "none", as.integer(max(abs(cu$d))))
}

# 4b. Official constituency results, 1980 and 1983 -------------------------------------
# The county files of these years hold second votes only. The Bundeswahlleiterin's
# constituency results (raw btw80_kerg.csv, btw83_kerg.csv in
# data/federal_elections/wahlkreis_level/raw/, which also give the national
# result) are the independent check. Eligible voters and invalid votes are kept
# exactly; party votes move by the rounding of the mail-in allocation, so 1983
# is allowed 15 votes per constituency and 50 nationally. 1980 has no joint
# mail-in districts, so it must match exactly.
read_kerg_first <- function(year) {
  path <- sprintf("data/federal_elections/wahlkreis_level/raw/BTW%02d/btw%02d_kerg.csv", year %% 100, year %% 100)
  if (!file.exists(path)) fail("%d: %s not found", year, path)
  l <- iconv(readLines(path, warn = FALSE), "latin1", "UTF-8")
  h <- strsplit(l[6], ";")[[1]]
  b <- strsplit(l[7], ";")[[1]]
  b <- c(b, rep("", length(h) - length(b)))
  rows <- l[grepl("^[0-9]+;", l)]
  x <- do.call(rbind, lapply(strsplit(rows, ";"), function(r) c(r, rep("", length(h) - length(r)))[seq_along(h)]))
  out <- data.table(nr = as.integer(x[, 1]), eligible_voters = as.numeric(x[, 4]), number_voters = as.numeric(x[, 5]))
  for (k in which(b == "Erststimmen")) {
    v <- as.numeric(x[, k])
    v[is.na(v)] <- 0
    out[[h[k]]] <- if (h[k] %in% names(out)) out[[h[k]]] + v else v
  }
  out
}
map_kerg <- c("eligible_voters" = "eligible_voters", "number_voters" = "number_voters", "Ungültige" = "invalid_votes",
              "Gültige" = "valid_votes", "S P D" = "spd", "C D U" = "cdu", "C S U" = "csu", "F.D.P." = "fdp",
              "BUERGERP" = "buergerpartei", "C.B.V." = "cbv", "D K P" = "dkp", "GRUENE" = "gruene", "E A P" = "eap",
              "K B W" = "kbw", "N P D" = "npd", "V" = "v", "D F P" = "dfp", "D U" = "du_uap", "U A P" = "du_uap",
              "B W K" = "bwk", "K P D" = "kpd", "OE D P" = "odp", "U S D" = "ust", "UEBRIGE" = "other")
counts4 <- c("eligible_voters", "number_voters", "invalid_votes", "valid_votes")
for (y in c(1980, 1983)) {
  k <- read_kerg_first(y)
  if (any(!setdiff(names(k), "nr") %in% names(map_kerg))) fail("%d: unknown columns in the constituency file: %s", y,
                                                              paste(setdiff(names(k), c("nr", names(map_kerg))), collapse = ", "))
  k <- melt(k, id.vars = "nr", variable.name = "src", value.name = "official", variable.factor = FALSE)
  k[, var := map_kerg[src]]
  k <- k[, .(official = sum(official)), by = .(nr, var)]
  wk <- k[nr >= 1 & nr <= 248]
  # the file's own national row (999, without Berlin) is the sum of its constituencies
  nat <- merge(wk[, .(s = sum(official)), by = var], k[nr == 999, .(var, official)], by = "var")
  if (nrow(nat) != uniqueN(wk$var) || any(nat$s != nat$official)) { print(nat[s != official]); fail("%d: constituency file does not add up", y) }
  x <- fv[election_year == y]
  g <- rbind(melt(x[, c("wkr_nr", counts4), with = FALSE], id.vars = "wkr_nr", variable.name = "var",
                  value.name = "v", variable.factor = FALSE),
             vl[election_year == y, .(wkr_nr, var = party, v = votes)])
  g <- g[, .(gerda = sum(v, na.rm = TRUE)), by = .(nr = as.integer(wkr_nr), var)]
  if (!setequal(unique(g$nr), wk$nr)) fail("%d: constituencies differ from the constituency file", y)
  # a party with first votes in GERDA must be in the file
  extra <- setdiff(g[gerda != 0, unique(var)], wk$var)
  if (length(extra)) fail("%d: first votes for parties not in the constituency file: %s", y, paste(extra, collapse = ", "))
  cc <- merge(wk, g, by = c("nr", "var"), all.x = TRUE)
  cc[, d := round(fcoalesce(gerda, 0) - official, 6)]
  tol <- if (y == 1980) 0 else 15
  bad <- cc[(var %in% c("eligible_voters", "invalid_votes") & d != 0) | abs(d) > tol]
  if (nrow(bad)) { print(bad[order(-abs(d))]); fail("%d: first votes differ from the official constituency results", y) }
  dn <- cc[, .(d = sum(d)), by = var]
  if (dn[, any(abs(d) > if (y == 1980) 0 else 50)]) { print(dn[d != 0]); fail("%d: first votes differ from the official national result", y) }
  ok("constituency file %d: all 248 constituencies, eligible voters and invalid votes exact; voters, valid votes and %d parties within %d votes (max %d; nationally max %d)",
     y, uniqueN(cc$var) - 4, tol, as.integer(max(abs(cc$d))), as.integer(max(abs(dn$d))))
}

# 5. Candidates ------------------------------------------------------------------
# GERDA_CANDIDATES_FILE: a local CSV with one row per candidacy and the columns
# elec_year, party, elec_district and direct_cand (1 = direct candidate).
cand_file <- Sys.getenv("GERDA_CANDIDATES_FILE")
if (!nzchar(cand_file) || !file.exists(cand_file)) {
  cat("SKIP candidates: GERDA_CANDIDATES_FILE is not set or not found\n")
} else {
  cand <- fread(cand_file, select = c("elec_year", "party", "elec_district", "direct_cand"))
  cand <- cand[direct_cand == 1, .(election_year = elec_year, wkr_nr = sprintf("%03d", elec_district), cparty = party)]
  if (anyDuplicated(cand)) fail("candidates data: duplicate direct candidates")
  pmap <- c(cdu_csu = "cdu_csu", spd = "spd", fdp = "fdp", greens = "gruene", left = "linke_pds", afd = "afd", bsw = "bsw")
  cand[, party := pmap[cparty]]
  g <- rbind(vl[party %in% pmap & party != "cdu_csu", .(election_year, wkr_nr, party)],
             vl[party %in% c("cdu", "csu", "cdu_csu"), .(election_year, wkr_nr, party = "cdu_csu")])
  g <- unique(g)
  cm <- merge(g[, .(election_year, wkr_nr, party, votes = TRUE)],
              cand[election_year %in% years, .(election_year, wkr_nr, party, candidate = TRUE)],
              by = c("election_year", "wkr_nr", "party"), all = TRUE)
  res <- cm[, .(cells = .N, linked = sum(votes & candidate, na.rm = TRUE),
                votes_no_candidate = sum(is.na(candidate)), candidate_no_votes = sum(is.na(votes))),
            by = .(election_year, party)][order(election_year, party)]
  print(res, nrows = 200)
  cat(sprintf("     candidates: %d of %d constituency x party cells link one to one; %d with votes but no candidate, %d candidates without votes\n",
              sum(res$linked), sum(res$cells), sum(res$votes_no_candidate), sum(res$candidate_no_votes)))
  if (any(res$votes_no_candidate > 0)) fail("constituency x party cells with first votes but no direct candidate")
  # Known: the candidates data list a direct candidate where the official
  # results show no first votes (1980 Wahlkreis 244, GRÜNE; 2013 Wahlkreis 247
  # Aschaffenburg, AfD; the constituency file agrees). Reported to the
  # candidates project, not changed here.
  nov <- cm[is.na(votes), paste(election_year, wkr_nr, party)]
  if (!setequal(nov, c("1980 244 gruene", "2013 247 afd"))) { print(cm[is.na(votes)]); fail("candidates without first votes") }
  ok("candidates: every cell with votes has one direct candidate; the 2 known candidates without votes")
}

# 6. Harmonised files ----------------------------------------------------------------
source("code/shared/federal_pre1990.R")
source("code/shared/federal_harm_map.R")
sv0 <- as.data.table(gerda_pre1990_drop(as.data.frame(sv)))
for (tg in c("21", "25")) {
  tcol <- paste0("ags_", tg)
  fh <- as.data.table(readRDS(sprintf("data/federal_elections/municipality_level/final/federal_muni_harm_%s_first%s.rds", tg, sfx)))
  sh <- as.data.table(readRDS(sprintf("data/federal_elections/municipality_level/final/federal_muni_harm_%s%s.rds", tg, sfx)))

  # (a) the helper reproduces the second-vote harmonisation of 02 / 03
  mp <- as.data.table(federal_harm_map(sv0, tg))
  y <- merge(sv0[, .(ags, election_year, eligible_voters, number_voters, valid_votes, flag_pooled)], mp,
             by = c("ags", "election_year"), allow.cartesian = TRUE)
  h <- y[, .(pooled_only = all(flag_pooled == 1 & is.na(valid_votes)),
             e = round(sum(eligible_voters * pop_cw, na.rm = TRUE)),
             n = round(sum(number_voters * pop_cw, na.rm = TRUE)),
             v = round(sum(valid_votes * pop_cw, na.rm = TRUE)),
             f = max(flag_unsuccessful_naive_merge)), by = c(tcol, "election_year")]
  h[pooled_only == TRUE, c("e", "n", "v") := NA]
  setnames(h, tcol, "ags")
  cmp <- merge(h, sh[, .(ags, election_year, pe = eligible_voters, pn = number_voters, pv = valid_votes,
                         pf = flag_unsuccessful_naive_merge)], by = c("ags", "election_year"), all = TRUE)
  same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)
  bad <- cmp[!(same(e, pe) & same(n, pn) & same(v, pv) & same(f, pf))]
  if (nrow(bad)) { print(head(bad, 20)); fail("harm_%s: the mapping helper does not reproduce federal_muni_harm_%s (%d rows)", tg, tg, nrow(bad)) }
  ok("harm_%s: mapping helper reproduces federal_muni_harm_%s exactly (%d municipality-years)", tg, tg, nrow(cmp))

  # (b) same municipality-years as the second-vote file
  a <- fh[, .(fe = if (all(is.na(eligible_voters))) NA_real_ else sum(eligible_voters, na.rm = TRUE), rows = .N),
          by = .(ags, election_year)]
  b <- sh[election_year %in% years, .(ags, election_year, se = eligible_voters)]
  m <- merge(a, b, by = c("ags", "election_year"), all = TRUE)
  if (m[is.na(rows), .N]) { print(m[is.na(rows)]); fail("harm_%s: municipality-years missing from the first-vote file", tg) }
  # Waldorf and Theisbergstegen (1990) have their own rows in the first-vote
  # file only (section 2), and keep their own codes in 2021 and 2025
  only_fh <- m[!paste(ags, election_year) %in% sh[, paste(ags, election_year)]]
  if (!setequal(only_fh[, paste(election_year, ags)], known_only_fv)) { print(only_fh); fail("harm_%s: municipality-years only in the first-vote file", tg) }
  if (m[!is.na(se) & is.na(fe), .N]) { print(m[!is.na(se) & is.na(fe)]); fail("harm_%s: rows without votes differ", tg) }
  # electorates: equal up to rounding of split rows, apart from the 1990 code
  # differences of section 2, which add up
  m[, d := fe - se]
  off <- m[!is.na(d) & abs(d) > rows - 1]
  print(off)
  if (nrow(off[election_year != 1990])) fail("harm_%s: electorates differ from the second-vote file", tg)
  if (sum(off$d) + sum(only_fh$fe) != 0) fail("harm_%s: 1990 electorate differences do not add up", tg)
  ok("harm_%s: same municipality-years as federal_muni_harm_%s (plus the 2 of 1990); electorates equal up to rounding (%d 1990 differences that add up)",
     tg, tg, nrow(off))

  # (c) constituency x party totals are unchanged
  hl <- melt(fh[!is.na(valid_votes), c("election_year", "wkr_nr", "valid_votes", party_cols), with = FALSE],
             id.vars = c("election_year", "wkr_nr", "valid_votes"), variable.name = "party", value.name = "share",
             variable.factor = FALSE)[!is.na(share)]
  ht <- hl[, .(vh = sum(share * valid_votes), nrow = .N), by = .(election_year, wkr_nr, party)]
  ut <- vl[, .(vu = sum(votes)), by = .(election_year, wkr_nr, party)]
  ct <- merge(ht, ut, by = c("election_year", "wkr_nr", "party"), all = TRUE)
  if (ct[is.na(vh) | is.na(vu), .N]) { print(ct[is.na(vh) | is.na(vu)]); fail("harm_%s: constituency x party cells differ", tg) }
  # shares x rounded valid votes: within half a vote per row
  bad <- ct[abs(vh - vu) > nrow / 2 + 0.5]
  if (nrow(bad)) { print(bad); fail("harm_%s: constituency x party totals changed", tg) }
  ok("harm_%s: all %d constituency x party totals unchanged (max difference %.2f votes from rounding)",
     tg, nrow(ct), max(abs(ct$vh - ct$vu)))
}
cat("All checks passed.\n")
