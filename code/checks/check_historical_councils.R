# Checks of the historical council tables 1969-1990 (December 2026)
#
# Redoes the transcription checks of the NRW, BW and SH tables (pull request
# 16) in independent code, adds cross-checks against other GERDA data, and
# checks that the published files reproduce the raw tables. Run after
# 01_municipal_unharm.R and 01_county_elec_unharm.R:
#   Rscript --no-init-file code/checks/check_historical_councils.R
# Hard failures (a published value that does not reproduce the raw table, a
# printed total that no longer matches) stop the script; known source
# differences are listed and counted, and pinned so that a new one stops it.
#
# The printed totals used in sections 2 and 3 were transcribed together with
# the tables (review/gap_tables_2026-12-17/evidence/ on the PR 16
# branch); a copy of the three files sits in
# data/municipal_elections/raw/nrw/historical_1969_1989/evidence/ and
# data/county_elections/raw/Kreistagswahlen/Schleswig-Holstein/historical_1974_1990/evidence/.

suppressMessages({
  library(data.table)
})
source(here::here("code/municipality_elections/historical_councils_1969_1990.R"))

fails <- character()
fail <- function(...) {
  msg <- paste0(...)
  message("FAIL: ", msg)
  fails <<- c(fails, msg)
}
ok <- function(...) message("ok: ", paste0(...))

nrw <- hist_read(hist_councils_paths$nrw, c("ags", "kreis_1969", "amt_1969"))
bw <- hist_read(hist_councils_paths$bw)
shc <- hist_sh_read_councils()
shk <- as.data.frame(rbindlist(list(hist_read(hist_councils_paths$sh_kw_7482),
                                    hist_read(hist_councils_paths$sh_kw_8690)),
                               use.names = TRUE, fill = TRUE))
bwk <- hist_read(hist_councils_paths$bw_kt, c("unit_id", "landkreis_code", "seat_ags"))

sum0 <- function(x) sum(x, na.rm = TRUE)

# --- 1. Row checks (also enforced in the build) -------------------------------
hist_check_rows(nrw, hist_nrw_parties, "NRW")
hist_check_rows(bw, hist_bw_parties, "BW", "seats_majority", "votes_majority")
bwk$ags <- bwk$unit_id
hist_check_rows(bwk, hist_bw_parties, "BW Kreistag", "seats_majority", "votes_majority")
shk$seats_total <- NA_real_
hist_check_rows(shk, hist_sh_parties, "SH Kreiswahl")
ok("row sums: party votes = valid votes, party seats = seats_total (all tables)")

# valid + invalid = voters where both are printed
vi <- function(d, inv, label) {
  r <- !is.na(d$valid_votes) & !is.na(d[[inv]]) & !is.na(d$number_voters)
  bad <- r & abs(d$valid_votes + d[[inv]] - d$number_voters) > 0.5
  message(sprintf("  %s: valid + invalid != voters in %d of %d rows", label, sum(bad), sum(r)))
  d[bad, ]
}
nrw_vi <- vi(nrw[nrw$election_year > 1969, ], "invalid_votes", "NRW 1975-1989")
# The transcription flags two of these (Schmallenberg 1975, Bad Lippspringe
# 1975, column flag_check); pin the set
stopifnot(nrow(nrw_vi) <= 5)
print(nrw_vi[, c("ags", "ags_name", "election_year", "unit_level", "number_voters", "valid_votes", "invalid_votes")])
bw_vi <- bw
bw_vi$valid_votes <- bw_vi$valid_ballots
bw_vi <- vi(bw_vi, "invalid_ballots", "BW (ballots)")
# A BW voter has at most as many votes as there are seats, so valid votes per
# valid ballot cannot exceed the number of seats.
bw_seats <- pmax(bw$seats_total, bw$seats_to_elect, na.rm = TRUE)
bw_cap <- bw$valid_votes > bw$valid_ballots * bw_seats * 1.001
bw_cap_keys <- sort(paste(bw$ags[bw_cap], bw$election_year[bw_cap]))
message(sprintf("  BW: more valid votes than ballots x seats in %d rows: %s",
                sum(bw_cap), paste(bw_cap_keys, collapse = ", ")))
if (!identical(bw_cap_keys, c("08119093 1980", "08127073 1980", "08127103 1984", "08226066 1980")))
  fail("BW: the rows with more votes than ballots x seats changed")
shk_vi <- vi(shk, "invalid_votes", "SH Kreiswahl")
if (nrow(shk_vi) > 0) fail("SH Kreiswahl valid + invalid != voters")

# --- 2. NRW: printed totals of 1984 and 1989 ---------------------------------
# Units: the Kreistage (Kreis rows) and the councils of the kreisfreie Städte,
# by Regierungsbezirk (third digit of the code: 1/2 Düsseldorf, 3 Köln,
# 4 Aachen (until 1972), 5/6 Münster, 7 Detmold, 8/9 Arnsberg).
pt <- fread(here::here("data/municipal_elections/raw/nrw/historical_1969_1989/evidence/nrw_printed_totals.csv"),
            encoding = "UTF-8")
rb_of <- function(ags) c("1" = "RB Düsseldorf", "2" = "RB Düsseldorf", "3" = "RB Köln",
                         "5" = "RB Münster", "6" = "RB Münster", "7" = "RB Detmold",
                         "8" = "RB Arnsberg", "9" = "RB Arnsberg")[substr(ags, 3, 3)]
named <- c("spd", "cdu_csu", "gruene", "fdp", "dkp", "rep", "voter_groups", "independents")
nrw$other_parties <- hist_rowsum(nrw, setdiff(hist_nrw_parties, named))
map <- c(elig = "eligible_voters", voters = "number_voters", invalid = "invalid_votes",
         valid = "valid_votes", SPD = "spd", CDU = "cdu_csu", GRUENE = "gruene", FDP = "fdp",
         DKP = "dkp", REP = "rep", other_parties = "other_parties", WG = "voter_groups",
         EB = "independents")
n_pt <- 0
for (i in seq_len(nrow(pt))) {
  y <- pt$year[i]; u <- pt$unit[i]
  k <- nrw[nrw$election_year == y & nrw$unit_level %in% c("Kreis", "kreisfreie Stadt"), ]
  k <- switch(u,
              "Nordrhein-Westfalen" = k,
              "kreisfreie Städte" = k[k$unit_level == "kreisfreie Stadt", ],
              "Kreise" = k[k$unit_level == "Kreis", ],
              k[rb_of(k$ags) == u, ])
  for (col in names(map)) {
    got <- sum0(k[[map[[col]]]])
    if (abs(got - pt[[col]][i]) > 0.5) {
      fail(sprintf("NRW printed total %s %s %s: printed %s, table %s", y, u, col, pt[[col]][i], got))
    }
    n_pt <- n_pt + 1
  }
}
ok("NRW: ", n_pt, " printed totals of 1984/1989 compared")

# Kreis electorate against the municipalities inside (same day, same voters;
# the Kreis row is a little larger in every Kreis and year, see nrw_checks.md)
for (y in c(1975, 1979, 1984, 1989)) {
  k <- nrw[nrw$election_year == y & nrw$unit_level == "Kreis", ]
  g <- nrw[nrw$election_year == y & nrw$unit_level == "kreisangehörige Gemeinde", ]
  s <- tapply(g$eligible_voters, substr(g$ags, 1, 5), sum)
  r <- k$eligible_voters / s[substr(k$ags, 1, 5)]
  message(sprintf("  NRW %d: Kreis electorate / sum of municipalities: %.4f-%.4f", y, min(r), max(r)))
  # Wipperfürth 1979 (05374052) prints about 3,000 eligible voters too few
  # (flag_check), which lifts its Kreis to 1.021. Pinned.
  off <- k$ags[is.na(r) | r < 0.995 | r > 1.01]
  if (!identical(off, if (y == 1979) "05374000" else character()))
    fail("NRW ", y, " Kreis electorate off its municipalities: ", paste(off, collapse = ", "))
}
# 1969: codes of the Kreise and their municipalities do not share a prefix in
# every Kreis, so match on the Kreis name the table gives each municipality.
k69 <- nrw[nrw$election_year == 1969 & nrw$unit_level == "Kreis", ]
g69 <- nrw[nrw$election_year == 1969 & nrw$unit_level == "kreisangehörige Gemeinde", ]
k69$kreis_name <- sub(", Kreis$", "", k69$ags_name)
if (!setequal(k69$kreis_name, unique(g69$kreis_1969)))
  fail("NRW 1969: Kreis rows and the Kreise of the municipalities differ")
s69 <- tapply(g69$eligible_voters, g69$kreis_1969, sum)
r69 <- k69$eligible_voters / s69[k69$kreis_name]
message(sprintf("  NRW 1969: Kreis electorate / sum of municipalities: %.4f-%.4f", min(r69), max(r69)))
# Borken, Grevenbroich and Lemgo are 1.011-1.021; no Kreis is below its
# municipalities.
if (any(is.na(r69) | r69 < 0.995 | r69 > 1.025))
  fail("NRW 1969 Kreis electorate off its municipalities: ",
       paste(k69$kreis_name[is.na(r69) | r69 < 0.995 | r69 > 1.025], collapse = ", "))

# NRW 1975: the Landtag was elected on the same day (4 May 1975); the
# electorates of the two elections should be close in every municipality.
st <- readRDS(here::here("data/state_elections/final/state_unharm.rds"))
st75 <- st[st$state == "05" & st$election_year == 1975, c("ags", "eligible_voters", "number_voters")]
g75 <- nrw[nrw$election_year == 1975 & nrw$unit_level != "Kreis", ]
m75 <- merge(g75[, c("ags", "ags_name", "eligible_voters", "number_voters")], st75,
             by = "ags", suffixes = c("_kw", "_ltw"))
r75 <- m75$eligible_voters_kw / m75$eligible_voters_ltw
message(sprintf("  NRW 1975 vs Landtag 1975: %d of %d municipalities matched; electorate ratio %.4f-%.4f, median %.4f; outside 0.98-1.02: %d",
                nrow(m75), nrow(g75), min(r75), max(r75), median(r75), sum(r75 < 0.98 | r75 > 1.02)))
# Düsseldorf, Köln and Bottrop held Monheim, Wesseling and Gladbeck on
# 4 May 1975 (merged on 1 January 1975, split again in 1976); the Landtag rows
# list them apart. Ladbergen and Saerbeck differ by 2-7 %.
print(m75[r75 < 0.98 | r75 > 1.02, ])
stopifnot(setequal(m75$ags[r75 < 0.98 | r75 > 1.02],
                   c("05111000", "05315000", "05512000", "05566032", "05566080")))

# --- 3. SH: printed Kreis totals ---------------------------------------------
spt <- fread(here::here("data/county_elections/raw/Kreistagswahlen/Schleswig-Holstein/historical_1974_1990/evidence/sh_kreis_totals_printed.csv"),
             encoding = "UTF-8")
shall <- as.data.frame(rbindlist(list(shk, shc[shc$ags %in% sh_kreisfreie, ]), use.names = TRUE, fill = TRUE))
shall_seats <- shc
n_spt <- 0; bad_spt <- 0
for (i in seq_len(nrow(spt))) {
  y <- spt$year[i]; kr <- sprintf("01%03d", spt$kreis[i]); col <- spt$column[i]
  src <- if (startsWith(col, "seats_")) shall_seats else shall
  d <- src[src$election_year == y & substr(src$ags, 1, 5) == kr, ]
  got <- sum0(d[[col]])
  n_spt <- n_spt + 1
  if (abs(got - spt$printed_total[i]) > 0.5) {
    bad_spt <- bad_spt + 1
    message(sprintf("  SH %d Kreis %s %s: printed %s, table %s", y, kr, col, spt$printed_total[i], got))
  }
}
if (bad_spt > 0) fail("SH 1974-1982: ", bad_spt, " printed Kreis totals differ")
ok("SH 1974-1982: ", n_spt, " printed Kreis totals compared")

txt <- readLines(here::here("data/county_elections/raw/Kreistagswahlen/Schleswig-Holstein/historical_1974_1990/evidence/sh_kreis_totals_1986_1990_printed.txt"))
n_t <- 0; bad_t <- character()
for (ln in txt) {
  f <- strsplit(trimws(ln), "\\s+")[[1]]
  y <- 1900 + as.integer(substr(f[1], 2, 3)); kr <- sprintf("01%03d", as.integer(f[3]))
  v <- as.numeric(f[-(1:3)])
  d <- shall[shall$election_year == y & substr(shall$ags, 1, 5) == kr, ]
  # C lines: electorate ... voters ... invalid; V lines: valid votes, then the
  # parties in the volume's order (1986 CDU, SPD; 1990 SPD, CDU)
  chk <- if (f[2] == "C") c(eligible_voters = v[1], number_voters = v[4], invalid_votes = v[8]) else
    if (y == 1986) c(valid_votes = v[1], cdu_csu = v[2], spd = v[3]) else
      c(valid_votes = v[1], spd = v[2], cdu_csu = v[3])
  for (col in names(chk)) {
    n_t <- n_t + 1
    got <- sum0(d[[col]])
    if (abs(got - chk[[col]]) > 0.5) bad_t <- c(bad_t, sprintf("%d %s %s printed %s table %s", y, kr, col, chk[[col]], got))
  }
}
message("  SH 1986/1990: ", n_t, " printed totals compared; differ: ", length(bad_t))
for (b in bad_t) message("    ", b)
# Kiel CDU 1986: the Kreis page prints 40368, table 3 prints 40388, and only
# 40388 adds up to Kiel's valid votes (DETAILS.md). Pinned.
stopifnot(identical(bad_t, "1986 01002 cdu_csu printed 40368 table 40388"))

# --- 4. BW Kreistag: the Landkreise add up to the Land row -------------------
lk <- bwk[bwk$unit_level == "landkreis", ]
land <- bwk[bwk$unit_level == "land", ]
for (col in c("eligible_voters", "number_voters", "invalid_ballots", "valid_votes",
              hist_bw_parties, "seats_total", "seats_ausgleich")) {
  if (abs(sum0(lk[[col]]) - sum0(land[[col]])) > 0.5)
    fail(sprintf("BW Kreistag: Landkreise %s sum %s, Land row %s", col, sum0(lk[[col]]), sum0(land[[col]])))
}
ok("BW Kreistag 1984 Land row: ", land$valid_votes, " votes, ", land$seats_total, " seats")

# --- 5. Time series against GERDA's next election ----------------------------
mu <- readRDS(here::here("data/municipal_elections/final/municipal_unharm.rds"))
ts <- function(state, y0, y1) {
  a <- mu[mu$state == state & mu$election_year == y0, c("ags", "eligible_voters")]
  b <- mu[mu$state == state & mu$election_year == y1, c("ags", "eligible_voters")]
  m <- merge(a, b, by = "ags")
  r <- m$eligible_voters.y / m$eligible_voters.x
  message(sprintf("  %s %d -> %d: %d common codes, electorate ratio median %.3f, outside 0.8-1.3: %d",
                  state, y0, y1, nrow(m), median(r), sum(r < 0.8 | r > 1.3)))
  m[r < 0.8 | r > 1.3, ]
}
print(ts("05", 1989, 1994)); print(ts("08", 1984, 1989)); print(ts("08", 1980, 1984))
print(ts("05", 1984, 1989)); print(ts("05", 1979, 1984))

# --- 6. Published files reproduce the raw tables ------------------------------
chk_pub <- function(pub, raw, key, pairs, label) {
  pub <- as.data.frame(pub); raw <- as.data.frame(raw)
  if (nrow(pub) == 0 || nrow(raw) == 0) fail(label, ": empty table")
  pcols <- unique(c(names(pairs), "valid_votes")); rcols <- unique(unname(pairs))
  miss <- c(setdiff(pcols, names(pub)), setdiff(rcols, names(raw)))
  if (length(miss)) fail(label, ": columns missing: ", paste(miss, collapse = ", "))
  # suffix every compared column explicitly: merge() suffixes only shared names,
  # so a pair with different names (cdu -> cdu_csu) would compare nothing
  P <- pub[, c(key, pcols)]; names(P) <- c(key, paste0(pcols, "_pub"))
  R <- raw[, c(key, rcols)]; names(R) <- c(key, paste0(rcols, "_raw"))
  m <- merge(P, R, by = key)
  if (nrow(m) != nrow(raw)) fail(label, ": ", nrow(raw) - nrow(m), " raw rows not published")
  # and no published row of these state-years without a raw row
  extra <- !do.call(paste, pub[key]) %in% do.call(paste, raw[key])
  if (any(extra)) fail(label, ": ", sum(extra), " published rows not in the raw table")
  counts <- c("eligible_voters", "number_voters", "valid_votes", "invalid_votes", "seats_total")
  for (pc in names(pairs)) {
    expect <- m[[paste0(pairs[[pc]], "_raw")]]
    got <- if (pc %in% counts || startsWith(pc, "seats_")) m[[paste0(pc, "_pub")]] else
      m[[paste0(pc, "_pub")]] * m$valid_votes_pub
    stopifnot(length(expect) == nrow(m), length(got) == nrow(m))
    if (pc %in% counts) {
      # a count must be NA exactly where the expected value is NA
      bad <- is.na(expect) != is.na(got) |
        (!is.na(expect) & !is.na(got) & abs(expect - got) > 0.01 + 1e-9 * abs(expect))
    } else {
      # shares and party seats: the build recodes 0 to NA
      e0 <- ifelse(is.na(expect), 0, expect); g0 <- ifelse(is.na(got), 0, got)
      bad <- abs(e0 - g0) > 0.01 + 1e-9 * abs(e0)
    }
    bad[is.na(bad)] <- TRUE
    if (any(bad)) fail(label, " ", pc, ": ", sum(bad), " rows differ")
  }
  ok(label, ": ", nrow(m), " rows reproduce the raw table (", length(pairs), " columns)")
}
mun <- function(st) mu[mu$state == st & mu$election_year < 1994, ]
mpairs <- c(eligible_voters = "eligible_voters", number_voters = "number_voters",
            valid_votes = "valid_votes", cdu_csu = "cdu_csu", spd = "spd", fdp = "fdp",
            gruene = "gruene", seats_cdu_csu = "seats_cdu_csu", seats_spd = "seats_spd",
            seats_fdp = "seats_fdp", seats_gruene = "seats_gruene", seats_total = "seats_total")
# Expected values: the raw tables plus the two documented changes, applied here
# from the metadata files themselves: the BW 1980 re-determination of
# 14.07.1981 (five Gemeinden) and the voter counts withheld where the votes
# exceed what the printed voters could cast.
fx <- fread(here::here("data/municipal_elections/metadata/bw_1980_neufeststellung.csv"),
            colClasses = list(character = c("ags", "column")), encoding = "UTF-8")
for (i in seq_len(nrow(fx))) {
  r <- which(bw$ags == fx$ags[i] & bw$election_year == fx$election_year[i])
  if (length(r) != 1 || bw[[fx$column[i]]][r] != fx$published_value[i])
    fail("BW re-determination: ", fx$ags[i], " ", fx$column[i], " no longer matches the table")
  else bw[[fx$column[i]]][r] <- fx$corrected_value[i]
}
vfix <- fread(here::here("data/municipal_elections/metadata/voter_count_corrections.csv"),
              colClasses = list(character = "ags"))
withhold <- function(raw) {
  k <- match(paste(raw$ags, raw$election_year), paste(vfix$ags, vfix$election_year))
  r <- !is.na(k)
  raw$number_voters[r] <- vfix$corrected_voters[k[r]]
  message("  ", sum(r), " voter counts withheld or corrected in this table")
  raw
}
bw <- withhold(bw)
stopifnot(sum(is.na(bw$number_voters)) == 3)
nm <- withhold(nrw[nrw$unit_level != "Kreis", ])
stopifnot(sum(is.na(nm$number_voters)) == 1)
nm$npd_heimat <- nm$npd; nm$seats_npd_heimat <- nm$seats_npd
chk_pub(mun("05"), nm, c("ags", "election_year"),
        c(mpairs, npd_heimat = "npd_heimat", seats_npd_heimat = "seats_npd_heimat"), "municipal NRW 1969-1989")
bwl <- bw[is.na(bw$votes_majority), ]
chk_pub(mun("08")[mun("08")$election_year < 1989, ], bw, c("ags", "election_year"),
        mpairs[c("eligible_voters", "number_voters", "valid_votes", "seats_total")],
        "municipal BW 1975-1984 (counts)")
chk_pub(mun("08")[mun("08")$election_year < 1989 & mun("08")$flag_majority_vote %in% 0, ], bwl,
        c("ags", "election_year"), mpairs, "municipal BW 1975-1984 list elections")
mw_pub <- mu[mu$state == "08" & mu$election_year < 1989 & mu$flag_majority_vote %in% 1, ]
if (nrow(mw_pub) != sum(!is.na(bw$votes_majority)) || any(abs(mw_pub$other - 1) > 1e-9) ||
    any(!is.na(as.matrix(mw_pub[, c("cdu_csu", "spd", "fdp", "gruene")]))))
  fail("BW Mehrheitswahl rows not published as other = 1")
shm <- shc[shc$ags %in% sh_kreisfreie, ]
shm$npd_heimat <- shm$npd; shm$seats_npd_heimat <- shm$seats_npd
chk_pub(mun("01"), shm, c("ags", "election_year"), mpairs, "municipal SH 1974-1990")
if (any(mu$state == "01" & mu$election_year < 1994 & !mu$ags %in% sh_kreisfreie))
  fail("municipal SH before 1994 holds a kreisangehörige Gemeinde")

cu <- readRDS(here::here("data/county_elections/final/county_elec_unharm.rds"))
cpairs <- c(eligible_voters = "eligible_voters", number_voters = "number_voters",
            valid_votes = "valid_votes", cdu = "cdu_csu", spd = "spd", fdp = "fdp")
ck <- nrw[nrw$unit_level != "kreisangehörige Gemeinde", ]
ck$ags[ck$ags_name == "Düsseldorf-Mettmann, Kreis"] <- "05132000"
ck$ags[ck$ags_name == "Rees, Kreis"] <- "05138000"
ck$ags[ck$ags_name == "Iserlohn, Kreis"] <- "05835000"
chk_pub(cu[cu$state == "05" & cu$election_year < 1999, ], ck, c("ags", "election_year"),
        c(cpairs, waehlergruppen = "voter_groups", npd = "npd"), "county NRW 1969-1989")
chk_pub(cu[cu$state == "01" & cu$election_year < 1998, ], shall, c("ags", "election_year"),
        c(cpairs, ssw = "ssw", invalid_votes = "invalid_votes"), "county SH 1974-1990")
lk$ags <- paste0("08", lk$landkreis_code, "000")
chk_pub(cu[cu$state == "08" & cu$election_year == 1984, ], lk, c("ags", "election_year"),
        c(cpairs, waehlervereinigungen = "voter_groups", gemeinsame_wv = "joint_lists"),
        "county BW 1984")
new_mu <- mu[(mu$state %in% c("01", "05") & mu$election_year < 1994) |
               (mu$state == "08" & mu$election_year < 1989), ]
new_cu <- cu[cu$state %in% c("01", "05", "08") & cu$election_year < 1994, ]
stopifnot(!anyDuplicated(new_cu[c("ags", "election_year")]),
          !anyDuplicated(new_mu[c("ags", "election_year")]),
          !anyNA(new_mu$election_date), all(format(new_mu$election_date, "%u") == "7"))
message("  new rows: municipal ", nrow(new_mu), ", county ", nrow(new_cu))
print(table(new_mu$state, new_mu$election_year)); print(table(new_cu$state, new_cu$election_year))
print(unique(new_mu[, c("state", "election_year", "election_date")]))
if (anyNA(new_mu$seats_total) || any(new_mu$seats_total_source[new_mu$state == "05"] != "nw_lds_kommunalwahlen_1969_1989"))
  fail("seats_total missing or from another source in the new municipal rows")
# NRW 1969: units that voted on 23.03.1969 or 15.03.1970 (Neugliederung), shown
# in the 1969 tables; they keep the general date (see the metadata file)
od <- fread(here::here("data/municipal_elections/metadata/nrw_1969_other_election_days.csv"),
            colClasses = list(character = "ags"))
in_mu <- od$ags %in% new_mu$ags[new_mu$state == "05" & new_mu$election_year == 1969]
in_cu <- od$ags %in% new_cu$ags[new_cu$state == "05" & new_cu$election_year == 1969]
if (!all(ifelse(od$dataset == "municipal", in_mu, in_cu)))
  fail("NRW 1969 units of other election days missing from their dataset")

cat("\n", length(fails), "failures\n")
if (length(fails) > 0) {
  for (f in fails) cat(" -", f, "\n")
  quit(status = 1)
}
