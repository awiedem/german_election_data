# Historical council elections 1969-1990 from the statistical offices' printed
# volumes (December 2026)
#
# Tables transcribed for GERDA (pull request 16) from the volumes of the statistical
# offices of Nordrhein-Westfalen, Baden-Württemberg and Schleswig-Holstein held
# by the Statistische Bibliothek (pull request 16, review/gap_tables_2026-12-17/,
# with his checks in DETAILS.md and evidence/). The raw folders hold copies of
# his CSVs and a README each with sources, hashes and caveats:
#   data/municipal_elections/raw/nrw/historical_1969_1989/
#   data/municipal_elections/raw/baden_wuerttemberg/historical_1975_1984/
#   data/municipal_elections/raw/schleswig_holstein/historical_1974_1990/
#   data/county_elections/raw/Kreistagswahlen/Schleswig-Holstein/historical_1974_1990/
#   data/county_elections/raw/Kreistagswahlen/Baden-Württemberg/historical_1984/
#
# Sourced by code/municipality_elections/01_municipal_unharm.R (NRW, BW and SH
# blocks) and code/county_elections/01_county_elec_unharm.R (NRW, SH, BW).
# The functions only read and reshape; every count is checked on the way in
# (party votes add up to the valid votes, party seats to the council), so a
# changed input stops the run instead of shifting a share.
#
# What goes where
# - NRW: city and municipal councils (unit_level "kreisfreie Stadt" and
#   "kreisangehörige Gemeinde") -> municipal_unharm; Kreistag results
#   (unit_level "Kreis", Kreis totals only) and the kreisfreie Städte ->
#   county_elec_unharm, as for NRW 1999-2025. A Kreis row and the municipal
#   rows inside it are two elections and are never added.
# - BW: Gemeinderat 1975/1980/1984 -> municipal_unharm. Kreistag 1984, the 35
#   Landkreis rows -> county_elec_unharm (the Wahlkreis, Region,
#   Regierungsbezirk and Land rows stay in the raw table).
# - SH: inside a Kreis the volumes print council SEATS next to KREISWAHL votes.
#   municipal_unharm gets the four kreisfreie Städte only (their
#   Ratsversammlung votes and seats), as for SH 1994-2013; the Kreiswahl votes
#   per Gemeinde go to county_elec_unharm with the four cities' council results.
#   The seats of the ~1,120 kreisangehörige Gemeinden have no votes and are not
#   published (hist_sh_seat_only_rows() builds them for a later decision).

hist_councils_paths <- list(
  nrw = here::here("data/municipal_elections/raw/nrw/historical_1969_1989/nrw_councils_1969_1989.csv"),
  bw = here::here("data/municipal_elections/raw/baden_wuerttemberg/historical_1975_1984/bw_councils_1975_1984.csv"),
  sh_7482 = here::here("data/municipal_elections/raw/schleswig_holstein/historical_1974_1990/sh_councils_1974_1982.csv"),
  sh_8690 = here::here("data/municipal_elections/raw/schleswig_holstein/historical_1974_1990/sh_councils_1986_1990.csv"),
  sh_kw_7482 = here::here("data/county_elections/raw/Kreistagswahlen/Schleswig-Holstein/historical_1974_1990/sh_kreiswahl_1974_1982.csv"),
  sh_kw_8690 = here::here("data/county_elections/raw/Kreistagswahlen/Schleswig-Holstein/historical_1974_1990/sh_kreiswahl_1986_1990.csv"),
  bw_kt = here::here("data/county_elections/raw/Kreistagswahlen/Baden-Württemberg/historical_1984/bw_kreistag_1984.csv")
)

sh_kreisfreie <- c("01001000", "01002000", "01003000", "01004000")

# Read one table: codes as character, counts numeric, empty cells NA.
hist_read <- function(path, code_cols = "ags") {
  stopifnot(file.exists(path))
  d <- data.table::fread(path, encoding = "UTF-8", na.strings = c("", "NA"),
                         colClasses = list(character = code_cols))
  as.data.frame(d)
}

# Sum of columns that keeps NA when nothing is filled.
hist_rowsum <- function(d, cols) {
  m <- as.matrix(d[intersect(cols, names(d))])
  s <- rowSums(m, na.rm = TRUE)
  s[rowSums(!is.na(m)) == 0] <- NA_real_
  s
}

hist_stop_unless <- function(ok, what, d, cols) {
  ok[is.na(ok)] <- FALSE
  if (!all(ok)) {
    print(utils::head(d[!ok, intersect(cols, names(d)), drop = FALSE], 20))
    stop("historical councils: ", what, " fails in ", sum(!ok), " rows")
  }
  invisible(TRUE)
}

# Party columns of each table (votes; the seat columns are "seats_" + name).
hist_nrw_parties <- c("cdu_csu", "spd", "fdp", "gruene", "zentrum", "voter_groups",
                      "independents", "dkp", "rep", "npd", "kpd", "oedp", "uap",
                      "eap", "ld", "mlpd", "patrioten", "dfu", "fap", "hp", "dvu",
                      "ep", "fsu")
hist_bw_parties <- c("cdu_csu", "spd", "fdp", "gruene", "other", "joint_lists",
                     "voter_groups")
hist_sh_parties <- c("cdu_csu", "spd", "fdp", "ssw", "dkp", "gpd", "voter_groups",
                     "independents", "npd", "dmp", "kbw", "grl", "gruene", "oedp",
                     "rep", "other")

# --- Checks on the transcribed tables ----------------------------------------
# Every row with votes: the parties add up to the valid votes exactly; every
# row with seats: the parties add up to the council. These are the row checks
# of the transcription (DETAILS.md), redone here on the copies GERDA reads.
hist_check_rows <- function(d, parties, label, seats_extra = character(),
                            votes_extra = character()) {
  v <- hist_rowsum(d, c(parties, votes_extra))
  has_votes <- !is.na(d$valid_votes)
  hist_stop_unless(!has_votes | abs(v - d$valid_votes) < 0.5,
                   paste(label, "party votes = valid votes"), d,
                   c("ags", "unit_id", "election_year", "valid_votes"))
  seat_cols <- c(paste0("seats_", parties), seats_extra)
  s <- hist_rowsum(d, seat_cols)
  has_seats <- !is.na(d$seats_total) & !is.na(s)
  hist_stop_unless(!has_seats | abs(s - d$seats_total) < 0.5,
                   paste(label, "party seats = seats_total"), d,
                   c("ags", "unit_id", "election_year", "seats_total"))
  invisible(TRUE)
}

# --- Municipal rows in the layout of 01_municipal_unharm.R -------------------
# Columns: AGS_8dig ... GültigeStimmen, abs_/gew_/sitze_ of the fixed party
# set, prop_ = abs_ / GültigeStimmen, Turnout, flag_majority_vote. Parties
# outside the fixed set (Zentrum, DKP, SSW, Wählergruppen, ...) end up in
# `other`, which the final merge computes as the residual.
hist_municipal_frame <- function(d, bundesland, cols) {
  n <- nrow(d)
  num <- function(x) if (is.null(x)) rep(NA_real_, n) else as.numeric(x)
  out <- data.table::data.table(
    AGS_8dig = d$ags,
    Bundesland = bundesland,
    Gebietsname = d$ags_name,
    election_year = as.character(d$election_year),
    election_type = "Kommunalwahl",
    IDIRB = "",
    IDBA = "",
    Wahlberechtigteinsgesamt = num(d$eligible_voters),
    Wähler = num(d$number_voters),
    GültigeStimmen = num(d$valid_votes)
  )
  gerda <- c("CDU", "SPD", "DIELINKE", "GRÜNE", "AfD", "PIRATEN", "FDP",
             "DiePARTEI", "FREIEWÄHLER", "NPD_HEIMAT")
  for (p in gerda) {
    src <- cols[[p]]
    out[[paste0("abs_", p)]] <- if (is.null(src)) rep(NA_real_, n) else num(d[[src]])
  }
  for (p in gerda) out[[paste0("gew_", p)]] <- rep(NA_real_, n)
  for (p in gerda) {
    src <- cols[[p]]
    out[[paste0("sitze_", p)]] <- if (is.null(src)) rep(NA_real_, n) else num(d[[paste0("seats_", src)]])
  }
  for (p in gerda) {
    out[[paste0("prop_", p)]] <- out[[paste0("abs_", p)]] / out$GültigeStimmen
  }
  out$Turnout <- out$Wähler / out$Wahlberechtigteinsgesamt
  out
}

hist_nrw_cols <- list(CDU = "cdu_csu", SPD = "spd", GRÜNE = "gruene", FDP = "fdp",
                      NPD_HEIMAT = "npd")

# NRW 1969, 1975, 1979, 1984, 1989: city and municipal councils.
# valid_votes is printed as such; in 1969, 694 small municipalities print more
# valid votes than voters (voters there had several votes), so their
# valid_votes are votes, not ballots. Shares are votes / valid votes as
# everywhere. NRW had no Mehrheitswahl: flag_majority_vote stays NA as for
# NRW 1994-2025.
hist_nrw_municipal <- function() {
  d <- hist_read(hist_councils_paths$nrw, c("ags", "kreis_1969", "amt_1969"))
  stopifnot(
    all(d$state == 5),
    setequal(unique(d$election_year), c(1969, 1975, 1979, 1984, 1989)),
    setequal(unique(d$unit_level), c("kreisfreie Stadt", "kreisangehörige Gemeinde", "Kreis"))
  )
  hist_check_rows(d, hist_nrw_parties, "NRW")
  m <- d[d$unit_level != "Kreis", ]
  stopifnot(
    all(nchar(m$ags) == 8), all(substr(m$ags, 1, 2) == "05"),
    !anyDuplicated(m[c("ags", "election_year")]),
    all(m$election_type == "Gemeinderatswahl"),
    # rows per year: 1,274 units on the boundaries of 1 January 1970, then
    # 393/396 after the reform of 1975
    identical(as.integer(table(m$election_year)), c(1274L, 393L, 396L, 396L, 396L))
  )
  out <- hist_municipal_frame(m, "NRW", hist_nrw_cols)
  out$flag_majority_vote <- NA_integer_
  out
}

# BW 1975, 1980, 1984: Gemeinderatswahlen. Party votes are individual votes
# (a voter has as many votes as the council has seats); valid_votes is the
# sum of those votes, as in GERDA's BW rows from 1989 on. Under Mehrheitswahl
# the volume prints only the votes and seats of all candidates together
# (votes_majority, seats_majority): flag_majority_vote = 1, and the final
# merge sets every party to NA and `other` to the whole vote. List elections
# get 0. Joint lists and Wählervereinigungen stay in `other`.
# BW 1980: the main volume (December 1980) does not reflect the court
# challenges still pending on 1 December 1980. The Statistischer Bericht of
# 14.07.1981 re-determined five Gemeinden (Karlsruhe, Bruchsal, Rheinstetten,
# Mühlhausen, Winden im Elztal) and replaces the volume for them; the table
# follows the volume. The re-determined figures are applied here, as GERDA
# uses the final result after a Wahlprüfung elsewhere (Bremerhaven 2007).
# Each cell is pinned on the volume's value, so a corrected table stops the
# run. Valid ballots (voters minus invalid ballots, a derived column in 1980)
# and the list totals follow.
hist_bw_neufeststellung <- function(d) {
  fx <- data.table::fread(
    here::here("data", "municipal_elections", "metadata", "bw_1980_neufeststellung.csv"),
    colClasses = list(character = c("ags", "column")), encoding = "UTF-8"
  )
  stopifnot(nrow(fx) == 30, data.table::uniqueN(fx$ags) == 5, all(fx$election_year == 1980))
  for (i in seq_len(nrow(fx))) {
    r <- which(d$ags == fx$ags[i] & d$election_year == fx$election_year[i])
    col <- fx$column[i]
    stopifnot(length(r) == 1, col %in% names(d), !is.na(d$votes_proportional[r]),
              d[[col]][r] == fx$published_value[i])
    d[[col]][r] <- fx$corrected_value[i]
  }
  r <- which(d$ags %in% fx$ags & d$election_year == 1980)
  stopifnot(length(r) == 5)
  d$valid_ballots[r] <- d$number_voters[r] - d$invalid_ballots[r]
  d$votes_proportional[r] <- d$valid_votes[r]
  d$seats_proportional[r] <- d$seats_total[r]
  d
}

hist_bw_municipal <- function() {
  d <- hist_read(hist_councils_paths$bw)
  stopifnot(
    all(d$state == 8),
    setequal(unique(d$election_year), c(1975, 1980, 1984)),
    all(nchar(d$ags) == 8), all(substr(d$ags, 1, 2) == "08"),
    !anyDuplicated(d[c("ags", "election_year")]),
    identical(as.integer(table(d$election_year)), c(1091L, 1110L, 1110L))
  )
  d <- hist_bw_neufeststellung(d)
  mw <- !is.na(d$votes_majority)
  pr <- !is.na(d$votes_proportional)
  # every Gemeinde voted either by Mehrheitswahl or by lists, never both
  stopifnot(!any(mw & pr), all(mw | pr))
  hist_stop_unless(ifelse(mw, d$valid_votes == d$votes_majority,
                          d$valid_votes == d$votes_proportional),
                   "BW valid votes = majority or list votes", d,
                   c("ags", "election_year", "valid_votes"))
  hist_check_rows(d, hist_bw_parties, "BW", seats_extra = "seats_majority",
                  votes_extra = "votes_majority")
  stopifnot(all(is.na(unlist(d[mw, hist_bw_parties]))))
  # Councils have at least eight seats, so individual votes are several times
  # the ballots. Five rows print about as many valid votes as ballots or fewer,
  # i.e. not individual votes: Stuttgart 1980 and 1984, Heidelberg and
  # Mannheim 1980 (a converted count in the city tables; shares unaffected) and
  # one Mehrheitswahl Gemeinde of 1975 (votes = ballots). Pinned, so that any
  # other such row stops the run.
  low <- d$valid_votes < 2 * d$valid_ballots
  stopifnot(setequal(paste(d$ags[low], d$election_year[low]),
                     c("08237072 1975", "08111000 1980", "08221000 1980",
                       "08222000 1980", "08111000 1984")))
  out <- hist_municipal_frame(d, "Baden-Wuerttemberg",
                              list(CDU = "cdu_csu", SPD = "spd", GRÜNE = "gruene", FDP = "fdp"))
  out$flag_majority_vote <- as.integer(mw)
  out
}

# SH 1974-1990: the four kreisfreie Städte (Ratsversammlung, votes and seats).
hist_sh_read_councils <- function() {
  a <- hist_read(hist_councils_paths$sh_7482)
  b <- hist_read(hist_councils_paths$sh_8690)
  d <- data.table::rbindlist(list(a, b), use.names = TRUE, fill = TRUE)
  d <- as.data.frame(d)
  stopifnot(
    all(d$state == 1),
    setequal(unique(d$election_year), c(1974, 1978, 1982, 1986, 1990)),
    all(nchar(d$ags) == 8), all(substr(d$ags, 1, 2) == "01"),
    !anyDuplicated(d[c("ags", "election_year")]),
    # votes are printed for the four kreisfreie Städte only
    all(!is.na(d$valid_votes) == (d$ags %in% sh_kreisfreie)),
    all(d$election_type == "Gemeindewahl")
  )
  # seats_direct: seats won in the constituencies, part of the party seats
  hist_check_rows(d, hist_sh_parties, "SH councils")
  d
}

hist_sh_municipal <- function() {
  d <- hist_sh_read_councils()
  k <- d[d$ags %in% sh_kreisfreie, ]
  stopifnot(nrow(k) == 20)
  hist_stop_unless(abs(k$valid_votes + k$invalid_votes - k$number_voters) < 0.5,
                   "SH kreisfreie Städte valid + invalid = voters", k,
                   c("ags", "election_year"))
  out <- hist_municipal_frame(k, "Schleswig-Holstein",
                              list(CDU = "cdu_csu", SPD = "spd", GRÜNE = "gruene",
                                   FDP = "fdp", NPD_HEIMAT = "npd"))
  out$flag_majority_vote <- NA_integer_
  out
}

# For a later decision only (not called by the pipeline): the seats of the
# kreisangehörige Gemeinden as rows without votes.
hist_sh_seat_only_rows <- function() {
  d <- hist_sh_read_councils()
  d[!d$ags %in% sh_kreisfreie, ]
}

# --- County rows in the layout of 01_county_elec_unharm.R ---------------------
# ags, ags_name, county, state, election_year, eligible_voters, number_voters,
# valid_votes, invalid_votes, turnout, then one share column per party under
# the county pipeline's own names.
hist_county_frame <- function(d, ags, state, parties, rename) {
  out <- data.frame(
    ags = ags,
    ags_name = d$ags_name,
    county = substr(ags, 1, 5),
    state = state,
    election_year = as.integer(d$election_year),
    eligible_voters = as.numeric(d$eligible_voters),
    number_voters = as.numeric(d$number_voters),
    valid_votes = as.numeric(d$valid_votes),
    invalid_votes = as.numeric(d$invalid_votes),
    stringsAsFactors = FALSE
  )
  out$turnout <- ifelse(!is.na(out$eligible_voters) & out$eligible_voters > 0,
                        out$number_voters / out$eligible_voters, NA_real_)
  for (p in parties) {
    nm <- if (!is.null(rename[[p]])) rename[[p]] else p
    v <- as.numeric(d[[p]])
    if (all(is.na(v))) next
    out[[nm]] <- ifelse(!is.na(out$valid_votes) & out$valid_votes > 0,
                        v / out$valid_votes, NA_real_)
  }
  out
}

hist_county_rename <- list(cdu_csu = "cdu", voter_groups = "waehlergruppen",
                           independents = "einzelbewerber")

# NRW Kreistag 1969-1989: Kreis totals (the volumes print no Kreistag result
# per municipality), plus the kreisfreie Städte' councils, as in NRW 2025.
# Three Kreise of 1969 have municipalities under two code prefixes (Düsseldorf-
# Mettmann 132/232, Rees 138/238, Iserlohn 835/935); their row takes the prefix
# of most of their municipalities. Invalid votes are not printed in 1969.
hist_nrw_county <- function() {
  d <- hist_read(hist_councils_paths$nrw, c("ags", "kreis_1969", "amt_1969"))
  hist_check_rows(d, hist_nrw_parties, "NRW")
  k <- d[d$unit_level %in% c("Kreis", "kreisfreie Stadt"), ]
  no_code <- c("Düsseldorf-Mettmann, Kreis" = "05132000", "Rees, Kreis" = "05138000",
               "Iserlohn, Kreis" = "05835000")
  miss <- is.na(k$ags) | k$ags == ""
  stopifnot(setequal(k$ags_name[miss], names(no_code)), all(k$election_year[miss] == 1969))
  # the assigned prefix is the one most of the Kreis' municipalities carry
  g <- d[d$election_year == 1969 & d$unit_level == "kreisangehörige Gemeinde", ]
  for (nm in names(no_code)) {
    pref <- table(substr(g$ags[g$kreis_1969 == sub(", Kreis$", "", nm)], 1, 5))
    stopifnot(length(pref) == 2, names(pref)[which.max(pref)] == substr(no_code[[nm]], 1, 5),
              !substr(no_code[[nm]], 1, 5) %in% substr(k$ags[!miss & k$election_year == 1969], 1, 5))
  }
  k$ags[miss] <- no_code[k$ags_name[miss]]
  stopifnot(all(nchar(k$ags) == 8), !anyDuplicated(k[c("ags", "election_year")]),
            all(substr(k$ags[k$unit_level == "Kreis"], 6, 8) == "000"),
            identical(as.integer(table(k$election_year)), c(90L, 54L, 54L, 54L, 54L)))
  out <- hist_county_frame(k, k$ags, "05", hist_nrw_parties, hist_county_rename)
  # 1969 prints no invalid votes, and some municipalities had several votes
  # per voter, so valid votes are not ballots there: no derived invalid count.
  out$invalid_votes[out$election_year == 1969] <- NA_real_
  out
}

# SH Kreiswahl 1974-1990 per Gemeinde, plus the four kreisfreie Städte'
# Ratsversammlung, as in SH 1998-2023.
hist_sh_county <- function() {
  a <- hist_read(hist_councils_paths$sh_kw_7482)
  b <- hist_read(hist_councils_paths$sh_kw_8690)
  kw <- as.data.frame(data.table::rbindlist(list(a, b), use.names = TRUE, fill = TRUE))
  stopifnot(
    all(kw$state == 1), all(kw$election_type == "Kreiswahl"),
    setequal(unique(kw$election_year), c(1974, 1978, 1982, 1986, 1990)),
    all(nchar(kw$ags) == 8), !any(kw$ags %in% sh_kreisfreie),
    !anyDuplicated(kw[c("ags", "election_year")])
  )
  kw$seats_total <- NA_real_
  hist_check_rows(kw, hist_sh_parties, "SH Kreiswahl")
  hist_stop_unless(abs(kw$valid_votes + kw$invalid_votes - kw$number_voters) < 0.5,
                   "SH Kreiswahl valid + invalid = voters", kw, c("ags", "election_year"))
  krfr <- hist_sh_read_councils()
  krfr <- krfr[krfr$ags %in% sh_kreisfreie, ]
  both <- as.data.frame(data.table::rbindlist(list(kw, krfr), use.names = TRUE, fill = TRUE))
  hist_county_frame(both, both$ags, "01", hist_sh_parties, hist_county_rename)
}

# BW Kreistag 1984: the 35 Landkreise. valid_votes = individual votes, as in
# the BW county rows from 1994 on (the "gleichwertige Stimmen" stay in the raw
# table); invalid_votes = invalid ballots.
hist_bw_county <- function(names_lookup) {
  d <- hist_read(hist_councils_paths$bw_kt, c("unit_id", "landkreis_code", "seat_ags"))
  d$ags <- d$unit_id
  hist_check_rows(d, hist_bw_parties, "BW Kreistag",
                  seats_extra = "seats_majority", votes_extra = "votes_majority")
  lk <- d[d$unit_level == "landkreis", ]
  stopifnot(nrow(lk) == 35, all(nchar(lk$landkreis_code) == 3),
            !anyDuplicated(lk$landkreis_code), all(lk$election_year == 1984),
            all(!is.na(lk$eligible_voters)), all(!is.na(lk$invalid_ballots)))
  # Wahlkreis rows add up to their Landkreis (votes of every party and seats)
  wk <- d[d$unit_level == "wahlkreis", ]
  for (col in c("valid_votes", hist_bw_parties, "seats_total")) {
    s <- tapply(wk[[col]], wk$landkreis_code, function(x) sum(x, na.rm = TRUE))
    stopifnot(all(abs(s[lk$landkreis_code] - ifelse(is.na(lk[[col]]), 0, lk[[col]])) < 0.5))
  }
  lk$invalid_votes <- lk$invalid_ballots
  ags <- paste0("08", lk$landkreis_code, "000")
  # The volume's Landkreis rows carry no name; the 35 Landkreise have kept
  # their codes since 1973, so the names come from the county rows of 1994.
  stopifnot(all(ags %in% names(names_lookup)))
  lk$ags_name <- unname(names_lookup[ags])
  out <- hist_county_frame(lk, ags, "08", hist_bw_parties,
                           utils::modifyList(hist_county_rename,
                                             list(joint_lists = "gemeinsame_wv",
                                                  voter_groups = "waehlervereinigungen")))
  out
}
