# ============================================================================
# Saarland 1994-2014: direct elections before the 2019-2025 workbook
# (sourced by 01 and 01b, Saarland blocks; Landrat rows reach landrat_* through
# the usual split at the end of 01/01b)
# ============================================================================
#
# Inputs (README in data/mayoral_elections/raw/saarland/historical_1994_2014/):
#   * saarland_winners_1994_2004.csv: the 70 direct elections of 1994 to May
#     2004 from "Zehn Jahre Direktwahlen im Saarland" (Statistisches
#     Landesamt Saarland, Monatsheft 5/2004, chronological overview): date,
#     runoff date, elected person's party. WINNER-ONLY, no counts, no shares.
#   * saarland_direct_2004_2014.csv: 23 rounds with counts and the round
#     leader from Einzelschriften 113 (2004, final), 118 (2009, PRELIMINARY)
#     and 126 (2014, PRELIMINARY).
#
# LICENCE GATE: Einzelschriften 113, 118 and 126 say "Die Verbreitung, auch
# auszugsweise, über elektronische Systeme/Datenträger bedarf der vorherigen
# Zustimmung". Until the Statistisches Amt Saarland consents, the two CSVs are
# gitignored and these rows enter a build only where the files are present
# (sl_hist_available(): files present and GERDA_SAARLAND_1994_2014=include).
# Do not publish a build that holds them before then.
#
# Conventions as for NRW 1999-2004 (nrw_historical_1999_2004.R): a runoff
# cycle without the first-round leader gets a Hauptwahl row with winner_* NA;
# candidates = the elected person (1994-2004) or each round's leader
# (2004-2014), linked across rounds by pair_key, n_candidates NA, no names.
# Office: the Regionalverband (Stadtverband) Saarbrücken and the Landkreise
# -> Landratswahl; the Landeshauptstadt, the Kreisstädte with an
# Oberbürgermeister and Völklingen -> Oberbürgermeisterwahl (the office holders
# listed in the same Monatsheft, May 2004); every other Gemeinde ->
# Bürgermeisterwahl.

sl_hist_dir <- "data/mayoral_elections/raw/saarland/historical_1994_2014"
sl_hist_files <- file.path(sl_hist_dir, c("saarland_winners_1994_2004.csv",
                                          "saarland_direct_2004_2014.csv"))
# Rows enter only with the files present AND an explicit opt-in, so a rebuild
# on a machine that holds the transcriptions does not put them into the public
# files by accident: GERDA_SAARLAND_1994_2014=include (for internal builds only
# until the Statistisches Amt Saarland consents).
sl_hist_available <- function() {
  if (!all(file.exists(sl_hist_files))) return(FALSE)
  if (!identical(Sys.getenv("GERDA_SAARLAND_1994_2014"), "include")) {
    message("Saarland 1994-2014 transcriptions present but left out (consent pending; ",
            "GERDA_SAARLAND_1994_2014=include adds them to an internal build)")
    return(FALSE)
  }
  TRUE
}

# Saarbrücken, Völklingen, Merzig, Neunkirchen, Saarlouis, Homburg, St. Ingbert
sl_hist_ob_ags <- c("10041100", "10041519", "10042113", "10043114", "10044115",
                    "10045114", "10045117")

sl_hist_read <- function() {
  w <- data.table::fread(sl_hist_files[1], colClasses = list(character = c("ags", "state")),
                         encoding = "UTF-8", na.strings = c("", "NA"))
  d <- data.table::fread(sl_hist_files[2], colClasses = list(character = c("ags", "state")),
                         encoding = "UTF-8", na.strings = c("", "NA"))
  for (x in c("date_hauptwahl", "date_stichwahl", "election_date")) w[[x]] <- as.Date(w[[x]])
  d$election_date <- as.Date(d$election_date)
  stopifnot(nrow(w) == 70, nrow(d) == 23,
            all(grepl("^10[0-9]{6}$", c(w$ags, d$ags))),
            !anyDuplicated(w[, .(ags, election_date)]), !anyDuplicated(d[, .(ags, election_date)]),
            all(!is.na(w$date_hauptwahl)),
            all((w$round == "stichwahl") == !is.na(w$date_stichwahl)),
            all(w$election_date == data.table::fifelse(w$round == "stichwahl", w$date_stichwahl,
                                                       w$date_hauptwahl)),
            all(as.numeric(w$date_stichwahl - w$date_hauptwahl) %in% c(14, 21, NA)),
            max(w$election_date) < min(d$election_date))
  dd <- c(w$date_hauptwahl, w$date_stichwahl, d$election_date)
  if (any(format(dd[!is.na(dd)], "%u") != "7")) stop("Saarland 1994-2014: a date that is not a Sunday")
  # Kleinblittersdorf 2001: the overview prints no party; the office-holder
  # table of the same article lists the elected person as Einzelbewerber.
  i <- which(w$ags == "10041514" & w$date_hauptwahl == as.Date("2001-09-02"))
  stopifnot(length(i) == 1, is.na(w$winner_party[i]))
  w$winner_party[i] <- "Einzelbewerber"
  stopifnot(!anyNA(w$winner_party))
  # one vote per ballot: voters = invalid + valid, leader votes <= valid.
  # Neunkirchen Landrat 13.06.2004 prints 6441 voters (a digit dropped):
  # 3169 + 61232 = 64401, which the printed 54,8 % turnout confirms (README).
  stopifnot(all(d$number_voters == d$invalid_votes + d$valid_votes),
            all(d$valid_votes == d$sum_votes), all(d$winner_votes <= d$valid_votes),
            all(d$number_voters <= d$eligible_voters),
            all(d$flag_preliminary == (format(d$election_date, "%Y") %in% c("2009", "2014"))))
  # the Saarpfalz-Kreis Landrat 2014 is already in landrat_unharm from the official
  # bulletin (00_sl_extra.R): keep that one
  sp <- d$ags == "10045000" & d$election_date == as.Date("2014-05-25")
  stopifnot(sum(sp) == 1, d$valid_votes[sp] == 64256, d$winner_votes[sp] == 32412)
  d <- d[!sp]
  # names as in the later Saarland rows ("Homburg", not "Stadt Homburg")
  w[, ags_name := sub("^(Stadt|Gemeinde) ", "", ags_name)]
  d[, ags_name := sub("^(Stadt|Gemeinde) ", "", ags_name)]
  list(winners = w, direct = d)
}

sl_hist_type <- function(ags, office) {
  t <- data.table::fcase(
    grepl("^Landrat", office), "Landratswahl",
    ags %in% sl_hist_ob_ags, "Oberbürgermeisterwahl",
    office == "Bürgermeister", "Bürgermeisterwahl")
  stopifnot(!anyNA(t), all((t == "Landratswahl") == grepl("000$", ags)))
  t
}

sl_hist_rounds <- function(h = sl_hist_read()) {
  w <- h$winners
  w[, election_type := sl_hist_type(ags, office)]
  hw <- w[, .(ags, ags_name, election_type, election_date = date_hauptwahl, round = "hauptwahl",
              winner_party = data.table::fifelse(round == "hauptwahl", winner_party, NA_character_))]
  sw <- w[round == "stichwahl", .(ags, ags_name, election_type, election_date = date_stichwahl,
                                  round = "stichwahl", winner_party)]
  wr <- data.table::rbindlist(list(hw, sw))
  wr[, `:=`(eligible_voters = NA_real_, number_voters = NA_real_, valid_votes = NA_real_,
            invalid_votes = NA_real_, turnout = NA_real_, winner_votes = NA_real_,
            winner_voteshare = NA_real_)]
  d <- h$direct
  dr <- d[, .(ags, ags_name, election_type = sl_hist_type(ags, office), election_date, round,
              eligible_voters = as.numeric(eligible_voters), number_voters = as.numeric(number_voters),
              valid_votes = as.numeric(valid_votes), invalid_votes = as.numeric(invalid_votes),
              turnout = number_voters / eligible_voters, winner_party,
              winner_votes = as.numeric(winner_votes), winner_voteshare = winner_votes / valid_votes)]
  out <- data.table::rbindlist(list(wr, dr), use.names = TRUE)
  out[, `:=`(state = "10", state_name = "Saarland",
             election_year = as.numeric(format(election_date, "%Y")))]
  out[order(ags, election_date)]
}

sl_hist_candidates <- function(h = sl_hist_read()) {
  w <- data.table::copy(h$winners)
  w[, `:=`(election_type = sl_hist_type(ags, office),
           pk = paste0("slh_", ags, "_", format(date_hauptwahl, "%Y%m%d")))]
  hw <- w[, .(ags, ags_name, election_type, election_date = date_hauptwahl, round = "hauptwahl",
              candidate_party = winner_party, candidate_votes = NA_real_, candidate_voteshare = NA_real_,
              candidate_rank = data.table::fifelse(round == "hauptwahl", 1L, NA_integer_),
              is_winner = round == "hauptwahl", pair_key = pk)]
  sw <- w[round == "stichwahl", .(ags, ags_name, election_type, election_date = date_stichwahl,
                                  round = "stichwahl", candidate_party = winner_party,
                                  candidate_votes = NA_real_, candidate_voteshare = NA_real_,
                                  candidate_rank = 1L, is_winner = TRUE, pair_key = pk)]
  wc <- data.table::rbindlist(list(hw, sw))
  wc[, `:=`(eligible_voters = NA_real_, number_voters = NA_real_, valid_votes = NA_real_,
            invalid_votes = NA_real_, turnout = NA_real_)]

  d <- data.table::copy(h$direct)
  d[, cycle_date := election_date]
  # each runoff belongs to the latest first round of the unit before it
  for (k in which(d$round == "stichwahl")) {
    prev <- d[ags == d$ags[k] & round == "hauptwahl" & election_date < d$election_date[k] &
                election_date >= d$election_date[k] - 35]
    stopifnot(nrow(prev) == 1)
    d$cycle_date[k] <- prev$election_date
  }
  d[, decisive := round == "stichwahl" | !(paste(ags, election_date) %in%
                                             d[round == "stichwahl", paste(ags, cycle_date)])]
  d[, pk := paste0("slh_", ags, "_", format(cycle_date, "%Y%m%d"))]
  # the elected person is the runoff's leader; a first-round leader of another
  # party is a different person
  sw_party <- d[round == "stichwahl", .(ags, cycle_date, sw_party = winner_party)]
  d <- merge(d, sw_party, by = c("ags", "cycle_date"), all.x = TRUE, sort = FALSE)
  d[round == "hauptwahl" & decisive == FALSE & winner_party != sw_party, pk := paste0(pk, "_lead")]
  # linked by label only where the label is a party's (two Einzelbewerber need not be one person)
  stopifnot(!any(grepl("Einzelbew|Wählergr|parteilos", d[round == "hauptwahl" & decisive == FALSE &
                                                          winner_party == sw_party, winner_party])))
  dc <- d[, .(ags, ags_name, election_type = sl_hist_type(ags, office), election_date, round,
              eligible_voters = as.numeric(eligible_voters), number_voters = as.numeric(number_voters),
              valid_votes = as.numeric(valid_votes), invalid_votes = as.numeric(invalid_votes),
              turnout = number_voters / eligible_voters, candidate_party = winner_party,
              candidate_votes = as.numeric(winner_votes),
              candidate_voteshare = winner_votes / valid_votes, candidate_rank = 1L,
              is_winner = decisive, pair_key = pk)]
  out <- data.table::rbindlist(list(wc, dc), use.names = TRUE)
  out[, `:=`(state = "10", state_name = "Saarland",
             election_year = as.numeric(format(election_date, "%Y")),
             candidate_name = NA_character_, candidate_last_name = NA_character_,
             candidate_first_name = NA_character_, n_candidates = NA_integer_)]
  out[order(ags, election_date)]
}
