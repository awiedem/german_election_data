# Hessen 2026: Landratswahl Schwalm-Eder-Kreis (08.11.2026, Stichwahl
# 29.11.2026), parsed from the Kreis's votemanager by 00_he_2026_landrat.py
# (README in data/mayoral_elections/raw/hessen/votemanager_landrat_2026/).
# Sourced by the Hessen blocks of 01_mayoral_unharm.R and
# 01b_mayoral_candidates.R; the rows are Landratswahl, so both scripts move
# them to the Landrat files.
#
# Names: the portal prints every candidate in every round they stood in.
# Losing candidates are named in the restricted twin only (Vincent, 2026-12-22;
# code/shared/restricted_losers_2026.R), so the parsed table and the cached
# JSON are gitignored. A full build writes a tracked copy of the parsed rows
# that names the elected person only and keys each person by first-round rank;
# a clone without the raw files builds from it. A Wahlvorschlag labelled with
# the candidate's own name is the plain list type "Einzelbewerbung", as in the
# HSL workbook.

he26lr_file <- file.path("data", "mayoral_elections", "raw", "hessen",
                         "votemanager_landrat_2026", "he_2026_landrat_parsed.csv")

he26lr_public_file <- file.path(dirname(he26lr_file), "he_2026_landrat_public.rds")

he26lr_read <- function() {
  if (!file.exists(he26lr_file)) {
    if (!file.exists(he26lr_public_file)) {
      stop("Missing ", he26lr_file, " and its tracked copy ", he26lr_public_file,
           ": run python3 -P code/mayoral_elections/00_he_2026_landrat.py")
    }
    cat("  HE 2026 Landrat: raw table missing; rows from the tracked copy", he26lr_public_file, "\n")
    return(readRDS(he26lr_public_file))
  }
  x <- data.table::fread(he26lr_file, encoding = "UTF-8",
                         colClasses = list(character = c("ags", "label_short", "label_long")))
  x <- as.data.frame(x)
  x$election_date <- as.Date(x$election_date)
  x$surname <- trimws(sub(",.*$", "", x$label_short))
  x$party_short <- trimws(sub("^[^,]*,", "", x$label_short))
  long_name <- trimws(sub(",.*$", "", x$label_long))
  x$given <- trimws(substr(long_name, 1, nchar(long_name) - nchar(x$surname)))
  own_name <- x$party_short == x$surname
  x$party <- ifelse(own_name, "Einzelbewerbung", x$party_short)
  stopifnot(
    all(format(x$election_date, "%u") == "7"),
    all(endsWith(long_name, x$surname)), all(nzchar(x$given)),
    all(tapply(x$candidate_votes, x$round, sum) == tapply(x$valid_votes, x$round, `[`, 1)),
    sum(x$round == "stichwahl") == 2L,
    # the runoff is between the first round's top two and seats a majority
    setequal(x$label_short[x$round == "stichwahl"],
             head(x$label_short[x$round == "hauptwahl"][order(-x$candidate_votes[x$round == "hauptwahl"])], 2)),
    max(x$candidate_voteshare[x$round == "hauptwahl"]) <= 0.5,
    max(x$candidate_voteshare[x$round == "stichwahl"]) > 0.5
  )
  # person key: first-round rank (the portal's label is the same in both rounds)
  hw <- x$round == "hauptwahl"
  x$person <- match(x$label_short, x$label_short[hw][order(-x$candidate_votes[hw])])
  stopifnot(!anyNA(x$person), !anyDuplicated(x$person[hw]))
  sw <- x$round == "stichwahl"
  elected <- x$person[sw][which.max(x$candidate_votes[sw])]
  # only the columns the readers below use: the portal's own text fields
  # (party_short of an own-name list, the status line naming the runoff
  # candidates) would carry the losers' names into the tracked copy
  x <- x[, c("ags", "unit_name", "election_date", "round", "eligible_voters",
             "number_voters", "valid_votes", "invalid_votes", "turnout",
             "candidate_votes", "candidate_voteshare", "surname", "given",
             "party", "person")]
  pub <- x
  pub$surname[pub$person != elected] <- NA
  pub$given[pub$person != elected] <- NA
  rownames(pub) <- NULL
  if (!file.exists(he26lr_public_file) || !identical(readRDS(he26lr_public_file), pub)) {
    saveRDS(pub, he26lr_public_file)
    cat("  HE 2026 Landrat: wrote the tracked copy", he26lr_public_file, "\n")
  }
  x
}

# Candidate rows (01b schema). The runoff rows pair with the first round on
# pair_key (the person's first-round rank).
he26lr_candidate_rows <- function() {
  x <- he26lr_read()
  x %>%
    group_by(round) %>%
    mutate(candidate_rank = rank(-candidate_votes, ties.method = "min"),
           n_candidates = n(),
           is_winner = round == "stichwahl" & candidate_rank == 1) %>%
    ungroup() %>%
    transmute(
      ags, ags_name = unit_name, state = "06", state_name = "Hessen",
      election_year = 2026L, election_date, election_type = "Landratswahl", round,
      eligible_voters, number_voters, valid_votes, invalid_votes, turnout,
      candidate_name = if_else(is.na(surname), NA_character_, paste0(surname, ", ", given)),
      candidate_last_name = strip_name_titles(surname),
      candidate_first_name = strip_name_titles(given),
      candidate_gender = NA_character_, candidate_party = party,
      candidate_votes = as.numeric(candidate_votes),
      candidate_voteshare = as.numeric(candidate_voteshare),
      candidate_birth_year = NA_real_, candidate_profession = NA_character_,
      office_type = "Landrat/Landrätin", n_candidates, candidate_rank, is_winner,
      pair_key = paste0("he26lr_p", person), name_restricted = FALSE,
      flag_decisive_round_missing = FALSE
    ) %>%
    as.data.frame()
}

# Election rows (01 schema): no winner in the first round (no majority).
he26lr_unharm_rows <- function() {
  x <- he26lr_read()
  x %>%
    group_by(ags, unit_name, election_date, round, eligible_voters, number_voters,
             valid_votes, invalid_votes, turnout) %>%
    summarise(winner_votes = max(candidate_votes),
              winner_party = party[which.max(candidate_votes)], .groups = "drop") %>%
    transmute(
      ags, ags_name = unit_name, state = "06", state_name = "Hessen",
      election_year = 2026L, election_date, election_type = "Landratswahl", round,
      eligible_voters = as.numeric(eligible_voters), number_voters = as.numeric(number_voters),
      valid_votes = as.numeric(valid_votes), invalid_votes = as.numeric(invalid_votes),
      turnout = as.numeric(turnout),
      winner_party = ifelse(round == "stichwahl", winner_party, NA_character_),
      winner_votes = ifelse(round == "stichwahl", as.numeric(winner_votes), NA_real_),
      winner_voteshare = ifelse(round == "stichwahl", winner_votes / valid_votes, NA_real_)
    ) %>%
    as.data.frame()
}
