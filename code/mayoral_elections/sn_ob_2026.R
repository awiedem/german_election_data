# Sachsen 2026: Oberbürgermeisterwahlen of Große Kreisstädte that the
# Bürgermeisteratlas (2001-2025 edition) does not yet hold. Transcribed from
# the cities' own result documents into
# data/mayoral_elections/raw/sachsen/ob_2026/sn_ob_2026_transcribed.csv
# (README there: sources, SHA-256, what was left out). Sourced by the Sachsen
# blocks of 01_mayoral_unharm.R and 01b_mayoral_candidates.R, after the atlas.
#
# Names: elected persons only. The atlas also prints losing Einzelbewerber
# and write-in persons by name; those stay unnamed here (labels "EB"/"EV")
# until Vincent decides. Losing party candidates are unnamed, as in the atlas.
# `person` links a runoff candidate to the same person's first-round row
# (pair_key), because the losers carry no name to pair on.

sn26_file <- file.path("data", "mayoral_elections", "raw", "sachsen", "ob_2026",
                       "sn_ob_2026_transcribed.csv")

sn26_read <- function() {
  x <- data.table::fread(sn26_file, encoding = "UTF-8",
                         colClasses = list(character = c("ags", "party", "candidate_name")))
  x <- as.data.frame(x)
  x$election_date <- as.Date(x$election_date)
  x$party <- ifelse(nzchar(trimws(x$party)), x$party, NA_character_)
  x$candidate_name <- ifelse(nzchar(trimws(x$candidate_name)), x$candidate_name, NA_character_)
  key <- paste(x$ags, x$election_date)
  bad <- function(msg, k) stop("Sachsen 2026 OB: ", msg, ": ", paste(unique(k), collapse = ", "))
  if (any(format(x$election_date, "%u") != "7")) bad("not a Sunday", key[format(x$election_date, "%u") != "7"])
  s <- tapply(x$candidate_votes, key, sum)
  v <- tapply(x$valid_votes, key, `[`, 1)
  if (any(s != v)) bad("candidate votes != valid votes", names(s)[s != v])
  r <- x[!duplicated(key), ]
  if (any(r$number_voters != r$valid_votes + r$invalid_votes)) bad("voters != valid + invalid", key)
  # A first round without an absolute majority (VE) must have its second
  # round in the file (SächsKomWO: zweiter Wahlgang, relative majority).
  top <- tapply(x$candidate_votes, key, max) / v
  ve <- r[r$status == "VE", ]
  for (i in seq_len(nrow(ve))) {
    sw <- r[r$ags == ve$ags[i] & r$round == "stichwahl" &
              r$election_date > ve$election_date[i] &
              r$election_date - ve$election_date[i] < 60, ]
    if (nrow(sw) != 1) bad("first round without majority but no second round", ve$ags[i])
    if (top[paste(ve$ags[i], ve$election_date[i])] > 0.5) bad("VE round with a majority", ve$ags[i])
  }
  ee1 <- r[r$status == "EE" & r$round == "hauptwahl", ]
  if (any(top[paste(ee1$ags, ee1$election_date)] <= 0.5)) bad("decided first round without majority", ee1$ags)
  # Privacy: only the elected persons are named. The candidate leading a
  # Gemeinde's last round is its elected person; every other row must be
  # unnamed and carry a pinned party or list-type label, never an own-name
  # label ("EB <surname>"), which would name a losing candidate.
  last_date <- tapply(x$election_date, x$ags, max)
  top_votes <- ave(x$candidate_votes, key, FUN = max)
  won <- x$election_date == last_date[x$ags] & x$candidate_votes == top_votes
  elected <- unique(paste(x$ags, x$person)[won])
  if (length(elected) != length(unique(x$ags))) bad("not one elected person per Gemeinde", x$ags)
  is_el <- paste(x$ags, x$person) %in% elected
  if (any(!is.na(x$candidate_name) & !is_el)) {
    bad("a candidate who was not elected is named", x$ags[!is.na(x$candidate_name) & !is_el])
  }
  if (any(is.na(x$candidate_name) & is_el)) {
    bad("an elected person is not named", x$ags[is.na(x$candidate_name) & is_el])
  }
  loser_labels <- c("AfD", "BfW", "BSW", "CDU", "Die Linke", "EB", "EV",
                    "FREIE SACHSEN", "FWvDL", "Pro HOT \u2013 SPD", "sonstige EV")
  odd <- !is_el & !is.na(x$party) & !(x$party %in% loser_labels)
  if (any(odd)) bad("a losing candidate's label is not on the pinned list", x$ags[odd])
  # every runoff candidate stood in the first round
  sw <- x[x$round == "stichwahl", ]
  for (i in seq_len(nrow(sw))) {
    if (!any(x$ags == sw$ags[i] & x$round == "hauptwahl" & x$person == sw$person[i])) {
      bad("runoff candidate missing from the first round", sw$ags[i])
    }
  }
  x
}

# Candidate rows (01b schema).
sn26_candidate_rows <- function() {
  x <- sn26_read()
  x %>%
    group_by(ags, election_date) %>%
    mutate(candidate_rank = rank(-candidate_votes, ties.method = "min"),
           n_candidates = n(),
           is_winner = candidate_rank == 1) %>%
    ungroup() %>%
    transmute(
      ags, ags_name, state = "14", state_name = "Sachsen",
      election_year = 2026, election_date,
      election_type = "Oberbürgermeisterwahl", round,
      eligible_voters, number_voters, valid_votes, invalid_votes,
      turnout = number_voters / eligible_voters,
      candidate_name,
      candidate_last_name = strip_name_titles(stringr::str_trim(sub(",.*$", "", candidate_name))),
      candidate_first_name = strip_name_titles(stringr::str_trim(
        ifelse(is.na(candidate_name), NA_character_, sub("^[^,]*,\\s*", "", candidate_name)))),
      candidate_party = party, candidate_votes,
      candidate_voteshare = candidate_votes / valid_votes,
      candidate_rank, n_candidates, is_winner,
      pair_key = paste0("sn26_", ags, "_", person),
      name_restricted = FALSE
    ) %>%
    as.data.frame()
}

# Election rows (01 schema).
sn26_unharm_rows <- function() {
  x <- sn26_read()
  x %>%
    group_by(ags, ags_name, election_date, round, status, eligible_voters,
             number_voters, valid_votes, invalid_votes) %>%
    summarise(winner_votes = max(candidate_votes),
              winner_party = party[which.max(candidate_votes)], .groups = "drop") %>%
    transmute(
      ags, ags_name, state = "14", state_name = "Sachsen", election_year = 2026,
      election_date, election_type = "Oberbürgermeisterwahl",
      eligible_voters, number_voters, valid_votes, invalid_votes,
      turnout = number_voters / eligible_voters,
      # as the atlas: no winner party for a first round that needs a second
      winner_party = ifelse(status == "VE", NA_character_, winner_party),
      winner_votes, winner_voteshare = winner_votes / valid_votes, round
    ) %>%
    as.data.frame()
}
