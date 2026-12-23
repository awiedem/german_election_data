# Baden-Württemberg Bürgermeister-/OB-Wahlen after 11.01.2026 from Komm.ONE's
# new result pages (00_bw_2026_komm_one.py). Sourced by the BW blocks of
# 01_mayoral_unharm.R and 01b_mayoral_candidates.R. The file has the layout of
# bw_komm_one_augmented.csv plus result_status ("Amtliches Endergebnis" or
# "vorläufiges Endergebnis"); losing candidates' names are blank in it and
# sit in the gitignored bw_2026_komm_one_names_restricted.csv.

bw_2026_file <- "data/mayoral_elections/raw/baden_wuerttemberg/komm_one_2026/bw_2026_komm_one_parsed.csv"
bw_2026_names_file <- "data/mayoral_elections/raw/baden_wuerttemberg/komm_one_2026/bw_2026_komm_one_names_restricted.csv"

bw_read_2026 <- function() {
  if (!file.exists(bw_2026_file)) return(NULL)
  x <- data.table::fread(bw_2026_file, encoding = "UTF-8",
                         colClasses = list(character = c("ags", "ags_name", "state", "state_name",
                                                         "election_date", "round", "cycle_start",
                                                         "pair_id", "candidate_name",
                                                         "candidate_last_name", "candidate_first_name",
                                                         "candidate_party")))
  x <- dplyr::mutate(x, election_date = as.Date(election_date),
                     election_year = as.integer(election_year),
                     candidate_voteshare = as.numeric(candidate_voteshare),
                     is_winner = as.logical(is_winner))
  stopifnot(all(grepl("^08[0-9]{6}$", x$ags)),
            all(x$election_date > as.Date("2026-01-11")),
            all(format(x$election_date, "%u") == "7"),
            all(x$result_status %in% c("Amtliches Endergebnis", "vorläufiges Endergebnis")),
            all(x$number_voters == x$valid_votes + x$invalid_votes),
            all(x$number_voters <= x$eligible_voters))
  # one winner per complete cycle, none in an incomplete one
  w <- dplyr::summarise(dplyr::group_by(x, ags, cycle_start),
                        n = sum(is_winner), complete = all(as.logical(cycle_complete)),
                        .groups = "drop")
  stopifnot(all(w$n == ifelse(w$complete, 1L, 0L)))
  x
}

# Stop if a 2026 round is already held by the StaLA or municipal BW data, or
# follows such a round within 42 days: the parser types rounds from the 2026
# pages alone, so a cycle whose first round falls before the cutoff would be
# split in two.
bw_2026_check_held <- function(x, held) {
  x <- unique(data.frame(ags = x$ags, d = as.Date(x$election_date)))
  held <- unique(data.frame(ags = held$ags, held_date = as.Date(held$election_date)))
  j <- merge(x, held, by = "ags")
  gap <- as.numeric(j$d - j$held_date)
  if (any(gap == 0)) {
    print(j[gap == 0, ])
    stop("BW 2026 Komm.ONE rounds already held by the StaLA or municipal BW data")
  }
  if (any(gap > 0 & gap <= 42)) {
    print(j[gap > 0 & gap <= 42, ])
    stop("BW 2026 Komm.ONE round within 42 days after a round of the StaLA or municipal BW data")
  }
  invisible(TRUE)
}

# Append the 2026 rows to the municipal (Komm.ONE/votemanager) rows; stop if a
# 2026 round is already held by either municipal or StaLA data.
bw_bind_2026 <- function(bk_full, bw_stala) {
  x <- bw_read_2026()
  if (is.null(x)) {
    cat("  BW 2026 (Komm.ONE result pages): file absent\n")
    return(bk_full)
  }
  bw_2026_check_held(x, rbind(data.frame(ags = bk_full$ags, election_date = as.Date(bk_full$election_date)),
                              data.frame(ags = bw_stala$ags, election_date = as.Date(bw_stala$election_date))))
  x$cycle_start <- as.Date(x$cycle_start)
  if ("cycle_start" %in% names(bk_full)) bk_full$cycle_start <- as.Date(bk_full$cycle_start)
  x$result_status <- NULL
  cat(sprintf("  BW 2026 (Komm.ONE result pages): %d rounds, %d complete cycles\n",
              nrow(dplyr::distinct(x, ags, election_date)),
              nrow(dplyr::distinct(dplyr::filter(x, as.logical(cycle_complete)), ags, cycle_start))))
  as.data.frame(data.table::rbindlist(list(bk_full, x), use.names = TRUE, fill = TRUE))
}

# 01b: the same rows at candidate level. Losing candidates' names come from
# the restricted file (name_restricted, so they reach the restricted twin
# only); runoff rows pair with the first round by pair_id.
bw_candidates_2026 <- function(bk, bw_stala) {
  x <- bw_read_2026()
  if (is.null(x)) return(bk)
  x <- data.table::as.data.table(x)
  bw_2026_check_held(x, rbind(data.frame(ags = bk$ags, election_date = as.Date(bk$election_date)),
                              data.frame(ags = bw_stala$ags, election_date = as.Date(bw_stala$election_date))))
  x[, election_date := format(election_date, "%Y-%m-%d")]
  x[, pair_key := as.character(pair_id)]
  x[, name_restricted := name_withheld %in% c("TRUE", TRUE)]
  if (file.exists(bw_2026_names_file)) {
    bn <- data.table::fread(bw_2026_names_file, colClasses = "character", na.strings = "", encoding = "UTF-8")
    bn[, ballot_position := as.integer(ballot_position)]
    x[bn, on = .(ags, election_date, round, ballot_position),
      `:=`(candidate_name = i.candidate_name, candidate_last_name = i.candidate_last_name,
           candidate_first_name = i.candidate_first_name)]
    # every restricted row gets a name, and every name finds its row (fread
    # reads the blanked public names as "", so test for empty strings too)
    nm <- x$candidate_name[x$name_restricted]
    stopifnot(sum(x$name_restricted) == nrow(bn), !anyNA(nm), all(nzchar(nm)),
              nrow(merge(bn[, .(ags, election_date, round, ballot_position)],
                         x[name_restricted == TRUE, .(ags, election_date, round, ballot_position)])) == nrow(bn))
  }
  x[, result_status := NULL]
  if ("cycle_start" %in% names(bk)) bk[, cycle_start := as.character(cycle_start)]
  for (cl in c("flag_superseded", "flag_decisive_round_missing")) x[[cl]] <- as.logical(x[[cl]])
  data.table::rbindlist(list(bk, x), use.names = TRUE, fill = TRUE)
}
