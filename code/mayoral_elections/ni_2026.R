# Niedersachsen 2026: Landrat and Oberbürgermeister elections of 13.09.2026
# (LSN, KW2026/reports/DW/DW_Einzel.pdf), their runoffs of 27.09.2026 and
# Gifhorn's Landratswahl of 26.10.2025 (Kreis and city portals, parsed by
# 00_ni_2026_runoffs.py). Sourced inside the Niedersachsen blocks of
# 01_mayoral_unharm.R and 01b_mayoral_candidates.R.
#
# Scope: only Landrat/OB elections. The same PDF holds 347 Bürgermeister and
# Samtgemeindebürgermeister elections; their 94 runoffs are published only by
# the Gemeinden, so they are left out until those are collected.

ni26_portal_file <- file.path(
  "data", "mayoral_elections", "raw", "niedersachsen", "votemanager_2026",
  "ni_2026_portal_parsed.csv")
ni26_hw_date <- as.Date("2026-09-13")
ni26_sw_date <- as.Date("2026-09-27")
ni26_types <- c("Landratswahl", "Oberbürgermeisterwahl")

# The Landrat and OB elections of 13.09.2026, pinned (checked against the page
# headings, 2026-12-22). The NI page classifier types OB from the whole page
# text; this pin stops a Bürgermeister page (e.g. a candidate whose Beruf is
# Oberbürgermeister) from entering as an OB election.
ni26_ob_ags <- c(
  "03101000", "03102000", "03103000", "03159016", "03241001", "03252006",
  "03351006", "03352011", "03355022", "03401000", "03402000", "03403000",
  "03404000", "03405000", "03454032")
ni26_lr_ags <- c(
  "03153000", "03154000", "03155000", "03157000", "03158000", "03159000",
  "03241000", "03252000", "03254000", "03255000", "03256000", "03257000",
  "03351000", "03354000", "03355000", "03356000", "03357000", "03358000",
  "03359000", "03360000", "03361000", "03451000", "03452000", "03453000",
  "03454000", "03455000", "03456000", "03457000", "03458000", "03459000",
  "03460000", "03461000", "03462000")
stopifnot(length(ni26_ob_ags) == 15, length(ni26_lr_ags) == 33)

# The LSN report, the portal files and the parsed portal table name every
# candidate. Losing candidates are named in the restricted twin only (Vincent,
# 2026-12-22; code/shared/restricted_losers_2026.R), so these raw files are
# gitignored. A full build writes tracked copies of the 2026 rows: the election
# rows of 01 (no names) and the candidate rows of 01b with the elected persons
# named only. A clone without the raw files builds from them. The copies are
# .rds because a CSV does not give doubles back exactly.
ni26_pdf_file <- file.path("data", "mayoral_elections", "raw", "niedersachsen",
                           "Direktwahlen in Niedersachsen 2006-2025", "DW2026",
                           "DW_Einzel.pdf")
ni26_public_unharm <- file.path(dirname(ni26_portal_file), "ni_2026_unharm_public.rds")
ni26_public_cands <- file.path(dirname(ni26_portal_file), "ni_2026_candidates_public.rds")
ni26_personal_cols <- c("candidate_name", "candidate_last_name", "candidate_first_name",
                        "candidate_title", "candidate_gender", "candidate_birth_year",
                        "candidate_profession")
ni26_have_raw <- function() file.exists(ni26_pdf_file) && file.exists(ni26_portal_file)

ni26_read_public <- function(f) {
  if (!file.exists(f)) {
    stop("Niedersachsen 2026: neither the raw files (", ni26_pdf_file, ", ",
         ni26_portal_file, ") nor the tracked copy ", f, " exist")
  }
  cat("    NI 2026: raw files missing; rows from the tracked copy", f, "\n")
  readRDS(f)
}

# Writes x to f unless f already holds the same rows (no churn in git).
ni26_write_public <- function(x, f) {
  x <- as.data.frame(x)
  rownames(x) <- NULL
  if (file.exists(f) && identical(readRDS(f), x)) return(invisible(FALSE))
  saveRDS(x, f)
  cat("    NI 2026: wrote the tracked copy", f, "(", nrow(x), "rows )\n")
  invisible(TRUE)
}

# Election rows of 01: no personal field may be in them.
ni26_unharm_public <- function(x) {
  bad <- grep("(^|_)(name|last_name|first_name|title|gender|birth_year|profession)$",
              names(x), value = TRUE)
  bad <- setdiff(bad, c("ags_name", "state_name"))
  if (length(bad)) stop("NI 2026: election rows carry personal columns: ", paste(bad, collapse = ", "))
  x
}

# Candidate rows of 01b with an opaque person key (pair_key): a first-round
# row's position in its election; a runoff row takes the key of the first-round
# row whose name it copies (ni26_candidate_rows()). The runoff pairing in 01b
# then does not depend on the names, so the copy without the losers' names
# pairs the same way.
ni26_keyed <- function(x) {
  x <- as.data.frame(x)
  if ("pair_key" %in% names(x) && any(!is.na(x$pair_key))) stop("NI 2026: rows already keyed")
  hw <- x$round == "hauptwahl"
  k <- ave(rep(1L, sum(hw)), x$ags[hw], as.character(x$election_date[hw]), FUN = seq_along)
  x$pair_key <- NA_character_
  x$pair_key[hw] <- paste0("ni26_", x$ags[hw], "_", format(x$election_date[hw]), "_", k)
  hwi <- which(hw & x$election_date == ni26_hw_date)
  hk <- paste(x$ags[hwi], x$candidate_name[hwi])
  sw <- which(!hw)
  m <- match(paste(x$ags[sw], x$candidate_name[sw]), hk)
  if (anyNA(x$candidate_name[hw]) || anyDuplicated(hk) || anyNA(m) || anyDuplicated(m)) {
    stop("NI 2026: a runoff row does not match exactly one first-round candidate by name")
  }
  x$pair_key[sw] <- x$pair_key[hwi][m]
  x
}

# The copy of the keyed candidate rows: personal fields only for the elected
# person of each election (the runoff's leader where there is one, else the
# first round's), as 01b decides.
ni26_public_rows <- function(x) {
  cyc <- ifelse(x$round == "stichwahl", format(ni26_hw_date), format(x$election_date))
  score <- dplyr::coalesce(as.numeric(x$candidate_votes), as.numeric(x$candidate_voteshare))
  elected <- character(0)
  for (g in unique(paste(x$ags, cyc))) {
    i <- which(paste(x$ags, cyc) == g)
    j <- if (any(x$round[i] == "stichwahl")) i[x$round[i] == "stichwahl"] else i
    top <- j[score[j] == max(score[j])]
    if (length(top) != 1) stop("NI 2026: no single leader in ", g)
    if (length(j) == 1 && isTRUE(x$candidate_voteshare[j] <= 0.5)) stop("NI 2026: Ja/Nein ballot without a majority in ", g)
    elected <- c(elected, x$pair_key[top])
  }
  lose <- !(x$pair_key %in% elected)
  for (cl in intersect(ni26_personal_cols, names(x))) x[[cl]][lose] <- NA
  cat("    NI 2026: copy names", length(elected), "elected persons;", sum(lose),
      "losing rows without personal fields\n")
  x
}

# Stops unless the 13.09.2026 rows of x are exactly the pinned elections, and
# unless no other Niedersachsen source holds a round of the portal elections.
ni26_check_scope <- function(x, other) {
  x <- x[x$election_date == ni26_hw_date, , drop = FALSE]
  ob <- unique(x$ags[x$election_type == "Oberbürgermeisterwahl"])
  lr <- unique(x$ags[x$election_type == "Landratswahl"])
  if (!setequal(ob, ni26_ob_ags) || !setequal(lr, ni26_lr_ags)) {
    stop("NI 2026: Landrat/OB elections of 13.09.2026 differ from the pins (OB ",
         length(ob), ", Landrat ", length(lr), ")")
  }
  if (!is.null(other) && nrow(other)) {
    clash <- other$ags %in% c(ni26_ob_ags, ni26_lr_ags, "03151000") &
      other$election_date >= as.Date("2025-10-01")
    if (any(clash)) stop("NI 2026: another Niedersachsen source already holds ",
                         sum(clash), " rows of these elections")
  }
  invisible(TRUE)
}

# pdftools::pdf_text() crops the 2026 pages: they are declared 852 x 595 pt but
# printed portrait, so every line below y = 595 is lost (candidates 8 and up;
# Braunschweig OB lost 11,316 of 124,723 valid votes). pdftotext -layout reads
# the whole page. On the 379 pages pdf_text renders whole, both give the same
# candidate rows (checked 2026-12-22).
ni_pdf_pages_pdftotext <- function(path) {
  exe <- Sys.which("pdftotext")
  if (!nzchar(exe)) stop("pdftotext (poppler) is needed to read ", path)
  txt <- suppressWarnings(
    system2(exe, c("-layout", "-enc", "UTF-8", shQuote(path), "-"), stdout = TRUE))
  st <- attr(txt, "status")
  if (!is.null(st) && st != 0) stop("pdftotext failed (status ", st, ") on ", path)
  pages <- strsplit(paste(txt, collapse = "\n"), "\f", fixed = TRUE)[[1]]
  pages <- pages[nzchar(trimws(pages))]
  if (!length(pages)) stop("pdftotext returned no pages for ", path)
  key <- stringr::str_extract(pages, "Schlüssel:\\s*(\\d+)", group = 1)
  # A continuation page repeats the heading and the Schlüssel but has no A-D
  # block, and pdftotext prints its lines with less indentation than the parser
  # keys on. Append its candidate lines to the page before, indented by four
  # spaces. Only Region Hannover (11 candidates) runs over a page in 2026.
  cont <- which(c(FALSE, key[-1] == key[-length(key)]) &
                  !grepl("Wahlberechtigte", pages))
  for (i in rev(cont)) {
    lines <- strsplit(pages[i], "\n")[[1]]
    start <- grep("zwischen|Schlüssel:", lines)
    lines <- lines[(max(start) + 1):length(lines)]
    pages[i - 1] <- paste0(pages[i - 1], "\n",
                           paste0("    ", lines, collapse = "\n"))
  }
  if (length(cont)) pages <- pages[-cont]
  pages
}

ni26_read_portal <- function() {
  if (!file.exists(ni26_portal_file)) {
    stop("Niedersachsen 2026: ", ni26_portal_file, " missing; run ",
         "python3 -P code/mayoral_elections/00_ni_2026_runoffs.py --offline")
  }
  p <- data.table::fread(ni26_portal_file, encoding = "UTF-8",
                         colClasses = list(character = c("ags", "label_short",
                                                         "label_long")))
  p <- as.data.frame(p)
  p$election_date <- as.Date(p$election_date)
  p
}

ni26_norm <- function(x) {
  x <- gsub("\\b(Dr|Prof)\\.\\s*", "", x, perl = TRUE)
  x <- tolower(trimws(x))
  x <- chartr("äöüß", "aous", x)
  gsub("[^a-z]", "", x)
}

# Surname from a portal label: "Dr. Surname, Party" -> "Surname".
ni26_surname <- function(label_short) {
  s <- sub(",.*$", "", label_short)
  trimws(gsub("\\b(Dr|Prof)\\.\\s*", "", s, perl = TRUE))
}

# Index of the one candidate whose surname matches sn: exactly, else within
# edit distance 2 while every other candidate is further away. The portals and
# the LSN spell one surname differently in 2026 (Wolfenbüttel Landrat, one
# letter); the published spelling stays the LSN's, as in earlier years.
ni26_pick <- function(sn, surnames) {
  a <- ni26_norm(sn)
  b <- ni26_norm(surnames)
  hit <- which(b == a)
  if (length(hit) == 1) return(hit)
  if (length(hit) > 1) return(integer(0))
  d <- as.vector(adist(a, b))
  hit <- which(d <= 2 & d == min(d))
  if (length(hit) == 1 && sum(d <= 2) == 1) {
    ni26_spelling_diffs <<- ni26_spelling_diffs + 1L
    return(hit)
  }
  integer(0)
}
ni26_spelling_diffs <- 0L

# "Given Surname, Partei und Given Surname, Partei" -> two rows (name, party).
# Stops unless exactly one " und " splits the line into two "name, party" parts.
ni26_split_zwischen <- function(line) {
  pos <- gregexpr(" und ", line, fixed = TRUE)[[1]]
  ok <- pos[vapply(pos, function(p) {
    l <- substr(line, 1, p - 1); r <- substr(line, p + 5, nchar(line))
    grepl(", ", l, fixed = TRUE) && grepl(", ", r, fixed = TRUE) &&
      !grepl(", ", sub("^[^,]*, ", "", l), fixed = TRUE)
  }, logical(1))]
  if (length(ok) != 1) stop("NI 2026: cannot split runoff line into two candidates")
  seg <- c(substr(line, 1, ok - 1), substr(line, ok + 5, nchar(line)))
  data.frame(name = trimws(sub(",.*$", "", seg)),
             party = trimws(sub("^[^,]*,\\s*", "", seg)), stringsAsFactors = FALSE)
}

# Assign every runoff candidate to a Hauptwahl candidate of the same election.
# hw: candidate rows of the 13.09.2026 Hauptwahl (01b schema).
# Returns the portal rows with hw_row (row index into hw). Stops unless each
# runoff pairs two distinct Hauptwahl candidates who were the top two.
ni26_match_runoffs <- function(portal, hw) {
  sw <- portal[portal$round == "stichwahl", , drop = FALSE]
  if (any(sw$election_date != ni26_sw_date)) {
    stop("NI 2026: a portal runoff is not dated ", ni26_sw_date)
  }
  sw$hw_row <- NA_integer_
  for (a in unique(sw$ags)) {
    h <- which(hw$ags == a & hw$election_date == ni26_hw_date)
    if (!length(h)) stop("NI 2026 runoff ", a, ": no Hauptwahl of 13.09.2026")
    top2 <- h[order(-hw$candidate_votes[h])][1:2]
    for (j in which(sw$ags == a)) {
      sn <- ni26_surname(sw$label_short[j])
      if (nzchar(sn)) {
        hit <- top2[ni26_pick(sn, hw$candidate_last_name[top2])]
      } else {
        # Region Hannover: shares only, the source names the party
        party <- sub("^.*,\\s*", "", sw$label_short[j])
        hit <- top2[hw$candidate_party[top2] == party]
      }
      if (length(hit) != 1) {
        stop("NI 2026 runoff ", a, ": candidate ", j - min(which(sw$ags == a)) + 1,
             " matches ", length(hit), " of the Hauptwahl's top two")
      }
      sw$hw_row[j] <- hit
    }
    if (anyDuplicated(sw$hw_row[sw$ags == a])) {
      stop("NI 2026 runoff ", a, ": both candidates matched one person")
    }
  }
  sw
}

# Candidate rows (01b schema) for the runoffs and for Gifhorn 2025.
ni26_candidate_rows <- function(hw) {
  portal <- ni26_read_portal()
  sw <- ni26_match_runoffs(portal, hw)
  need <- unique(hw$ags[hw$election_date == ni26_hw_date & hw$needs_stichwahl])
  if (!setequal(need, unique(sw$ags))) {
    stop("NI 2026: Hauptwahlen needing a runoff (", length(need),
         ") and runoffs held (", length(unique(sw$ags)), ") differ: ",
         paste(setdiff(union(need, sw$ags), intersect(need, sw$ags)), collapse = ", "))
  }
  base <- hw[sw$hw_row, c("ags", "ags_name", "state", "state_name",
                          "election_year", "election_type", "candidate_name",
                          "candidate_last_name", "candidate_first_name",
                          "candidate_party", "candidate_profession",
                          "candidate_birth_year"), drop = FALSE]
  out <- base
  out$election_date <- ni26_sw_date
  out$round <- "stichwahl"
  out$needs_stichwahl <- FALSE
  out$eligible_voters <- sw$eligible_voters
  out$number_voters <- sw$number_voters
  out$valid_votes <- sw$valid_votes
  out$invalid_votes <- sw$invalid_votes
  out$turnout <- ifelse(!is.na(sw$turnout), sw$turnout,
                        sw$number_voters / sw$eligible_voters)
  out$candidate_votes <- sw$candidate_votes
  out$candidate_voteshare <- ifelse(!is.na(sw$candidate_voteshare),
                                    sw$candidate_voteshare,
                                    sw$candidate_votes / sw$valid_votes)

  # Gifhorn, 26.10.2025: a Landratswahl outside the general dates, decided in
  # the first round; no LSN page. Names from the portal ("Given Surname, Party").
  g <- portal[portal$round == "hauptwahl", , drop = FALSE]
  if (nrow(g) != 4 || any(g$ags != "03151000")) {
    stop("NI 2026 portal: expected Gifhorn 2025 (4 candidates) as the only Hauptwahl")
  }
  full <- trimws(sub(",.*$", "", g$label_long))
  last <- ni26_surname(g$label_short)
  first <- trimws(mapply(function(f, l) sub(paste0("\\s*", l, "$"), "", f), full, last))
  first <- trimws(gsub("\\b(Dr|Prof)\\.\\s*", "", first, perl = TRUE))
  gif <- data.frame(
    ags = g$ags, ags_name = "Gifhorn", state = "03", state_name = "Niedersachsen",
    election_year = 2025L, election_type = "Landratswahl",
    candidate_name = paste0(last, ", ", first), candidate_last_name = last,
    candidate_first_name = first,
    candidate_party = sub("^[^,]*,\\s*", "", g$label_short),
    candidate_profession = NA_character_, candidate_birth_year = NA_real_,
    election_date = g$election_date, round = "hauptwahl", needs_stichwahl = FALSE,
    eligible_voters = g$eligible_voters, number_voters = g$number_voters,
    valid_votes = g$valid_votes, invalid_votes = g$invalid_votes,
    turnout = g$number_voters / g$eligible_voters,
    candidate_votes = g$candidate_votes,
    candidate_voteshare = g$candidate_votes / g$valid_votes,
    stringsAsFactors = FALSE)
  if (max(gif$candidate_voteshare) <= 0.5) stop("Gifhorn 2025: no majority")
  out <- dplyr::bind_rows(out, gif)
  rownames(out) <- NULL
  out
}

# Election rows (01 schema) for the runoffs and for Gifhorn 2025. hw holds the
# 13.09.2026 election rows; the runoff winner's party comes from the
# Hauptwahl page's "Stichwahl erforderlich zwischen A, Partei und B, Partei".
ni26_unharm_rows <- function(hw, pages) {
  portal <- ni26_read_portal()
  key <- stringr::str_extract(pages, "Schlüssel:\\s*(\\d+)", group = 1)
  pags <- ifelse(nchar(key) <= 3, paste0("03", stringr::str_pad(key, 3, "left", "0"), "000"),
                 paste0("03", stringr::str_pad(key, 6, "left", "0")))
  # The runoff line can wrap (Region Hannover does): take everything up to the
  # A-D block and squish it.
  zw <- stringr::str_squish(stringr::str_match(
    pages, "(?s)zwischen\\s+(.*?)\\n\\s*A\\s+Wahlberechtigte")[, 2])
  sw <- portal[portal$round == "stichwahl", , drop = FALSE]
  need <- hw$ags[hw$election_date == ni26_hw_date & hw$needs_stichwahl]
  if (!setequal(need, unique(sw$ags)) || anyDuplicated(need)) {
    stop("NI 2026: runoffs held and Hauptwahlen needing one differ")
  }
  rows <- list()
  for (a in unique(sw$ags)) {
    s <- sw[sw$ags == a, , drop = FALSE]
    h <- hw[hw$ags == a & hw$election_date == ni26_hw_date, , drop = FALSE]
    w <- s[if (all(is.na(s$candidate_votes))) which.max(s$candidate_voteshare)
           else which.max(s$candidate_votes), ]
    line <- zw[which(pags == a)][1]
    if (is.na(line)) stop("NI 2026 runoff ", a, ": no runoff line on its page")
    party <- sub("^.*,\\s*", "", w$label_short)
    sn <- ni26_surname(w$label_short)
    if (nzchar(sn)) {
      two <- ni26_split_zwischen(line)
      k <- ni26_pick(sn, sub("^.*\\s", "", two$name))
      if (length(k) != 1) stop("NI 2026 runoff ", a, ": winner not in the Hauptwahl's runoff line")
      party <- two$party[k]
    }
    valid <- s$valid_votes[1]
    share <- if (!is.na(w$candidate_votes)) w$candidate_votes / valid else w$candidate_voteshare
    if (share <= 0.5) stop("NI 2026 runoff ", a, ": winner at or below 50 %")
    rows[[a]] <- data.frame(
      ags = a, ags_name = h$ags_name, state = "03", state_name = "Niedersachsen",
      election_year = 2026L, election_date = ni26_sw_date,
      election_type = h$election_type, needs_stichwahl = FALSE,
      eligible_voters = s$eligible_voters[1], number_voters = s$number_voters[1],
      valid_votes = valid, invalid_votes = s$invalid_votes[1],
      turnout = if (!is.na(s$turnout[1])) s$turnout[1]
                else s$number_voters[1] / s$eligible_voters[1],
      winner_party = party, winner_votes = w$candidate_votes,
      winner_voteshare = share, round = "stichwahl", stringsAsFactors = FALSE)
  }
  g <- portal[portal$round == "hauptwahl", , drop = FALSE]
  gw <- g[which.max(g$candidate_votes), ]
  rows[["gifhorn"]] <- data.frame(
    ags = "03151000", ags_name = "Gifhorn", state = "03", state_name = "Niedersachsen",
    election_year = 2025L, election_date = gw$election_date,
    election_type = "Landratswahl", needs_stichwahl = FALSE,
    eligible_voters = gw$eligible_voters, number_voters = gw$number_voters,
    valid_votes = gw$valid_votes, invalid_votes = gw$invalid_votes,
    turnout = gw$number_voters / gw$eligible_voters,
    winner_party = sub("^[^,]*,\\s*", "", gw$label_short),
    winner_votes = gw$candidate_votes,
    winner_voteshare = gw$candidate_votes / gw$valid_votes,
    round = "hauptwahl", stringsAsFactors = FALSE)
  out <- dplyr::bind_rows(rows)
  rownames(out) <- NULL
  out
}
