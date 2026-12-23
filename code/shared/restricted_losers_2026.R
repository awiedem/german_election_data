# Losing candidates of 2026 elections are named in the restricted twins only
# (Vincent, 2026-12-22: first for the elections added in December 2026, then
# for the 2026 rounds published before). GERDA publishes the elected persons'
# names; the twins keep everyone's.
#
# restricted_loser_2026() marks the rows: every non-winner of an election
# held in 2026, plus Gifhorn's Landratswahl of 26.10.2025, which came with the
# Niedersachsen 2026 portal collection. 01b_mayoral_candidates.R and
# 01_landrat_combine.R source this file and strip these rows' personal fields
# from the public files. Sources that name such losers:
#   - Niedersachsen Landrat/OB 13./27.09.2026 and Gifhorn 2025 (ni_2026.R) and
#     Hessen Landrat Schwalm-Eder 08./29.11.2026 (he_landrat_2026.R): their own
#     tracked copies;
#   - Schleswig-Holstein (sh_mayoral_scraped.rds), Hessen (he_hist_parsed.csv,
#     he2026_parsed.csv) and Mecklenburg-Vorpommern (mv_parsed.csv): multi-year
#     tables with tracked copies written by pc26_source() below;
#   - Baden-Württemberg 2026 (bw_2026_komm_one.R) restricts its losers in its
#     own reader; Bayern, Sachsen and Thüringen name no 2026 loser, and
#     Brandenburg and Sachsen-Anhalt losers are restricted in every year.
# The raw files that name these losers are gitignored.

restricted_loser_2026 <- function(df) {
  a <- as.character(df$ags)
  d <- as.Date(df$election_date)
  y26 <- format(d, "%Y") %in% "2026"
  gifhorn <- a %in% "03151000" & d %in% as.Date("2025-10-26")
  (y26 | gifhorn) & !(df$is_winner %in% TRUE)
}

# Tracked copies of multi-year source tables --------------------------------
# A copy (<name>_public.csv / <name>_public.rds, next to the raw table) holds
# the raw table's columns and values, except in its 2026 rows: there the name
# of every candidate but the elected person is replaced by a placeholder
# ("withheld 1", "withheld 2", ... in order of appearance, the same for one
# person in every round, so the rounds still pair) and their first name,
# gender, title, birth year and profession are blank. The public files built
# from a copy are identical to those built from the raw table, since these
# rows' personal fields are stripped anyway.
#
# pc26_source(raw) returns `raw` when it exists, after rewriting the copy if
# its content changed, and otherwise the copy's path. The reader then reads
# that path with its usual call: a CSV copy parses to the same values as the
# raw CSV (tested with fread's defaults and with character colClasses).

pc26_copy_path <- function(raw) sub("\\.(csv|rds)$", "_public.\\1", raw)

pc26_withhold <- function(x, label) {
  d <- substr(as.character(x$election_date), 1, 10)
  r26 <- which(substr(d, 1, 4) == "2026")
  if (!length(r26)) return(x)
  txt <- function(v) { v <- as.character(v); v[is.na(v)] <- ""; trimws(v) }
  nm <- txt(x$candidate_name)
  if (all(c("candidate_last_name", "candidate_first_name") %in% names(x))) {
    alt <- trimws(paste(txt(x$candidate_last_name), txt(x$candidate_first_name)))
    nm[nm == ""] <- alt[nm == ""]
  }
  # A person is their runoff link where the table has one (he_hist_parsed's
  # pair_id joins a first-round and a runoff row even when the two spell the
  # name differently), else their name.
  pid <- if ("pair_id" %in% names(x)) txt(x$pair_id) else rep("", nrow(x))
  key <- ifelse(nzchar(pid), paste0("p:", pid), paste0("n:", nm))
  blank <- function(v, j) { v[j] <- if (is.character(v)) "" else NA; v }
  # One election = a first round and the runoffs after it, up to the unit's
  # next first round (a repeat election starts its own).
  unit <- paste(x$ags, x$election_type)[r26]
  cyc <- d[r26]
  for (u in unique(unit)) {
    i <- which(unit == u)
    hw <- sort(unique(d[r26][i][x$round[r26][i] == "hauptwahl"]))
    for (m in i) {
      s <- hw[hw <= d[r26][m]]
      if (length(s)) cyc[m] <- max(s)
    }
  }
  grp <- paste(unit, cyc)
  for (g in unique(grp)) {
    i <- r26[grp == g]
    if (!any(nm[i] != "")) next
    dec <- i[d[i] == max(d[i])]
    if ("is_winner" %in% names(x)) {
      won <- dec[toupper(as.character(x$is_winner[dec])) %in% c("TRUE", "T", "1")]
    } else {
      v <- suppressWarnings(as.numeric(x$candidate_votes[dec]))
      won <- if (all(is.na(v))) integer(0) else dec[!is.na(v) & v == max(v, na.rm = TRUE)]
    }
    if (length(won) != 1L || !nzchar(nm[won]))
      stop(label, ": no single named elected person in the decisive round of ", g)
    elected <- i[key[i] == key[won] | nm[i] == nm[won]]
    rest <- setdiff(i, elected)
    rest <- rest[nzchar(nm[rest])]
    others <- unique(key[rest])
    for (k in seq_along(others)) {
      j <- rest[key[rest] == others[k]]
      tok <- paste("withheld", k)
      x$candidate_name[j] <- tok
      if ("candidate_last_name" %in% names(x)) x$candidate_last_name[j] <- tok
      for (cl in intersect(c("candidate_first_name", "candidate_title", "candidate_gender",
                             "candidate_birth_year", "candidate_profession"), names(x)))
        x[[cl]] <- blank(x[[cl]], j)
    }
  }
  x
}

pc26_source <- function(raw, label = basename(raw)) {
  copy <- pc26_copy_path(raw)
  if (file.exists(raw)) {
    if (grepl("\\.rds$", raw)) {
      y <- pc26_withhold(readRDS(raw), label)
      if (!file.exists(copy) || !identical(readRDS(copy), y)) saveRDS(y, copy)
    } else {
      y <- pc26_withhold(data.table::fread(raw, colClasses = "character", na.strings = NULL,
                                           encoding = "UTF-8"), label)
      tmp <- tempfile(fileext = ".csv")
      data.table::fwrite(y, tmp, na = "")
      if (!file.exists(copy) ||
          !identical(readLines(tmp, encoding = "UTF-8"), readLines(copy, encoding = "UTF-8")))
        file.copy(tmp, copy, overwrite = TRUE)
      unlink(tmp)
    }
    return(raw)
  }
  if (file.exists(copy)) {
    cat("  ", label, ": raw table missing; rows from the tracked copy ", copy, "\n", sep = "")
    return(copy)
  }
  raw
}
