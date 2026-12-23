### Combine scraped Landrat data with existing landrat outputs from the mayoral pipeline
# Vincent Heddesheimer, May 2026
#
# Inputs:
#   data/landrat_elections/final/landrat_unharm.{rds,csv}        (from mayoral pipeline — BY, NRW, RLP, NI, SL)
#   data/landrat_elections/final/landrat_candidates.{rds,csv}    (from mayoral pipeline)
#   data/landrat_elections/raw/sachsen/                          (from 00_sn_scrape.R)
#   data/landrat_elections/raw/brandenburg/                      (from 00_bb_scrape.R)
#   data/landrat_elections/raw/sachsen_anhalt/                   (from 00_st_scrape.R)
#
# Outputs (overwrites):
#   data/landrat_elections/final/landrat_unharm.{rds,csv}
#   data/landrat_elections/final/landrat_candidates.{rds,csv}
#
# Schema matches the existing landrat outputs. Per-state parsers below.
# Run order: after 00_*_scrape.R for each state, after the mayoral pipeline.

rm(list = ls())
gc()

pacman::p_load(tidyverse, here, conflicted, rvest, xml2,
               readxl, data.table, lubridate)
conflict_prefer("filter", "dplyr"); conflict_prefer("year", "lubridate")
conflict_prefer("first", "dplyr"); conflict_prefer("between", "dplyr")
setwd(here::here())

# ============================================================================
# Helpers
# ============================================================================

# Pad numeric Kreis code to standard 8-digit AGS (state_prefix + kreis + 000)
build_ags <- function(state_prefix, kreis_code) {
  k <- str_pad(as.character(kreis_code), width = 5, side = "left", pad = "0")
  # If already 5-digit (state+kreis), append 000; if 8-digit, return as-is.
  if (nchar(k) == 5) {
    paste0(k, "000")
  } else if (nchar(k) == 8) {
    k
  } else {
    sprintf("%s%s000", state_prefix, str_pad(as.character(kreis_code),
                                              width = 3, side = "left", pad = "0"))
  }
}

# Split a candidate name field "Müller, Karl (CDU)" into name and party
split_name_party <- function(s) {
  s <- str_squish(s)
  pty <- str_match(s, "\\(([^)]+)\\)$")[, 2]
  nm  <- str_squish(sub("\\s*\\([^)]+\\)$", "", s))
  list(name = nm, party = pty)
}

# Split a candidate name into surname and given name(s). candidate_name keeps the
# source string verbatim; only the two derived parts are cleaned. The scraped
# sources use every order: "Last, First" (TH, SN, most ST), "First Last" (11 of
# 14 BB Kreise), a title before either part or as a third field ("Dr. Groß,
# Markus", "Lenk, Dr. Tassilo", "Ermrich, Michael, Dr."), and name particles on
# either side ("Erika von Muster", "Muster, von Max"; invented). Titles are removed
# with the same rule as strip_name_titles() in 01b_mayoral_candidates.R.
strip_name_titles <- function(x) {
  x <- as.character(x)
  ttl <- "^(Prof\\.|Dr\\.|Dipl\\.[-[:alpha:].]*|Ing\\.|med\\.|rer\\.|nat\\.|phil\\.|jur\\.|oec\\.|paed\\.|theol\\.|h\\.\\s?c\\.|habil\\.)\\s*"
  for (i in 1:4) x <- str_trim(str_replace(x, ttl, ""))
  ifelse(is.na(x) | !nzchar(x), NA_character_, x)
}
split_person_name <- function(x) {
  x <- str_squish(as.character(x))
  particle <- "^((?:von|van|de|der|den|zu|zur|vom|zum|ter|ten)(?:\\s+(?:der|den|dem|zu))?)\\s+"
  last <- first <- rep(NA_character_, length(x))
  comma <- !is.na(x) & grepl(",", x)
  # "Last, First[, Dr.]": drop trailing title fields, then titles on either part
  rest <- str_replace(x[comma], "^[^,]*,\\s*", "")
  rest <- str_replace(rest, "(,\\s*(Prof\\.|Dr\\.)(\\s*(Prof\\.|Dr\\.))*)+\\s*$", "")
  l <- strip_name_titles(str_extract(x[comma], "^[^,]+"))
  f <- strip_name_titles(rest)
  pm <- str_match(f, particle)                 # "Muster, von Max" -> "von Muster" (invented)
  moved <- !is.na(pm[, 1])
  l[moved] <- paste(pm[moved, 2], l[moved])
  f[moved] <- str_trim(str_replace(f[moved], particle, ""))
  last[comma] <- l
  first[comma] <- ifelse(is.na(f) | !nzchar(f), NA_character_, f)
  # "First [particle] Last"
  plain <- !is.na(x) & !comma
  s <- strip_name_titles(x[plain])
  tok <- str_split(s, " ")
  for (i in seq_along(tok)) {
    t <- tok[[i]]
    if (length(t) == 0 || all(is.na(t))) next
    k <- length(t)
    while (k > 1 && grepl("^(von|van|de|der|den|dem|zu|zur|vom|zum|ter|ten)$", t[k - 1])) k <- k - 1
    last[which(plain)[i]] <- paste(t[k:length(t)], collapse = " ")
    if (k > 1) first[which(plain)[i]] <- paste(t[1:(k - 1)], collapse = " ")
  }
  list(last = last, first = first)
}

parse_de_num <- function(x) {
  x <- gsub("\\.", "", x)
  x <- gsub(",", ".", x)
  x <- gsub("\\s+", "", x)
  suppressWarnings(as.numeric(x))
}

# ---- Bayern, Brandenburg, Sachsen-Anhalt and Thüringen anonymisation -------
# VERBATIM COPY of anonymise_losers() and withheld_loser_states in
# code/mayoral_elections/01b_mayoral_candidates.R (~line 2717). THE TWO COPIES
# MUST STAY IN SYNC. It is needed here as well because this script re-binds new
# candidate rows onto the already-anonymised landrat_candidates and rewrites
# the file — so without it, re-running the combine undoes 01b's anonymisation
# for the ST Landrat rows this script's own scraper contributes (85 named
# losing candidates from 2007/2014/2015).
#
# The Statistisches Landesamt Sachsen-Anhalt supplies its candidate data for
# SCIENTIFIC USE ONLY; only anonymised data may be redistributed. Independently,
# § 80 KWO LSA bars publishing Wahlvorschlag (candidate) data more than six
# months after the final result — a source-independent statutory ground that
# also covers the rows scraped from the public Landeswahlleiter portal. The
# implemented project policy is therefore "all ST losers, regardless of source".
# Vote counts, shares, ranks and the Wahlvorschlagsträger (party) are NOT
# personal data and are kept, so the electoral analysis is unaffected. Winners
# are public office-holders and keep their names, exactly as in Bayern.
#
# Thüringen (16) follows the same rule (decision of 2026-10-03). Its Landesamt
# names every candidate of a recent election but withdraws the losers' names
# after a period (§ 50 Abs. 2 ThürKWO: "nicht mehr möglich"), naming only the
# elected person from then on. The official OB and Landrat files name losers
# too. GERDA publishes the elected person and keeps the others in the
# restricted twin.
#
# Bayern (09) since 2026-10-07: "Wahlen seit 1945" names nobody, and the only
# source of losing candidates' names is the LfStat candidate lists (B VII 3-2,
# 00_by_bewerber_parse.py). User decision: elected persons public, everyone
# else in the restricted twin only. Since 16.10.2026 the elected persons' names
# from the LfStat registers and lists are withheld as well (LfStat refusal); only
# the 2026 Mandatsträger names stay public.
#
# Brandenburg (12) since 2026-10-19 (user decisions 2026-10-16 and 2026-10-19):
# every losing candidate, whatever the source. The B VII 3-6 reports and the
# 2004-2013 result reports were restricted from the start (name_restricted);
# the Landeswahlleiter workbook of 31.07.2026, supplied for research under
# § 25 BbgDSG, its portal fallback and the Landrat portal pages now follow. The
# raw workbook, its parsed CSVs and the Landrat pages are gitignored; tracked
# name-stripped copies (bb_lwl_parsed_public.csv, bb_landrat_parsed_public.csv)
# rebuild the public files in a clone without them. The Sachsen-Anhalt Landrat
# raw files (lr*.csv, ST_2015_*.html) name losing candidates too and follow the
# same pattern since 2026-10-27 (user decision): gitignored, with the tracked
# copy st_landrat_parsed_public.csv.
withheld_loser_states <- c("09", "12", "15", "16")   # Bayern, Brandenburg, Sachsen-Anhalt, Thüringen
st_personal_cols <- c("candidate_name", "candidate_last_name",
                      "candidate_first_name", "candidate_title",
                      "candidate_gender", "candidate_birth_year",
                      "candidate_profession")

anonymise_losers <- function(df, label) {
  if (!all(c("ags", "is_winner") %in% names(df)) || !nrow(df)) return(df)
  idx <- substr(as.character(df$ags), 1, 2) %in% withheld_loser_states & !(df$is_winner %in% TRUE)
  n_before <- sum(idx & !is.na(df$candidate_last_name) &
                    nzchar(trimws(as.character(df$candidate_last_name))))
  for (cl in intersect(st_personal_cols, names(df))) {
    df[[cl]][idx] <- NA
  }
  cat("  ", label, ": anonymised ", sum(idx), " BY/BB/ST/TH non-winner rows (",
      n_before, " carried a name)\n", sep = "")
  df
}

# ============================================================================
# Sachsen-Anhalt parser (CSVs in ISO-8859-1)
# ============================================================================
# ---- Sachsen-Anhalt: StaLA B VII 702 annex (Kreis totals, both rounds) --------
# The StaLA registers "Landräte und Bürgermeister" of 01.08.2007 and 01.01.2009
# print the official Kreis results of the Landrat elections, both rounds
# (mayoral raw/sachsen_anhalt/stala_b702, parsed by 00_st_b702_parse.py; the
# table is gitignored because it names losing candidates). The two scans agree
# figure for figure. For 22.04.2007 they supersede lr07dat3.csv:
#  * lr07dat3.csv holds Gemeinde rows only. In Börde, Burgenlandkreis,
#    Saalekreis and Wittenberg their sum is 954-4,543 valid votes short of the
#    Kreis result with the same electorate (postal votes counted at Kreis level);
#  * the runoffs of 06.05.2007 (Anhalt-Bitterfeld, Mansfeld-Südharz, Saalekreis,
#    Salzlandkreis, Wittenberg) were never on file and were flagged
#    flag_decisive_round_missing until 2026-11-13.
# Candidates are matched to the lr07dat3.csv rows by surname, and names and
# labels stay as that file prints them; the two candidate sets must agree. The
# annex also adds three elections GERDA lacked: Altmarkkreis Salzwedel 06.05.2001
# and 24.02./09.03.2008 and Landkreis Stendal 18.12.2005, under the code of the
# election day (the Kreise before 1 July 2007 were 15370 and 15363).
st_b702_annex_file <- "data/mayoral_elections/raw/sachsen_anhalt/stala_b702/st_b702_results_restricted.csv"
st_b702_annex <- function(st_all, f = st_b702_annex_file) {
  if (!file.exists(f)) return(st_all)
  a <- fread(f, encoding = "UTF-8", na.strings = "",
             colClasses = list(character = c("stand", "kreis", "unit", "election_type", "hw_date",
                                             "sw_date", "title", "last_name", "first_name", "party")))
  surname_key <- function(x) {
    x <- sub(",.*$", "", x)
    x <- gsub("(Prof\\.|Dr\\.)\\s*", "", x)
    tolower(stringi::stri_trans_general(word(str_squish(x), 1), "Latin-ASCII"))
  }
  a <- as_tibble(a) %>%
    filter(election_type == "Landratswahl") %>%
    mutate(key = surname_key(last_name))
  # a surname twice within one issue's election would collapse in the dedup below
  twice <- a %>% count(stand, kreis, hw_date, key) %>% filter(n > 1)
  if (nrow(twice) > 0) {
    stop("ST annex: two candidates share a surname in ", paste(twice$kreis, twice$hw_date, collapse = ", "))
  }
  # one copy per election: the 2009 issue repeats the 2007 annex
  differ <- a %>%
    group_by(kreis, hw_date, key) %>%
    summarise(n_val = n_distinct(paste(votes_hw, votes_sw, eligible_hw, voters_hw, valid_hw,
                                       eligible_sw, voters_sw, valid_sw)), .groups = "drop") %>%
    filter(n_val > 1)
  if (nrow(differ) > 0) {
    stop("ST annex: the 2007 and 2009 issues disagree on ",
         paste(differ$kreis, differ$hw_date, differ$key, collapse = "; "))
  }
  old_code <- c("15081" = "15370", "15090" = "15363")
  a <- a %>%
    arrange(stand) %>%
    distinct(kreis, hw_date, key, .keep_all = TRUE) %>%
    mutate(pre = as.Date(hw_date) < as.Date("2007-01-01"))
  if (any(a$pre & !a$kreis %in% names(old_code))) {
    stop("ST annex: no pre-2007 Kreis code for ", paste(unique(a$kreis[a$pre & !a$kreis %in% names(old_code)]), collapse = ", "))
  }
  a <- a %>% mutate(ags = paste0(if_else(pre, unname(old_code[kreis]), kreis), "000"))

  out <- st_all
  for (el in split(a, paste(a$ags, a$hw_date))) {
    if (anyDuplicated(el$key)) stop("ST annex: two candidates share a surname in ", el$ags[1], " ", el$hw_date[1])
    ags_ <- el$ags[1]
    hw <- as.Date(el$hw_date[1])
    sw <- if (!is.na(el$sw_date[1])) as.Date(el$sw_date[1]) else as.Date(NA)
    cur <- out %>% filter(ags == ags_, election_date == hw, round == "hauptwahl")
    if (nrow(cur) > 0) {
      cur_key <- surname_key(cur$candidate_name)
      if (anyDuplicated(cur_key) || !setequal(cur_key, el$key)) {
        stop("ST annex: candidates of ", ags_, " ", hw, " differ from lr07dat3.csv: ",
             paste(sort(setdiff(union(cur_key, el$key), intersect(cur_key, el$key))), collapse = ", "))
      }
      who <- tibble(key = cur_key, candidate_name = cur$candidate_name,
                    candidate_party = cur$candidate_party, ags_name = cur$ags_name)
    } else {
      who <- el %>% transmute(key,
                              candidate_name = str_squish(paste0(last_name, ", ", first_name,
                                                                 if_else(is.na(title), "", paste0(", ", title)))),
                              candidate_party = coalesce(party, ""), ags_name = unit)
    }
    round_rows <- function(rnd, date, votes, eligible, voters, invalid, valid) {
      el %>%
        transmute(key, candidate_votes = as.numeric(.data[[votes]])) %>%
        filter(!is.na(candidate_votes)) %>%
        inner_join(who, by = "key") %>%
        transmute(
          candidate_name, candidate_party, candidate_votes,
          candidate_voteshare = candidate_votes / el[[valid]][1],
          ags = ags_, ags_name, state = "15", state_name = "Sachsen-Anhalt",
          election_year = as.integer(format(date, "%Y")), election_date = date,
          election_type = "Landratswahl", round = rnd,
          eligible_voters = as.numeric(el[[eligible]][1]), number_voters = as.numeric(el[[voters]][1]),
          valid_votes = as.numeric(el[[valid]][1]), invalid_votes = as.numeric(el[[invalid]][1]),
          turnout = as.numeric(el[[voters]][1]) / as.numeric(el[[eligible]][1])
        )
    }
    new_rows <- round_rows("hauptwahl", hw, "votes_hw", "eligible_hw", "voters_hw", "invalid_hw", "valid_hw")
    if (!is.na(sw)) {
      sw_rows <- round_rows("stichwahl", sw, "votes_sw", "eligible_sw", "voters_sw", "invalid_sw", "valid_sw")
      if (nrow(sw_rows) != 2) stop("ST annex: runoff of ", ags_, " ", sw, " has ", nrow(sw_rows), " candidates")
      new_rows <- bind_rows(new_rows, sw_rows)
    }
    if (nrow(cur) > 0) {
      d_valid <- new_rows$valid_votes[1] - cur$valid_votes[1]
      cat(sprintf("  ST annex %s %s: Kreis totals replace lr07dat3.csv (valid %+d)%s\n", ags_, hw, as.integer(d_valid),
                  if (!is.na(sw)) paste0(", runoff ", sw, " added") else ""))
    } else {
      cat(sprintf("  ST annex %s %s: election added%s\n", ags_, hw, if (!is.na(sw)) paste0(" with runoff ", sw) else ""))
    }
    out <- out %>%
      filter(!(ags == ags_ & election_date %in% c(hw, sw))) %>%
      bind_rows(new_rows)
  }
  out
}

parse_st <- function(raw_dir) {
  out <- list()

  # ---- ST 2015 single HTML file (Altmarkkreis Salzwedel only) ----
  html_files <- list.files(raw_dir, pattern = "^ST_2015_\\d{5}\\.html$",
                            full.names = TRUE)
  for (f in html_files) {
    sch <- str_match(basename(f), "_(\\d{5})\\.html$")[, 2]
    raw <- iconv(readLines(f, warn = FALSE), from = "ISO-8859-1", to = "UTF-8")
    pg <- read_html(paste(raw, collapse = "\n"))
    txt <- html_text(pg)
    # Date pattern "Wahl am DD.MM.YYYY"
    date_str <- str_match(txt, "Wahl\\s+am\\s+(\\d{2}\\.\\d{2}\\.\\d{4})")[, 2]
    election_date <- if (!is.na(date_str)) {
      as.Date(date_str, format = "%d.%m.%Y")
    } else NA
    # Kreis name from first table cell containing Kreis label
    kreis_name <- str_match(txt, "Altmarkkreis\\s+Salzwedel|Saalekreis|Salzlandkreis|Burgenlandkreis|Anhalt-Bitterfeld|Mansfeld-Südharz|Wittenberg|Stendal|Jerichower Land|Harz|Börde")[, 1]
    if (is.na(kreis_name)) kreis_name <- paste0("Kreis ", sch)

    # Table rows
    rows <- pg %>% html_elements("tr")
    parsed <- map_df(rows, function(tr) {
      tds <- tr %>% html_elements("td") %>% html_text(trim = TRUE)
      if (length(tds) < 3) return(tibble())
      tibble(merkmal = str_squish(tds[1]),
             zahl = parse_de_num(tds[2]),
             prozent = parse_de_num(tds[3]))
    })
    if (nrow(parsed) == 0) next

    eligible <- parsed$zahl[grepl("Wahlberechtigte", parsed$merkmal)][1]
    voters   <- parsed$zahl[grepl("W.hler", parsed$merkmal)][1]
    invalid  <- parsed$zahl[grepl("Ung.ltige", parsed$merkmal)][1]
    valid    <- parsed$zahl[grepl("G.ltige", parsed$merkmal)][1]

    # Candidate rows: have "(Party)" in merkmal, not summary
    cand_rows <- parsed %>%
      filter(grepl("\\([^)]+\\)", merkmal),
             !grepl("Wahlberechtigte|W.hler|Ung.ltig|G.ltig", merkmal))
    if (nrow(cand_rows) == 0) next

    cands <- cand_rows %>%
      transmute(
        # Strip leading " 1. " ranking prefix if present
        merkmal_clean = sub("^\\s*\\d+\\.\\s*", "", merkmal),
        sp = map(merkmal_clean, split_name_party),
        candidate_name  = map_chr(sp, "name"),
        candidate_party = map_chr(sp, "party"),
        candidate_votes = zahl,
        candidate_voteshare = prozent / 100
      ) %>% select(candidate_name, candidate_party, candidate_votes, candidate_voteshare)

    out[[length(out) + 1]] <- cands %>%
      mutate(
        ags = paste0(sch, "000"),
        ags_name = kreis_name,
        state = "15", state_name = "Sachsen-Anhalt",
        election_year = 2015,
        election_date = election_date,
        election_type = "Landratswahl",
        round = "hauptwahl",
        eligible_voters = eligible,
        number_voters = voters,
        valid_votes = valid,
        invalid_votes = invalid,
        turnout = ifelse(!is.na(eligible) & eligible > 0,
                         voters / eligible, NA_real_)
      )
  }

  # ---- Rolling current-cycle file (lr_rolling.csv, 2019 onward) ------------
  # The per-year lr{YY}dat{N}.csv scheme only ever existed for lr07 and lr14 --
  # every other year 404s -- which is why the ST Landrat series stopped at 2015
  # while the silent probe in 00_st_scrape.R reported nothing wrong. The current
  # results live in one rolling file, /wahlen/lrlr/erg/csv/lr.csv, in a
  # completely different WIDE schema: 21 metadata columns then nine 7-column
  # candidate blocks (B{k}_TITEL, _NAME, _VORNAME, _PARTABK, _GESCHL, _STI,
  # _STI_SW), carrying Hauptwahl and Stichwahl side by side.
  rolling <- file.path(raw_dir, "lr_rolling.csv")
  if (file.exists(rolling)) {
    rr <- read.csv2(rolling, fileEncoding = "ISO-8859-1", check.names = FALSE,
                    colClasses = "character", stringsAsFactors = FALSE)
    numv <- function(x) suppressWarnings(as.numeric(ifelse(trimws(x) == "", NA, x)))

    for (i in seq_len(nrow(rr))) {
      r <- rr[i, ]
      # ART == "HaOB" marks the three kreisfreie Städte (Dessau-Roßlau, Halle,
      # Magdeburg). Those are Oberbürgermeister elections and already come from
      # the StaLA mayoral source; taking them here would duplicate them into the
      # Landrat dataset.
      if (!is.na(r[["ART"]]) && grepl("OB", r[["ART"]])) next
      key <- gsub("\\D", "", r[["GNR1994"]])
      if (nchar(key) != 5) next
      ags8 <- paste0(key, "000")

      for (rnd in c("hauptwahl", "stichwahl")) {
        sw <- rnd == "stichwahl"
        datum <- as.Date(r[[if (sw) "WDATUM_SW" else "WDATUM"]], format = "%d.%m.%Y")
        if (is.na(datum)) next          # no runoff was held
        eligible <- numv(r[[if (sw) "WBER_SW"   else "WBER"]])
        voters   <- numv(r[[if (sw) "WAEHLER_SW" else "WAEHLER"]])
        invalid  <- numv(r[[if (sw) "UNGSTI_SW" else "UNGSTI"]])
        valid    <- numv(r[[if (sw) "GUESTI_SW" else "GUESTI"]])

        cands <- list()
        for (k in 1:9) {
          nm <- r[[paste0("B", k, "_NAME")]]
          if (is.null(nm) || is.na(nm) || trimws(nm) == "") next
          v <- numv(r[[paste0("B", k, "_STI", if (sw) "_SW" else "")]])
          # A candidate absent from this round has an empty vote cell; in the
          # Stichwahl that is everyone except the two who went through.
          if (is.na(v)) next
          vn <- trimws(r[[paste0("B", k, "_VORNAME")]])
          cands[[length(cands) + 1]] <- tibble(
            candidate_name = paste0(trimws(nm), if (nzchar(vn)) paste0(", ", vn) else ""),
            candidate_party = {
              p <- trimws(r[[paste0("B", k, "_PARTABK")]])
              if (nzchar(p)) p else NA_character_
            },
            candidate_votes = v
          )
        }
        if (length(cands) == 0) next

        out[[length(out) + 1]] <- bind_rows(cands) %>%
          mutate(
            ags = ags8, ags_name = trimws(r[["GNAME"]]),
            state = "15", state_name = "Sachsen-Anhalt",
            election_year = as.integer(format(datum, "%Y")),
            election_date = datum,
            election_type = "Landratswahl",
            round = rnd,
            eligible_voters = eligible,
            number_voters = voters,
            valid_votes = valid,
            invalid_votes = invalid,
            # Scalar conditions: see the note in the block above on why these
            # are if/else and not ifelse().
            turnout = if (!is.na(eligible) && eligible > 0) voters / eligible else NA_real_,
            candidate_voteshare = if (!is.na(valid) && valid > 0) {
              candidate_votes / valid
            } else NA_real_
          )
      }
    }
  }

  # ---- CSV downloads (2007, 2014) ----
  # lr_rolling.csv is excluded: it is a different schema entirely and the
  # positional triplet reader below would silently misread it.
  files <- setdiff(
    list.files(raw_dir, pattern = "\\.csv$", full.names = TRUE),
    file.path(raw_dir, "lr_rolling.csv")
  )
  if (length(files) == 0) return(if (length(out) == 0) NULL else bind_rows(out))

  # Helper: aggregate Gemeinde rows to a single Kreis-level row.
  # ST 2007 lr07dat3.csv contains ONLY 8-digit Gemeinde codes (no 5-digit
  # Kreis summary), so we sum up vote counts per (state+kreis) prefix.
  aggregate_st_gemeinden <- function(df, year_full, round) {
    rows_out <- list()
    # Detect schema: 2007 = ERGART;DATUM;3 LEER;NR(8 digit);NAME;A;B;C;D;triplets
    # 2014 = ERGART;DATUM;3 LEER;Satzart;NR;NAME;A;B;C;D;triplets
    has_satzart <- TRUE
    if (nrow(df) > 0) {
      first_col6 <- as.character(df[[6]][1])
      if (!is.na(first_col6) && grepl("^[0-9]{6,}$", first_col6)) {
        has_satzart <- FALSE  # 2007 schema
      }
    }
    nr_col <- if (has_satzart) 7 else 6
    name_col <- if (has_satzart) 8 else 7
    a_col <- if (has_satzart) 9 else 8
    triplet_start <- if (has_satzart) 13 else 12

    schl_all <- as.character(df[[nr_col]])
    # Group by 5-digit Kreis prefix (Sachsen-Anhalt = "15xxx")
    df$kreis5 <- str_pad(substr(schl_all, 1, 5), 5, "left", "0")
    valid_rows <- which(grepl("^15[0-9]{3}$", df$kreis5) &
                          nchar(schl_all) == 8)
    if (length(valid_rows) == 0) return(NULL)

    # Skip rows in kreisfreie Städte (15001 Dessau-Roßlau, 15002 Halle, 15003 Magdeburg)
    df_lk <- df[valid_rows, ]
    df_lk <- df_lk[!df_lk$kreis5 %in% c("15001", "15002", "15003"), ]
    if (nrow(df_lk) == 0) return(NULL)

    # For each Kreis: aggregate. Count only the source fields, not the kreis5
    # helper column added above.
    n_cols <- ncol(df) - 1L
    candidate_col_pairs <- list()
    for (k in seq_len((n_cols - triplet_start + 1) %/% 3)) {
      n_idx <- triplet_start + (k - 1) * 3 + 1
      d_idx <- triplet_start + (k - 1) * 3 + 2
      if (d_idx > n_cols) break
      candidate_col_pairs[[k]] <- list(name_idx = n_idx, votes_idx = d_idx)
    }

    for (kreis5 in unique(df_lk$kreis5)) {
      sub <- df_lk[df_lk$kreis5 == kreis5, ]

      # Sum eligible/voters/invalid/valid
      eligible <- sum(suppressWarnings(as.numeric(sub[[a_col]])), na.rm = TRUE)
      voters   <- sum(suppressWarnings(as.numeric(sub[[a_col + 1]])), na.rm = TRUE)
      invalid  <- sum(suppressWarnings(as.numeric(sub[[a_col + 2]])), na.rm = TRUE)
      valid    <- sum(suppressWarnings(as.numeric(sub[[a_col + 3]])), na.rm = TRUE)
      datum <- as.Date(as.character(sub[[2]][1]), format = "%d.%m.%Y")

      # Aggregate candidate votes. The N0k column in each Gemeinde row should
      # be the SAME candidate (the Kreis-wide candidates listed in identical
      # order). Use the first non-NA name from any row in this Kreis.
      cand_list <- list()
      for (cp in candidate_col_pairs) {
        names_in_kreis <- as.character(sub[[cp$name_idx]])
        names_clean <- names_in_kreis[!is.na(names_in_kreis) & names_in_kreis != ""]
        if (length(names_clean) == 0) next
        nm <- names_clean[1]
        votes <- sum(suppressWarnings(as.numeric(sub[[cp$votes_idx]])),
                     na.rm = TRUE)
        if (votes <= 0) next
        sp <- split_name_party(nm)
        cand_list[[length(cand_list) + 1]] <- tibble(
          candidate_name = sp$name,
          candidate_party = sp$party,
          candidate_votes = votes,
          candidate_voteshare = if (valid > 0) votes / valid else NA_real_
        )
      }
      if (length(cand_list) == 0) next

      cand_df <- bind_rows(cand_list) %>%
        mutate(
          ags = paste0(kreis5, "000"),
          ags_name = paste0("Landkreis ", kreis5),
          state = "15", state_name = "Sachsen-Anhalt",
          election_year = year_full,
          election_date = datum,
          election_type = "Landratswahl",
          round = round,
          eligible_voters = eligible,
          number_voters = voters,
          valid_votes = valid,
          invalid_votes = invalid,
          turnout = if (eligible > 0) voters / eligible else NA_real_
        )
      rows_out[[length(rows_out) + 1]] <- cand_df
    }
    if (length(rows_out) == 0) return(NULL)
    bind_rows(rows_out)
  }
  for (f in files) {
    yy <- str_match(basename(f), "lr(\\d{2})dat(\\d)\\.csv")[, 2:3]
    if (any(is.na(yy))) next
    year_full <- as.integer(yy[1]) + 2000L
    dat_n <- as.integer(yy[2])
    round <- if (dat_n %in% c(1L, 2L)) "stichwahl" else "hauptwahl"
    # Only Kreis-level files (dat3 for HW, dat1 for SW)
    if (!dat_n %in% c(1L, 3L)) next

    # Read CSV without headers, using positional column indexing.
    # 2007 schema: 1=ERGART, 2=DATUM, 3-5=LEER, 6=NR (8 digit), 7=NAME, 8-11=A/B/C/D, then triplets
    # 2014+ schema: 1=ERGART, 2=DATUM, 3-5=LEER, 6=Satzart, 7=Schlüsselnummer, 8=NAME, 9-12=A/B/C/D, then triplets
    raw <- iconv(readLines(f, warn = FALSE), from = "ISO-8859-1", to = "UTF-8")
    if (length(raw) < 2) next
    # Size the table from the longest line. read.csv2() counts the fields of
    # the first five lines only and wraps every longer line onto a new row.
    # lr07dat3.csv lists 4 to 11 candidates per Kreis and its first lines hold
    # at most 8, so the Burgenlandkreis rows lost candidates 9-11 -- among them
    # Harri Reiche, elected with 51.2 % -- and the 13.8 % runner-up was seated
    # (data audit 2026-10-12).
    n_fields <- max(count.fields(textConnection(raw[-1]), sep = ";",
                                 quote = "\"", comment.char = ""), na.rm = TRUE)
    df <- read.csv2(text = raw[-1], stringsAsFactors = FALSE,
                    header = FALSE, check.names = FALSE, fill = TRUE,
                    col.names = paste0("V", seq_len(n_fields)))

    # Detect schema by checking column 6: if it's all numeric/NA → 2007 schema.
    # In 2014+ schema, col 6 has letters ("KRS", "GEM", "AS", etc.).
    col6_vals <- na.omit(unique(df[[6]]))
    is_2007 <- !any(grepl("[A-Za-z]", as.character(col6_vals)))

    if (is_2007) {
      # Aggregate Gemeinde rows to Kreis level
      kreis_df <- aggregate_st_gemeinden(df, year_full, round)
      if (!is.null(kreis_df)) out[[length(out) + 1]] <- kreis_df
      next  # skip the rest of the loop body for 2007
    }

    for (i in seq_len(nrow(df))) {
      r <- df[i, ]
      satzart <- as.character(r[[6]])
      if (is.na(satzart) || satzart != "KRS") next  # only Kreis-level rows
      raw_key <- as.character(r[[7]])
      if (is.na(raw_key) || raw_key == "") next
      schluessel <- str_pad(raw_key, width = 5, side = "left", pad = "0")
      if (!grepl("^[0-9]+$", schluessel) || nchar(schluessel) != 5) next

      kreis_name <- as.character(r[[8]])
      # Skip ST kreisfreie Städte (these are OB elections, not Landrat).
      # ST has 3: 15001 Dessau-Roßlau, 15002 Halle, 15003 Magdeburg.
      # Detect via name prefix or known AGS prefix.
      if (grepl("Kreisfreie|Krfr\\.|Landeshauptstadt|, Stadt$",
                kreis_name, ignore.case = TRUE)) next
      if (schluessel %in% c("15001", "15002", "15003")) next

      ags8 <- paste0(schluessel, "000")
      datum <- as.Date(as.character(r[[2]]), format = "%d.%m.%Y")
      eligible <- as.numeric(r[[9]])
      voters   <- as.numeric(r[[10]])
      invalid  <- as.numeric(r[[11]])
      valid    <- as.numeric(r[[12]])

      candidates <- list()
      n_cols <- ncol(df)
      # candidate triplets start at col 13: L01, N01, D01 → cols 13,14,15
      max_k <- min(11L, (n_cols - 12L) %/% 3L)
      for (k in seq_len(max_k)) {
        n_col_idx <- 13L + (k - 1L) * 3L + 1L  # 14, 17, 20, ...
        d_col_idx <- 13L + (k - 1L) * 3L + 2L  # 15, 18, 21, ...
        if (d_col_idx > n_cols) break
        nm_raw <- as.character(r[[n_col_idx]])
        if (is.na(nm_raw) || nm_raw == "") next
        sp <- split_name_party(nm_raw)
        candidates[[length(candidates) + 1]] <- tibble(
          candidate_name = sp$name,
          candidate_party = sp$party,
          candidate_votes = as.numeric(r[[d_col_idx]])
        )
      }
      if (length(candidates) == 0) next
      cand_df <- bind_rows(candidates) %>% filter(!is.na(candidate_votes))

      out[[length(out) + 1]] <- cand_df %>%
        mutate(
          ags = ags8, ags_name = kreis_name,
          state = "15", state_name = "Sachsen-Anhalt",
          election_year = year_full,
          election_date = datum,
          election_type = "Landratswahl",
          round = round,
          eligible_voters = eligible,
          number_voters = voters,
          valid_votes = valid,
          invalid_votes = invalid,
          # NB: `eligible` / `valid` are length-1 scalars, so ifelse() would
          # return a length-1 result and mutate() would RECYCLE the first
          # candidate's value onto every candidate in the election. Use a
          # scalar if/else on the scalar condition instead.
          turnout = if (!is.na(eligible) && eligible > 0) {
            voters / eligible
          } else NA_real_,
          candidate_voteshare = if (!is.na(valid) && valid > 0) {
            candidate_votes / valid
          } else NA_real_
        )
    }
  }
  if (length(out) == 0) return(NULL)
  st_all <- bind_rows(out)

  # lr07dat3.csv carries only Gemeinde rows, so the Kreis name has to be
  # synthesised and came out as the placeholder "Landkreis 15082". Fill in the
  # real names from the register so the 2007 rows are usable and match the way
  # the same Kreis is named in every other year.
  st_kreis_names <- c(
    "15081000" = "Altmarkkreis Salzwedel",
    "15082000" = "Landkreis Anhalt-Bitterfeld",
    "15083000" = "Landkreis Börde",
    "15084000" = "Burgenlandkreis",
    "15085000" = "Landkreis Harz",
    "15086000" = "Landkreis Jerichower Land",
    "15087000" = "Landkreis Mansfeld-Südharz",
    "15088000" = "Saalekreis",
    "15089000" = "Salzlandkreis",
    "15090000" = "Landkreis Stendal",
    "15091000" = "Landkreis Wittenberg"
  )
  placeholder <- grepl("^Landkreis 1[0-9]{4}$", st_all$ags_name)
  if (any(placeholder)) {
    fixed <- unname(st_kreis_names[st_all$ags[placeholder]])
    if (anyNA(fixed)) {
      stop("ST: no register name for ",
           paste(unique(st_all$ags[placeholder][is.na(fixed)]), collapse = ", "))
    }
    st_all$ags_name[placeholder] <- fixed
  }

  st_all <- st_b702_annex(st_all)

  # Every round's candidate votes must add up to its valid votes. A dropped
  # candidate column passes every other check (see the read.csv2() note above).
  off <- st_all %>%
    group_by(ags, election_date, round) %>%
    summarise(cand = sum(candidate_votes), valid = first(valid_votes), .groups = "drop") %>%
    filter(is.na(cand) | is.na(valid) | cand != valid)
  if (nrow(off) > 0) {
    stop("ST Landrat: candidate votes do not add up to the valid votes in ",
         paste(off$ags, off$election_date, off$round, off$cand, off$valid, collapse = "; "))
  }
  st_all
}

`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.data.frame(a) || is.list(a)) return(a)  # don't NA-check
  if (length(a) == 0) return(b)
  if (length(a) == 1 && is.na(a)) return(b)
  a
}

# ============================================================================
# Brandenburg parser (HTML pages from wahlen.brandenburg.de)
# ============================================================================
parse_bb <- function(raw_dir) {
  files <- list.files(raw_dir, pattern = "^BB_ergebnis.*\\.html$",
                       full.names = TRUE)
  if (length(files) == 0) return(NULL)

  bb_kreis_lookup <- tribble(
    ~slug,                         ~ags,        ~name,
    "barnim",                     "12060000",   "Landkreis Barnim",
    "dahme-spreewald",            "12061000",   "Landkreis Dahme-Spreewald",
    "elbe-elster",                "12062000",   "Landkreis Elbe-Elster",
    "havelland",                  "12063000",   "Landkreis Havelland",
    "maerkisch-oderland",         "12064000",   "Landkreis Märkisch-Oderland",
    "oberhavel",                  "12065000",   "Landkreis Oberhavel",
    "oberspreewald-lausitz",      "12066000",   "Landkreis Oberspreewald-Lausitz",
    "oder-spree",                 "12067000",   "Landkreis Oder-Spree",
    "ostprignitz-ruppin",         "12068000",   "Landkreis Ostprignitz-Ruppin",
    "potsdam-mittelmark",         "12069000",   "Landkreis Potsdam-Mittelmark",
    "prignitz",                   "12070000",   "Landkreis Prignitz",
    "spree-neisse",               "12071000",   "Landkreis Spree-Neiße",
    "teltow-flaeming",            "12072000",   "Landkreis Teltow-Fläming",
    "uckermark",                  "12073000",   "Landkreis Uckermark"
  )

  out <- list()
  for (f in files) {
    fname <- basename(f)
    is_sw <- grepl("stichwahl", fname)
    # 00_bb_scrape.R saves a later cycle of the same page as <slug>_<date>.html and
    # a re-published version of the same election as <slug>_<date>_r<retrieved>.html
    fm <- str_match(fname, paste0("ergebnis-(?:landratswahl|stichwahl-landrat(?:-in)?)-([a-z-]+)",
                                  "(?:_(\\d{4}-\\d{2}-\\d{2})(?:_r(\\d{4}-\\d{2}-\\d{2}))?)?\\.html"))
    slug <- fm[, 2]
    info <- bb_kreis_lookup %>% filter(slug == !!slug)
    if (nrow(info) == 0) {
      warning(sprintf("parse_bb: %s is not a known Kreis slug; skipped", fname), call. = FALSE)
      next
    }
    # Later downloads outrank earlier ones: undated < dated < re-published
    version <- if (!is.na(fm[, 4])) paste0("2_", fm[, 4]) else if (!is.na(fm[, 3])) "1" else "0"

    pg <- read_html(f)

    # Election date from the page HEADING ("Endgültiges Ergebnis der Landratswahl
    # am 7. Juni 2026", "... der Stichwahl zum Landrat am25. Januar 2026",
    # "... des Landratesam 20. Februar 2022"), not from the first date anywhere on
    # the page -- that also matches navigation or announcement text. Same rule as
    # heading_date() in 00_bb_scrape.R. The 2010 Uckermark page is headed
    # "Endgültige Ergebnisse der Landratswahl im Landkreis Uckermark am 28.
    # Februar 2010", hence the optional plural.
    txt <- html_text(pg)
    months <- c("Januar"=1,"Februar"=2,"März"=3,"April"=4,"Mai"=5,"Juni"=6,
                "Juli"=7,"August"=8,"September"=9,"Oktober"=10,"November"=11,"Dezember"=12)
    date_match <- str_match(txt, paste0(
      "Ergebnis(?:se)? der\\s*(?:Landratswahl|Stichwahl)[^0-9]{0,40}?am\\s*(\\d{1,2})\\.\\s*(",
      paste(names(months), collapse = "|"), ")\\s*(\\d{4})"))
    if (is.na(date_match[1, 1])) {
      warning(sprintf("parse_bb: %s has no dated result heading; skipped", fname), call. = FALSE)
      next
    }
    election_date <- as.Date(sprintf("%s-%02d-%02d",
                                      date_match[, 4],
                                      months[date_match[, 3]],
                                      as.integer(date_match[, 2])))

    # SOURCE TYPO, pinned. The LWL page of the Elbe-Elster Hauptwahl is headed
    # "Endültiges Ergebnis der Landratswahl am 15. Januar 2026" -- a Thursday. The
    # election was held on Sunday 15 February 2026: the Landeswahlleiter's own
    # results portal files it under wahlergebnisse.brandenburg.de/62/0/20260215/,
    # and the same page announces the Stichwahl for 1 March 2026, two weeks later
    # as for every BB runoff. Keyed on the broken heading, so the override stops
    # applying (and the date comes from the page) once the source is corrected.
    if (slug == "elbe-elster" && !is_sw &&
        grepl("Landratswahl am\\s+15\\.\\s*Januar\\s+2026", txt)) {
      election_date <- as.Date("2026-02-15")
    }

    # Extract the result table: the one bb-table-stripes table of the current
    # portal (2018-). The Landeswahlleiter's earlier site (sixcms, 2010-2016,
    # kept in the Wayback Machine) prints the same Merkmal/Anzahl/Prozent table
    # without that class, so fall back to the table holding "Wahlberechtigte".
    tbl <- pg %>% html_element("table.bb-table-stripes")
    if (is.na(tbl)) {
      has_wb <- pg %>% html_elements("table") %>%
        keep(~ any(grepl("^\\s*Wahlberechtigte", html_text(html_elements(.x, "td")))))
      if (length(has_wb) > 0) tbl <- has_wb[[1]]
    }
    if (is.na(tbl)) stop(sprintf("parse_bb: %s has a dated heading but no result table", fname))

    # The portal served the tables without their Prozent column for a while
    # (captures of 2022-2025), so a row needs only Merkmal + Anzahl. Dropping
    # 2-cell rows used to discard such a page silently.
    rows_full <- tbl %>% html_elements("tr")
    parsed <- map_df(rows_full, function(tr) {
      tds <- tr %>% html_elements("td") %>% html_text(trim = TRUE)
      if (length(tds) < 2) return(tibble())
      tibble(merkmal = tds[1], anzahl = tds[2], prozent = if (length(tds) >= 3) tds[3] else NA_character_)
    })

    if (nrow(parsed) == 0) stop(sprintf("parse_bb: %s: result table has no rows", fname))

    # Labels anchored at the start: "Stimmenzahl, die 15 % der Wahlberechtigten
    # umfasst" must not be read as the electorate.
    eligible <- parse_de_num(parsed$anzahl[grepl("^Wahlberechtigte", parsed$merkmal)])[1]
    # Hauptwahl pages say "Wähler/Wahlbeteiligung", Stichwahl pages "Wählende"
    voters_raw <- parse_de_num(parsed$anzahl[grepl("^W.hler|^W.hlende", parsed$merkmal)])[1]
    invalid    <- parse_de_num(parsed$anzahl[grepl("^Ung.ltige", parsed$merkmal)])[1]
    valid      <- parse_de_num(parsed$anzahl[grepl("^G.ltige", parsed$merkmal)])[1]
    # Every BB page states all four; a label the anchors above miss (e.g. the
    # portal copy of Potsdam-Mittelmark 25.09.2016 prints its "Ungültige
    # Stimmen" row with an empty label) must not become a silent NA.
    if (anyNA(c(eligible, voters_raw, invalid, valid))) {
      stop(sprintf("parse_bb: %s: eligible/voters/invalid/valid = %s", fname,
                   paste(c(eligible, voters_raw, invalid, valid), collapse = "/")))
    }

    # Candidate rows: have a "(party)" suffix in merkmal. The footer lines
    # "Gewählt: Name (Partei)" and "Stichwahl: A (Partei), B (Partei)" carry one
    # too and were published as 10 extra, vote-less candidates until September
    # 2026. The 2010-2016 pages also write "gewählt: ..." and "Stichwahl am
    # 06.10.2013: ...", hence case-insensitive and anything up to the colon.
    cand_rows <- parsed %>%
      filter(grepl("\\(", merkmal),
             !grepl("^(Wahlberechtigte|W.hler|W.hlende|Ung.ltig|G.ltig|Stimmenzahl)", merkmal),
             !grepl("^(Gew.hlt|Stichwahl)\\b[^:]*:", merkmal, ignore.case = TRUE, perl = TRUE))
    if (nrow(cand_rows) == 0) stop(sprintf("parse_bb: %s: no candidate rows", fname))

    cands <- cand_rows %>%
      transmute(
        sp = map(merkmal, split_name_party),
        candidate_name  = map_chr(sp, "name"),
        candidate_party = map_chr(sp, "party"),
        candidate_votes = parse_de_num(anzahl),
        # Always votes / Gültige, never the printed percentage: it is rounded to
        # one decimal (Havelland 2016: 10.6 for 0.1045) and on some pages is a
        # share of the VOTERS, not the valid votes (Oberspreewald-Lausitz 2026
        # Hauptwahl prints 43.2 / 48.4 for 0.4356 / 0.4881). Same rule as the
        # mayoral BB parser. valid is checked against the vote sum just below.
        candidate_voteshare = if (!is.na(valid) && valid > 0) candidate_votes / valid
                              else NA_real_
      ) %>% select(-sp) %>%
      # "EWV" is the LWL's own abbreviation on the Uckermark Hauptwahl page of
      # 28.02.2010; its runoff page and every later page write the Wahlvorschlag
      # out as "Einzelwahlvorschlag".
      mutate(candidate_party = if_else(candidate_party == "EWV", "Einzelwahlvorschlag",
                                       candidate_party))
    # Every page reconciles today; a candidate row lost to a label filter or a
    # footer read as a candidate would break this, so stop rather than publish it.
    if (is.na(valid) || sum(cands$candidate_votes) != valid) {
      stop(sprintf("parse_bb: %s: candidate votes sum to %s, Gültige Stimmen = %s",
                   fname, sum(cands$candidate_votes), valid))
    }

    out[[length(out) + 1]] <- cands %>%
      mutate(
        ags = info$ags,
        ags_name = info$name,
        state = "12", state_name = "Brandenburg",
        election_year = year(election_date),
        election_date = election_date,
        election_type = "Landratswahl",
        round = if (is_sw) "stichwahl" else "hauptwahl",
        eligible_voters = eligible,
        number_voters = voters_raw,
        valid_votes = valid,
        invalid_votes = invalid,
        turnout = ifelse(!is.na(eligible) & eligible > 0, voters_raw / eligible, NA_real_),
        .source_file = fname,
        .version = version
      )
  }
  if (length(out) == 0) return(NULL)
  res <- bind_rows(out)

  # One version per election. Two files resolve to the same (Kreis, round, date)
  # when the portal re-publishes a page (saved with _r<date>) or corrects a date
  # in its heading -- e.g. once the Elbe-Elster typo is fixed, the corrected page
  # is saved as a "new" cycle dated 2026-02-15 next to the pinned original.
  # Binding both would list every candidate twice; keep the newest download.
  newest <- res %>%
    distinct(ags, round, election_date, .source_file, .version) %>%
    group_by(ags, round, election_date) %>%
    arrange(desc(.version), .by_group = TRUE) %>%
    mutate(keep_version = row_number() == 1) %>%
    ungroup()
  dropped <- newest %>% filter(!keep_version)
  if (nrow(dropped) > 0) {
    cat("  parse_bb: superseded by a newer download of the same election:",
        paste(dropped$.source_file, collapse = ", "), "\n")
  }
  res <- res %>%
    semi_join(newest %>% filter(keep_version), by = c("ags", "round", "election_date", ".source_file")) %>%
    select(-.source_file, -.version)
  dup <- res %>% count(ags, round, election_date, candidate_name) %>% filter(n > 1)
  if (nrow(dup) > 0) stop("parse_bb: duplicate candidate rows: ",
                          paste(unique(paste(dup$ags, dup$election_date, dup$round)), collapse = ", "))
  res
}

# ============================================================================
# Sachsen parser (mixed: 2002 XLS, 2008 HTML, 2020/2022/2025 XLSX)
# ============================================================================
parse_sn <- function(raw_dir) {
  out <- list()

  # ---- 2008 + 2015 HTML pages (same wahlarchiv layout) ----
  html_files <- list.files(raw_dir,
                            pattern = "^LR_(2008|2015)_LR\\d{2}[12].*\\.html$",
                            full.names = TRUE)
  for (f in html_files) {
    fname <- basename(f)
    yr <- as.integer(str_match(fname, "LR_(\\d{4})_")[, 2])
    bzid <- str_match(fname, sprintf("LR%02d([12])", yr %% 100))[, 2]
    ort  <- str_match(fname, "_(\\d{5})\\.html$")[, 2]
    if (is.na(ort) || is.na(bzid)) next
    is_sw <- bzid == "2"

    pg <- read_html(f)
    txt <- html_text(pg)

    # Title contains Kreis name e.g. "...Landratswahl im Erzgebirgskreis"
    kreis_name <- str_squish(html_text(html_element(pg, "h2")))
    kreis_name <- str_match(kreis_name, "im\\s+(.+)$")[, 2] %||% "Unknown"

    # Date from H3 e.g. "Vorläufiges Ergebnis der Wahl am 08. Juni"
    h3 <- str_squish(html_text(html_element(pg, "h3")))
    date_match <- str_match(h3, "(\\d{1,2})\\.\\s*(\\w+)")
    months_de <- c("Januar"=1,"Februar"=2,"März"=3,"April"=4,"Mai"=5,"Juni"=6,
                   "Juli"=7,"August"=8,"September"=9,"Oktober"=10,"November"=11,"Dezember"=12)
    if (!is.na(date_match[1, 1]) && date_match[1, 3] %in% names(months_de)) {
      m <- months_de[date_match[1, 3]]
      d <- as.integer(date_match[1, 2])
      election_date <- as.Date(sprintf("%d-%02d-%02d", yr, m, d))
    } else {
      # Sensible defaults: 2008 HW = 2008-06-08, 2015 HW = 2015-06-07
      election_date <- as.Date(sprintf("%d-06-%02d", yr, if (yr == 2008) 8 else 7))
    }

    rows <- pg %>% html_elements("table tr")
    parsed <- map_df(rows, function(tr) {
      tds <- tr %>% html_elements("td") %>% html_text(trim = TRUE)
      if (length(tds) < 3) return(tibble())
      tibble(merkmal = str_squish(tds[1]),
             anzahl = parse_de_num(tds[2]),
             prozent = parse_de_num(tds[3]))
    })
    if (nrow(parsed) == 0) next

    # Locate the "Gewählter Landrat:" / "Gewählte Landrätin:" footer row.
    # Everything from there down is the duplicated winner row + Amtsvorgänger
    # block — exclude it.
    cutoff <- which(grepl("Gew.hlter? Landr|Gewählte Landrätin",
                          parsed$merkmal))
    if (length(cutoff) > 0) {
      parsed <- parsed[seq_len(cutoff[1] - 1), ]
    }

    # Use case-SENSITIVE matching for "Gültige Stimmen" — case-insensitive
    # would also match "Ungültige Stimmen" (lowercase "gültige" inside).
    eligible <- parsed$anzahl[grepl("Wahlberechtigte", parsed$merkmal, ignore.case = TRUE)][1]
    voters   <- parsed$anzahl[grepl("W.hler$", parsed$merkmal, ignore.case = TRUE)][1]
    invalid  <- parsed$anzahl[grepl("^Ung.ltige", parsed$merkmal, ignore.case = TRUE)][1]
    valid    <- parsed$anzahl[grepl("^G.ltige Stimmen$", parsed$merkmal, ignore.case = FALSE)][1]

    cands <- parsed %>%
      filter(grepl("\\([^)]+\\)$|^[A-ZÄÖÜ][a-zäöüß]+,", merkmal),
             !grepl("Wahlberechtigte|W.hler|Ung.ltig|^G.ltig|davon|Bewerber|^\\s*$",
                    merkmal, ignore.case = TRUE),
             !is.na(anzahl))

    if (nrow(cands) == 0) next

    cand_df <- cands %>%
      transmute(
        sp = map(merkmal, split_name_party),
        candidate_name  = map_chr(sp, "name"),
        candidate_party = map_chr(sp, "party"),
        candidate_votes = anzahl,
        candidate_voteshare = prozent / 100
      ) %>% select(-sp) %>%
      # Defensive dedup in case footer row slipped through
      distinct(candidate_name, .keep_all = TRUE)

    ags8 <- paste0(ort, "000")  # Sachsen 5-digit + 000
    out[[length(out) + 1]] <- cand_df %>%
      mutate(
        ags = ags8, ags_name = kreis_name,
        state = "14", state_name = "Sachsen",
        election_year = yr,
        election_date = election_date,
        election_type = "Landratswahl",
        round = if (is_sw) "stichwahl" else "hauptwahl",
        eligible_voters = eligible,
        number_voters = voters,
        valid_votes = valid,
        invalid_votes = invalid,
        turnout = ifelse(!is.na(eligible) & eligible > 0, voters / eligible, NA_real_)
      )
  }

  # ---- 2002 single XLS — winner-only (3 Landkreise) ----
  # Source has just 5 cols: Landkreis | Gewählt am (Excel serial) | Gewählter
  # Landrat | Wahlvorschlag | Gültige Stimmen %. We add winner-only rows
  # (no full candidate roster available from this file).
  f02 <- file.path(raw_dir, "LR_2002_gewaehlte_landraete.xls")
  if (file.exists(f02)) {
    d <- suppressMessages(read_excel(f02, sheet = 1, col_names = FALSE))
    # Map Sachsen Landkreis name → 5-digit Schlüssel (2002-era boundaries)
    sn_2002_lookup <- c(
      "Kamenz"        = "14292",
      "Meißen"        = "14280",
      "Vogtlandkreis" = "14178"
    )
    for (i in 5:nrow(d)) {
      kreis <- as.character(d[[1]][i])
      if (is.na(kreis) || !kreis %in% names(sn_2002_lookup)) next
      schluessel <- sn_2002_lookup[[kreis]]
      ags8 <- paste0(schluessel, "000")
      date_serial <- suppressWarnings(as.numeric(d[[2]][i]))
      election_date <- if (!is.na(date_serial)) {
        as.Date(date_serial, origin = "1899-12-30")
      } else NA
      winner <- as.character(d[[3]][i])
      party <- as.character(d[[4]][i])
      pct <- suppressWarnings(as.numeric(d[[5]][i]))
      out[[length(out) + 1]] <- tibble(
        candidate_name = winner,
        candidate_party = party,
        candidate_votes = NA_real_,  # not provided
        candidate_voteshare = pct / 100,
        ags = ags8, ags_name = paste0("Landkreis ", kreis),
        state = "14", state_name = "Sachsen",
        election_year = 2002,
        election_date = election_date,
        election_type = "Landratswahl",
        round = "hauptwahl",
        eligible_voters = NA_real_,
        number_voters = NA_real_,
        valid_votes = NA_real_,
        invalid_votes = NA_real_,
        turnout = NA_real_
      )
    }
  }

  # ---- 2022 Excel: aggregate Gemeinde rows to Kreis level ----
  # Each Kreis has its own sheet (e.g. "14521" = Erzgebirgskreis). The first
  # data row of each sheet is a Gemeinde, not a Kreis summary, so we aggregate.
  f22 <- file.path(raw_dir, "LR_2022_ergebnisse_endgueltig.xlsx")
  if (file.exists(f22)) {
    sheets_22 <- excel_sheets(f22)
    kreis_sheets <- sheets_22[grepl("^14[0-9]{3}$", sheets_22)]
    for (sh in kreis_sheets) {
      d <- suppressMessages(read_excel(f22, sheet = sh, col_names = FALSE))
      if (nrow(d) < 7) next

      # Title in row 2: "Endgültige Ergebnisse der Landratswahl ([2. Wahlgang])
      # am [date] in den Gemeinden des [KreisName] ([code])"
      title <- as.character(d[[1]][2])
      is_sw <- grepl("2. Wahlgang", title)
      date_match <- str_match(title,
        "(\\d{1,2}\\.\\s*\\w+\\s+\\d{4})")[, 2]
      months_de <- c("Januar"=1,"Februar"=2,"März"=3,"April"=4,"Mai"=5,"Juni"=6,
                     "Juli"=7,"August"=8,"September"=9,"Oktober"=10,
                     "November"=11,"Dezember"=12)
      election_date <- NA
      if (!is.na(date_match)) {
        parts <- str_match(date_match, "(\\d{1,2})\\.\\s*(\\w+)\\s+(\\d{4})")[1, ]
        if (parts[3] %in% names(months_de)) {
          election_date <- as.Date(sprintf("%s-%02d-%02d",
                                            parts[4],
                                            months_de[parts[3]],
                                            as.integer(parts[2])))
        }
      }
      kreis_name <- str_match(title, "des\\s+(.+?)\\s*\\(")[, 2]
      ags8 <- paste0(sh, "000")

      # Header rows 4-6: row 4 = parties, row 5 = candidate names,
      # row 6 = "absolut/in %" sub-headers. Cols 7+ are A1-A3, 7=Wahlb, 8=Wähler,
      # 12=ungültige, 14=gültige, then candidate triplets at 16, 18, 20, ...
      hdr_party <- as.character(d[4, ])
      hdr_name  <- as.character(d[5, ])
      hdr_kind  <- as.character(d[6, ])

      # Find candidate columns: where hdr_kind == "absolut" (German) and
      # the column has a name in row 5
      cand_col_idx <- which(grepl("absolut", hdr_kind, ignore.case = TRUE) &
                              !is.na(hdr_name))
      if (length(cand_col_idx) == 0) next

      # Aggregate Gemeinde rows (data rows start at row 7)
      data_rows <- d[7:nrow(d), ]
      eligible <- sum(suppressWarnings(as.numeric(data_rows[[7]])), na.rm = TRUE)
      voters   <- sum(suppressWarnings(as.numeric(data_rows[[8]])), na.rm = TRUE)
      invalid  <- sum(suppressWarnings(as.numeric(data_rows[[12]])), na.rm = TRUE)
      valid    <- sum(suppressWarnings(as.numeric(data_rows[[14]])), na.rm = TRUE)
      if (valid == 0 || nrow(data_rows) == 0) next

      candidates <- list()
      for (col_idx in cand_col_idx) {
        nm <- hdr_name[col_idx]
        pty <- hdr_party[col_idx]
        votes <- sum(suppressWarnings(as.numeric(data_rows[[col_idx]])),
                     na.rm = TRUE)
        if (votes <= 0) next
        candidates[[length(candidates) + 1]] <- tibble(
          candidate_name = str_squish(nm),
          candidate_party = str_squish(pty),
          candidate_votes = votes,
          candidate_voteshare = votes / valid
        )
      }
      if (length(candidates) == 0) next
      cand_df <- bind_rows(candidates) %>%
        mutate(
          ags = ags8, ags_name = kreis_name,
          state = "14", state_name = "Sachsen",
          election_year = 2022,
          election_date = election_date,
          election_type = "Landratswahl",
          round = if (is_sw) "stichwahl" else "hauptwahl",
          eligible_voters = eligible,
          number_voters = voters,
          valid_votes = valid,
          invalid_votes = invalid,
          turnout = ifelse(eligible > 0, voters / eligible, NA_real_)
        )
      out[[length(out) + 1]] <- cand_df
    }
  }

  # ---- 2020 Meißen + 2025 Mittelsachsen: single-Kreis Excel files ----
  # These have a Kreis-summary row in row 6 of sheet 1.
  for (single_file in c("LR_2020_LK_Meissen.xlsx", "LR_2025_LK_Mittelsachsen.xlsx")) {
    f <- file.path(raw_dir, single_file)
    if (!file.exists(f)) next

    d <- suppressMessages(read_excel(f, sheet = 1, col_names = FALSE))
    if (nrow(d) < 7) next

    title <- as.character(d[[1]][1])
    if (!grepl("Landratswahl", title, ignore.case = TRUE)) next
    date_match <- str_match(title,
      "(\\d{1,2})\\.\\s*(Januar|Februar|März|April|Mai|Juni|Juli|August|September|Oktober|November|Dezember)\\s+(\\d{4})")
    if (any(is.na(date_match))) next
    months_de <- c("Januar"=1,"Februar"=2,"März"=3,"April"=4,"Mai"=5,"Juni"=6,
                   "Juli"=7,"August"=8,"September"=9,"Oktober"=10,
                   "November"=11,"Dezember"=12)
    election_date <- as.Date(sprintf("%s-%02d-%02d",
                                      date_match[1, 4],
                                      months_de[date_match[1, 3]],
                                      as.integer(date_match[1, 2])))
    yr <- as.integer(date_match[1, 4])

    # Find rows: header rows 3-5, then data in row 6+
    # The Kreis-summary row is the one whose Schlüssel is 5-digit (not 8)
    sch_col <- as.character(d[[1]])
    kreis_row_idx <- which(grepl("^14[0-9]{3}$", sch_col))[1]
    if (is.na(kreis_row_idx)) next
    kreis_row <- d[kreis_row_idx, ]
    schluessel <- as.character(kreis_row[[1]])
    ags8 <- paste0(schluessel, "000")
    kreis_name <- as.character(kreis_row[[2]])

    eligible <- suppressWarnings(as.numeric(kreis_row[[3]]))
    voters   <- suppressWarnings(as.numeric(kreis_row[[4]]))
    invalid  <- suppressWarnings(as.numeric(kreis_row[[8]]))
    valid    <- suppressWarnings(as.numeric(kreis_row[[9]]))

    # Candidate header row: above kreis_row_idx, find row with names
    # (look for "(" indicating party in name)
    hdr_name <- character(0)
    for (try_row in (kreis_row_idx - 1):max(1, kreis_row_idx - 4)) {
      candidate_hdr <- as.character(d[try_row, ])
      if (sum(grepl("\\(", candidate_hdr), na.rm = TRUE) >= 1) {
        hdr_name <- candidate_hdr; break
      }
    }
    if (length(hdr_name) == 0) next

    # Candidate vote columns are even-indexed starting at 10
    cand_col_idx <- which(grepl("\\(", hdr_name) & seq_along(hdr_name) >= 10)
    if (length(cand_col_idx) == 0) next

    candidates <- list()
    for (col_idx in cand_col_idx) {
      sp <- split_name_party(hdr_name[col_idx])
      votes <- suppressWarnings(as.numeric(kreis_row[[col_idx]]))
      if (is.na(votes) || votes <= 0) next
      candidates[[length(candidates) + 1]] <- tibble(
        candidate_name = sp$name,
        candidate_party = sp$party,
        candidate_votes = votes,
        candidate_voteshare = ifelse(!is.na(valid) & valid > 0,
                                      votes / valid, NA_real_)
      )
    }
    if (length(candidates) == 0) next
    out[[length(out) + 1]] <- bind_rows(candidates) %>%
      mutate(
        ags = ags8, ags_name = kreis_name,
        state = "14", state_name = "Sachsen",
        election_year = yr,
        election_date = election_date,
        election_type = "Landratswahl",
        round = "hauptwahl",
        eligible_voters = eligible,
        number_voters = voters,
        valid_votes = valid,
        invalid_votes = invalid,
        turnout = ifelse(!is.na(eligible) & eligible > 0,
                         voters / eligible, NA_real_)
      )
  }

  if (length(out) == 0) return(NULL)
  bind_rows(out)
}

# ============================================================================
# Brandenburg: Landrat elected by the Kreistag after a failed direct election
# ============================================================================
# § 72 Abs. 2 BbgKWahlG (applied to the Landrat by § 83): the voters elect only
# a candidate with MORE THAN HALF of the valid votes, and that majority must be
# AT LEAST 15 % OF THE ELIGIBLE VOTERS. Otherwise the two leaders go to a
# Stichwahl under the same 15 % test; if the runoff leader misses it too, the
# voters have elected nobody and the Kreistag elects the Landrat (§ 72 Abs. 2
# Satz 5, § 77 Abs. 4 BbgKWahlG). Every LWL result page prints both thresholds
# ("Stimmenzahl, die 15 % der Wahlberechtigten umfasst", "..., die mehr als die
# Hälfte der abgegebenen gültigen Stimmen umfasst").
#
# Ranking by votes crowned the runoff leader of such cycles as if the voters
# had elected them (all low-turnout runoffs; the pages say "Gewählt: kein
# Bewerber"), e.g.
#   Ostprignitz-Ruppin 06.05.2018  Reinhardt (SPD) 12,222 < 12,844 needed
#     Kreistag tie, decided by lot -> Reinhardt
#   Oberhavel          12.12.2021  Tönnies (SPD)   24,964 < 27,284 needed
#     Kreistag election on 06.04.2022 -> Tönnies
# Twelve cycles 2010-2021 in all, 9 of them among the 14 first direct elections
# of 2010-16 (99_audit.R section 12 pins them). The Kreistag is not bound to
# the ballot: it chose the runoff loser in Elbe-Elster and Spree-Neiße 2010 and
# someone who had not stood in Uckermark 2010 (Dietmar Schulze).
#
# Representation -- the flag_decisive_round_missing lesson from the mayoral
# pipeline: is_winner = FALSE on every candidate is indistinguishable from "the
# source did not say", so the cycle carries its own signal:
#   flag_elected_by_council = TRUE on every row of the cycle, in both files
#     (FALSE everywhere else, never NA);
#   landrat_candidates: is_winner = NA for all candidates of the cycle;
#   landrat_unharm: winner_* = NA on the failed decisive round. The cycle's
#     Hauptwahl row keeps its round leader, like every Hauptwahl that went to
#     a runoff.
# A Hauptwahl leader who misses the test with no Stichwahl on file means a
# round we do not hold (runoff not scraped yet, or a ballot this parser cannot
# read) -- stop rather than seat them.
bb_council_elected_cycles <- function(bb_long) {
  none <- tibble(ags = character(), election_date = as.Date(character()),
                 election_date_sw = as.Date(character()))
  if (is.null(bb_long) || nrow(bb_long) == 0) return(none)
  rounds <- bb_long %>%
    group_by(ags, ags_name, election_date, round) %>%
    summarise(eligible = first(eligible_voters), valid = first(valid_votes),
              top_votes = if (all(is.na(candidate_votes))) NA_real_
                          else max(candidate_votes, na.rm = TRUE),
              .groups = "drop") %>%
    mutate(elected = top_votes > valid / 2 & top_votes >= 0.15 * eligible)
  if (anyNA(rounds$elected)) {
    bad <- rounds %>% filter(is.na(elected))
    stop("BB quorum test: eligible/valid/candidate votes missing for ",
         paste(bad$ags_name, bad$election_date, bad$round, collapse = "; "))
  }
  hw <- rounds %>% filter(round == "hauptwahl")
  sw <- rounds %>% filter(round == "stichwahl")
  # Same pairing rule as date_pairs below: nearest Hauptwahl < 60 days earlier
  pairs <- sw %>%
    select(ags, election_date_sw = election_date, elected) %>%
    left_join(hw %>% select(ags, hw_date = election_date),
              by = "ags", relationship = "many-to-many") %>%
    mutate(gap = as.numeric(election_date_sw - hw_date),
           hw_date = if_else(!is.na(gap) & gap > 0 & gap < 60, hw_date, as.Date(NA)),
           gap = if_else(is.na(hw_date), Inf, gap)) %>%
    group_by(ags, election_date_sw) %>%
    slice_min(gap, n = 1, with_ties = FALSE) %>%
    ungroup()
  undecided_hw <- hw %>%
    anti_join(pairs, by = c("ags", "election_date" = "hw_date")) %>%
    filter(!elected)
  if (nrow(undecided_hw) > 0) {
    stop("BB quorum test: the Hauptwahl leader missed the majority/15 % rule ",
         "but no Stichwahl is on file for: ",
         paste(undecided_hw$ags_name, undecided_hw$election_date, collapse = "; "),
         ". Run 00_bb_scrape.R once the runoff is published; if the Kreistag ",
         "elected without one, pin that cycle here.")
  }
  # A Stichwahl without its Hauptwahl keeps its own date as election_date,
  # as in the orphaned-SW branch of the candidate build
  pairs %>%
    filter(!elected) %>%
    transmute(ags, election_date = coalesce(hw_date, election_date_sw),
              election_date_sw)
}

# Mark the cycles above in either output. `council` comes from
# bb_council_elected_cycles(). Recomputed from scratch on every run, so rows
# passed through from an earlier run carry no stale TRUE.
apply_elected_by_council <- function(df, council) {
  cyc <- council %>% mutate(.council = TRUE)
  if ("election_date_sw" %in% names(df)) {
    # landrat_candidates: one row per candidate per cycle, keyed on its first date
    df <- df %>%
      select(-any_of("flag_elected_by_council")) %>%
      left_join(cyc %>% select(ags, election_date, .council),
                by = c("ags", "election_date")) %>%
      mutate(flag_elected_by_council = coalesce(.council, FALSE),
             is_winner = if_else(flag_elected_by_council, NA, is_winner)) %>%
      select(-.council) %>%
      relocate(flag_elected_by_council, .after = is_winner)
  } else {
    # landrat_unharm: one row per round; flag both rounds, blank the Stichwahl
    rnd <- bind_rows(
      cyc %>% transmute(ags, election_date, .failed = FALSE),
      cyc %>% transmute(ags, election_date = election_date_sw, .failed = TRUE)
    ) %>%
      group_by(ags, election_date) %>%
      summarise(.failed = any(.failed), .council = TRUE, .groups = "drop")
    df <- df %>%
      select(-any_of("flag_elected_by_council")) %>%
      left_join(rnd, by = c("ags", "election_date")) %>%
      mutate(flag_elected_by_council = coalesce(.council, FALSE),
             .failed = coalesce(.failed, FALSE),
             winner_party = if_else(.failed, NA_character_, winner_party),
             winner_votes = if_else(.failed, NA_real_, winner_votes),
             winner_voteshare = if_else(.failed, NA_real_, winner_voteshare)) %>%
      select(-.council, -.failed) %>%
      relocate(flag_elected_by_council, .after = winner_voteshare)
  }
  cat("  flag_elected_by_council:", sum(df$flag_elected_by_council), "rows",
      sprintf("(%d cycle(s))", nrow(council)), "\n")
  df
}

# ---- Sachsen-Anhalt: runoffs not on file -------------------------------------
# A Landrat in Sachsen-Anhalt needs more than half of the valid votes; failing
# that, the two leaders meet in a runoff. lr07dat3.csv holds only the first
# round of 22.04.2007 and the 2007 download offered no runoff file (see
# 00_st_scrape.R), so five Kreise have a Hauptwahl without a majority and no
# Stichwahl (data audit 2026-10-12, LC-05). Seating the round leader would
# publish a Landrat the voters may not have elected. Same representation as the
# mayoral pipeline's flag_decisive_round_missing:
#   flag_decisive_round_missing = TRUE on every row of the cycle, in both files
#     (FALSE everywhere else, never NA);
#   landrat_candidates: is_winner = NA for all candidates of the cycle, so the
#     anonymisation below withholds every name of it (either leader may have
#     lost the runoff); the restricted twin keeps them;
#   landrat_unharm: the Hauptwahl row keeps its round leader, like every
#     Hauptwahl that went to a runoff.
# Pinned: any other ST Hauptwahl without a majority and without a runoff stops
# the run, so a newly missing round is looked at instead of flagged unseen.
# Since 2026-11-13 the runoffs of 06.05.2007 come from the StaLA B VII 702 annex
# (st_b702_annex() above), so no ST cycle is expected here any more. The
# machinery stays: a Hauptwahl without a majority and without a runoff stops.
st_missing_runoff_expected <- character(0)

st_missing_runoff_cycles <- function(st_long) {
  hw <- st_long %>%
    filter(round == "hauptwahl") %>%
    group_by(ags, election_date) %>%
    summarise(top = max(candidate_votes), valid = first(valid_votes), .groups = "drop") %>%
    filter(2 * top <= valid)
  sw <- st_long %>% filter(round == "stichwahl") %>% distinct(ags, sw_date = election_date)
  missing <- hw %>%
    left_join(sw, by = "ags", relationship = "many-to-many") %>%
    mutate(gap = as.numeric(sw_date - election_date)) %>%
    group_by(ags, election_date) %>%
    summarise(has_sw = any(gap > 0 & gap < 60, na.rm = TRUE), .groups = "drop") %>%
    filter(!has_sw) %>%
    select(ags, election_date)
  found <- paste(missing$ags, missing$election_date)
  if (!setequal(found, st_missing_runoff_expected)) {
    stop("ST Landrat: Hauptwahlen without a majority and without a runoff changed. ",
         "Expected: ", paste(st_missing_runoff_expected, collapse = ", "),
         ". Found: ", paste(found, collapse = ", "))
  }
  missing
}

apply_decisive_round_missing <- function(df, cycles) {
  df <- df %>%
    select(-any_of("flag_decisive_round_missing")) %>%
    left_join(cycles %>% mutate(.missing = TRUE), by = c("ags", "election_date")) %>%
    mutate(flag_decisive_round_missing = coalesce(.missing, FALSE)) %>%
    select(-.missing)
  if ("election_date_sw" %in% names(df)) {
    df <- df %>% mutate(is_winner = if_else(flag_decisive_round_missing, NA, is_winner))
  }
  df <- df %>% relocate(flag_decisive_round_missing, .before = flag_elected_by_council)
  cat("  flag_decisive_round_missing:", sum(df$flag_decisive_round_missing), "rows",
      sprintf("(%d cycle(s))", nrow(cycles)), "\n")
  df
}

# ============================================================================
# Combine all
# ============================================================================
cat("=== Combining landrat data ===\n\n")

# ---- Thüringen pre-parsed data (from 00_th_parse.R) ----
parse_th_cached <- function() {
  f <- "data/landrat_elections/raw/thueringen_parsed.rds"
  if (!file.exists(f)) return(NULL)
  d <- readRDS(f)
  # Add the round column if not present (the parser stamps it but be safe)
  if (!"round" %in% names(d)) d$round <- "hauptwahl"
  d
}

# ---- Saarland extra Landrat data (from 00_sl_extra.R) ----
# This adds Landrat elections for the 5 SL Kreise that aren't in the
# RVS-only Wahldaten Excel. Most rows have only candidate_voteshare;
# absolute vote counts and aggregate stats are NA.
parse_sl_extra_cached <- function() {
  f <- "data/landrat_elections/raw/saarland_extra_parsed.rds"
  if (!file.exists(f)) return(NULL)
  readRDS(f)
}

# ---- Which rows does THIS script own? ----------------------------------------
# The scrapers/parsers above rebuild BB (12), SN (14), ST (15), TH (16) and the
# 5 extra SL Landkreise from source on every run. Everything else in the
# existing finals is written by the mayoral pipeline (BY/NRW/RLP/NI/HE/MV plus
# the Regionalverband Saarbrücken row of SL, AGS 10041000) and must be passed
# through untouched. NB: this AGS was 10000041 before the Saarland
# AGS-construction fix in 01_mayoral_unharm.R.
#
# The owned rows are DROPPED from the existing finals before the new rows are
# bound on. Without that this script is not idempotent: the unharm bind_rows()
# puts `existing` first inside distinct(), so a corrected re-parse could never
# update a row that was already there, and the candidate bind_rows() has no
# distinct() at all, so every consecutive run appended another full copy of the
# scraper states' candidate rows (527 per run, growing linearly).
scraper_states <- c("12", "14", "15", "16")
# Saarland Landkreise 1996-2009 come through the mayoral pipeline
# (code/mayoral_elections/saarland_historical_1994_2014.R, inputs gitignored
# until the Statistisches Amt Saarland consents), not from 00_sl_extra.R: pass
# them through like the Regionalverband.
source("code/mayoral_elections/saarland_historical_1994_2014.R")
sl_hist_lr_keys <- if (sl_hist_available()) {
  with(sl_hist_rounds()[election_type == "Landratswahl"], unique(paste(ags, election_date)))
} else character(0)
is_scraper_owned <- function(df) {
  st <- as.character(df$state)
  ag <- as.character(df$ags)
  # never NA: an NA state/ags counts as not-owned (matches the filter() this
  # replaced, which silently dropped NA rows from new_wide)
  (st %in% scraper_states) |
    (!is.na(st) & st == "10" & !is.na(ag) & ag != "10041000" &
       !(paste(ag, as.Date(df$election_date)) %in% sl_hist_lr_keys))
}

# Existing landrat data from mayoral pipeline
existing <- if (file.exists("data/landrat_elections/final/landrat_unharm.rds")) {
  readRDS("data/landrat_elections/final/landrat_unharm.rds")
} else NULL
if (!is.null(existing) && !"party_family" %in% names(existing)) {
  stop("landrat_unharm has no party_family: run 01b_mayoral_candidates.R after 01_mayoral_unharm.R")
}
# Defensive filter: drop any kreisfreie-Stadt rows that may have leaked from
# prior runs of this script (before the ST parser correctly excluded them).
if (!is.null(existing)) {
  existing <- existing %>% filter(
    !grepl("Kreisfreie|Krfr\\.|Landeshauptstadt", ags_name, ignore.case = TRUE)
  )
  drop_idx <- is_scraper_owned(existing)
  cat("Dropping", sum(drop_idx),
      "scraper-owned rows from existing landrat_unharm (rebuilt below)\n")
  existing_dropped <- existing[drop_idx, , drop = FALSE]  # for the check below
  existing <- existing[!drop_idx, , drop = FALSE]
}
cat("Existing landrat_unharm rows:", nrow(existing %||% data.frame(x = NA)), "\n")

# The Sachsen-Anhalt and Brandenburg raw files name every candidate and are
# gitignored (user decisions 2026-10-27 and 2026-10-19). A tracked copy of each
# state's parse (st_landrat_parsed_public.csv, bb_landrat_parsed_public.csv),
# written at the end of this script from a full parse, holds the same rows with
# only the elected persons named and an opaque in-cycle pair key
# (write_landrat_public() below). A clone without the raw files builds the
# state from it, plus any election scraped since that the copy does not hold.
read_landrat_public <- function(f) {
  if (!file.exists(f)) return(NULL)
  d <- fread(f, encoding = "UTF-8", na.strings = "",
             colClasses = list(character = c("ags", "ags_name", "state", "state_name",
                                             "election_date", "election_type", "round",
                                             "candidate_name", "candidate_party", "pair_key")))
  if (!"share_printed" %in% names(d)) d$share_printed <- NA_real_
  as_tibble(d) %>%
    mutate(
      election_date = as.Date(election_date),
      election_year = year(election_date),
      across(c(candidate_votes, eligible_voters, number_voters, valid_votes, invalid_votes,
               share_printed), as.numeric),
      # recomputed exactly as the parsers compute them, not read back as text;
      # share_printed is a percentage the source prints instead (ST 2015)
      candidate_voteshare = if_else(!is.na(share_printed), share_printed / 100,
                                    if_else(!is.na(valid_votes) & valid_votes > 0,
                                            candidate_votes / valid_votes, NA_real_)),
      turnout = ifelse(!is.na(eligible_voters) & eligible_voters > 0,
                       number_voters / eligible_voters, NA_real_)
    ) %>%
    select(candidate_name, candidate_party, candidate_votes, candidate_voteshare, ags,
           ags_name, state, state_name, election_year, election_date, election_type,
           round, eligible_voters, number_voters, valid_votes, invalid_votes, turnout,
           .pub_key = pair_key)
}
# A full parse holds every round the tracked copy holds; otherwise the copy is
# used, plus parsed elections it does not hold, so no cycle mixes the two.
with_public_copy <- function(parsed, pub, label) {
  round_key <- function(d) paste(d$ags, d$election_date, d$round)
  full <- !is.null(parsed) && (is.null(pub) || all(round_key(pub) %in% round_key(parsed)))
  if (full || is.null(pub)) return(list(data = parsed, full = full))
  new_rows <- NULL
  if (!is.null(parsed)) {
    near <- parsed %>% distinct(ags, election_date) %>%
      inner_join(pub %>% distinct(ags, x_d = election_date), by = "ags",
                 relationship = "many-to-many") %>%
      filter(abs(as.numeric(election_date - x_d)) < 60) %>%
      distinct(ags, election_date)
    new_rows <- parsed %>% anti_join(near, by = c("ags", "election_date"))
  }
  cat(label, ": the raw files are incomplete; using the tracked name-stripped copy (",
      nrow(pub), "rows ) plus", if (is.null(new_rows)) 0 else nrow(new_rows),
      "parsed rows of elections it does not hold\n")
  list(data = bind_rows(pub, new_rows), full = FALSE)
}

st_data <- parse_st("data/landrat_elections/raw/sachsen_anhalt")
cat("ST parsed rows (candidate-level):", nrow(st_data %||% data.frame(x = NA)), "\n")
st_public_file <- "data/landrat_elections/raw/sachsen_anhalt/st_landrat_parsed_public.csv"
st_src <- with_public_copy(st_data, read_landrat_public(st_public_file), "ST")
st_data <- st_src$data
st_full_parse <- st_src$full

bb_data <- parse_bb("data/landrat_elections/raw/brandenburg")
cat("BB parsed rows (candidate-level):", nrow(bb_data %||% data.frame(x = NA)), "\n")
bb_public_file <- "data/landrat_elections/raw/brandenburg/bb_landrat_parsed_public.csv"
bb_src <- with_public_copy(bb_data, read_landrat_public(bb_public_file), "BB")
bb_data <- bb_src$data
bb_full_parse <- bb_src$full

sn_data <- parse_sn("data/landrat_elections/raw/sachsen")
cat("SN parsed rows (candidate-level):", nrow(sn_data %||% data.frame(x = NA)), "\n")

th_data <- parse_th_cached()
cat("TH parsed rows (candidate-level):", nrow(th_data %||% data.frame(x = NA)), "\n")

sl_extra_data <- parse_sl_extra_cached()
cat("SL extra parsed rows (candidate-level):", nrow(sl_extra_data %||% data.frame(x = NA)), "\n")

# The HW-SW pairing key of the wide build below: normalised surname + given
# name; a key missing, or not unique within some round of its Kreis, falls back
# to the verbatim name in every round of that Kreis. A row from a tracked
# Sachsen-Anhalt or Brandenburg copy uses the opaque key it was written with
# (.pub_key).
landrat_pair_key <- function(df) {
  pk <- split_person_name(df$candidate_name)
  key <- if_else(is.na(pk$last), NA_character_,
                 str_squish(tolower(paste(pk$last, coalesce(pk$first, "")))))
  pub <- if (".pub_key" %in% names(df)) df$.pub_key else rep(NA_character_, nrow(df))
  amb <- tibble(ags = df$ags, election_date = df$election_date, round = df$round,
                key = key) %>%
    filter(!is.na(key), is.na(pub)) %>%
    count(ags, election_date, round, key) %>%
    filter(n > 1) %>%
    distinct(ags, key)
  is_amb <- !is.na(key) & paste(df$ags, key) %in% paste(amb$ags, amb$key)
  key <- if_else(is.na(key) | is_amb, paste0("<verbatim>", df$candidate_name), key)
  if_else(!is.na(pub), paste0("<pub>", pub), key)
}

# Build winner-level summaries (one row per ags+date+round) for landrat_unharm
build_unharm <- function(cand_df) {
  if (is.null(cand_df) || nrow(cand_df) == 0) return(NULL)
  cand_df %>%
    group_by(ags, ags_name, state, state_name, election_year, election_date,
             election_type, round) %>%
    summarise(
      eligible_voters = first(eligible_voters),
      number_voters = first(number_voters),
      valid_votes = first(valid_votes),
      invalid_votes = first(invalid_votes),
      turnout = first(turnout),
      # Winner: use candidate_votes when available, fall back to candidate_voteshare
      # for SN 2002 (winner-only file with no vote counts).
      x_wi = if (any(!is.na(candidate_votes))) {
        which.max(candidate_votes)
      } else if (any(!is.na(candidate_voteshare))) {
        which.max(candidate_voteshare)
      } else NA_integer_,
      winner_party = if (is.na(x_wi)) NA_character_ else candidate_party[x_wi],
      x_wname = if (is.na(x_wi)) NA_character_ else candidate_name[x_wi],
      winner_votes = if (any(!is.na(candidate_votes))) {
        max(candidate_votes, na.rm = TRUE)
      } else NA_real_,
      # Winner share: compute it from the winner's OWN votes whenever the vote
      # counts are available. max(candidate_voteshare) is only a valid
      # winner-share for share-only sources (SN 2002, SL Wikipedia rows) — where
      # per-candidate shares are damaged (SL Neunkirchen 2024's 0.09) or were
      # recycled, max() returns some other candidate's number and publishes it
      # as the winner's.
      winner_voteshare = if (!is.na(first(valid_votes)) && first(valid_votes) > 0 &&
                             !is.na(winner_votes)) {
        winner_votes / first(valid_votes)
      } else if (any(!is.na(candidate_voteshare))) {
        max(candidate_voteshare, na.rm = TRUE)
      } else NA_real_,
      .groups = "drop"
    ) %>%
    # party family of the winner's list (code/shared/party_family.R); the
    # winner's name serves the own-name rule
    mutate(party_family = party_family(winner_party, state,
                                       split_person_name(x_wname)$last,
                                       split_person_name(x_wname)$first)) %>%
    select(-x_wi, -x_wname)
}

source("code/shared/party_family.R")   # party_family() in build_unharm()
source("code/shared/restricted_losers_2026.R")
st_unharm <- build_unharm(st_data)
bb_unharm <- build_unharm(bb_data)
# Brandenburg: a Hauptwahl leader who lost the runoff is a losing candidate; an
# own-name label of theirs becomes the plain list type in winner_party, as in
# landrat_candidates (code/shared/bb_own_name_label.R, user decision 2026-10-19).
source("code/shared/bb_own_name_label.R")
if (!is.null(bb_unharm) && nrow(bb_unharm) > 0) {
  bb_top <- bb_data %>%
    mutate(x_key = landrat_pair_key(bb_data)) %>%
    group_by(ags, election_date, round) %>%
    slice_max(candidate_votes, n = 1, with_ties = FALSE) %>%
    ungroup()
  bb_lost <- bb_top %>% filter(round == "stichwahl") %>% transmute(ags, x_sw = election_date, x_sw_key = x_key) %>%
    inner_join(bb_top %>% filter(round == "hauptwahl") %>% transmute(ags, x_hw = election_date, x_key,
                                                                     candidate_name, candidate_party),
               by = "ags", relationship = "many-to-many") %>%
    mutate(x_gap = as.numeric(x_sw - x_hw)) %>%
    filter(x_gap > 0, x_gap < 60) %>%
    group_by(ags, x_sw) %>% slice_min(x_gap, n = 1, with_ties = FALSE) %>% ungroup() %>%
    filter(x_key != x_sw_key)
  if (nrow(bb_lost) > 0) {
    pk <- split_person_name(bb_lost$candidate_name)
    bb_lost$x_party <- bb_generic_own_label(bb_lost$candidate_party, pk$last, pk$first)
    bb_unharm <- bb_unharm %>%
      left_join(bb_lost %>% transmute(ags, election_date = x_hw, round = "hauptwahl", x_party),
                by = c("ags", "election_date", "round")) %>%
      mutate(winner_party = coalesce(x_party, winner_party)) %>%
      select(-x_party)
  }
}
sn_unharm <- build_unharm(sn_data)
th_unharm <- build_unharm(th_data)
sl_extra_unharm <- build_unharm(sl_extra_data)

cat("\nUnharm rows added:\n")
cat("  ST:", nrow(st_unharm %||% data.frame(x = NA)), "\n")
cat("  BB:", nrow(bb_unharm %||% data.frame(x = NA)), "\n")
cat("  SN:", nrow(sn_unharm %||% data.frame(x = NA)), "\n")
cat("  TH:", nrow(th_unharm %||% data.frame(x = NA)), "\n")
cat("  SL (extra Kreise):", nrow(sl_extra_unharm %||% data.frame(x = NA)), "\n")

# Combine
new_unharm <- bind_rows(st_unharm, bb_unharm, sn_unharm, th_unharm, sl_extra_unharm)

# Safety net for the destructive drop above: a state whose rows were removed
# from the existing file MUST come back from its own parser. If a 00_* scraper
# was never run (or its raw dir is missing) the parser returns NULL silently,
# and without this check the drop would quietly delete that state's data.
if (exists("existing_dropped") && nrow(existing_dropped) > 0) {
  lost <- setdiff(unique(as.character(existing_dropped$state)),
                  unique(as.character(new_unharm$state)))
  if (length(lost) > 0) {
    stop("Scraper-owned rows were dropped from landrat_unharm but NOT rebuilt ",
         "for state(s): ", paste(lost, collapse = ", "),
         ". Run the corresponding 00_*_scrape.R / 00_*_parse.R first.")
  }
}

combined_unharm <- bind_rows(existing, new_unharm) %>%
  distinct(ags, election_date, election_type, round, .keep_all = TRUE) %>%
  arrange(state, ags, election_year, election_date, round) %>%
  relocate(party_family, .after = winner_party)

# Brandenburg cycles the voters did not decide (15 % quorum, see above)
bb_council <- bb_council_elected_cycles(bb_data)
combined_unharm <- apply_elected_by_council(combined_unharm, bb_council)
# Sachsen-Anhalt cycles whose runoff is not on file (see above)
st_missing_runoff <- st_missing_runoff_cycles(st_data)
combined_unharm <- apply_decisive_round_missing(combined_unharm, st_missing_runoff)

cat("\nFinal landrat_unharm rows:", nrow(combined_unharm), "\n")
cat("By state:\n")
print(combined_unharm %>% count(state, state_name))

# Save unharm
write_rds(combined_unharm, "data/landrat_elections/final/landrat_unharm.rds", compress = "gz")
fwrite(combined_unharm, "data/landrat_elections/final/landrat_unharm.csv")
cat("\n✓ Saved landrat_unharm.{rds,csv}\n")


# The tracked, name-stripped copy of a state's Landrat parse (Sachsen-Anhalt,
# Brandenburg). The same rows in the same order; a name stays only where the
# public landrat_candidates shows it (the elected person: Kreis, round date and
# pairing key); every row gets an opaque key ("c1", "c2", ...) that is unique to
# its pairing key within its Hauptwahl-Stichwahl cycle (the date_pairs rule
# below), so a build from the copy pairs the rounds exactly as this one did.
# Counts are written as parsed; shares and turnout are recomputed on reading,
# except a share the source prints (share_printed). generic_label() makes a
# losing candidate's own-name label generic (Brandenburg). The copy is read back
# and must reproduce the parse. Landrat audit checks it.
write_landrat_public <- function(bb_long, public_cands, f, state_code, generic_label = NULL) {
  key <- landrat_pair_key(bb_long)
  pub_named <- public_cands %>%
    filter(state == state_code, !is.na(candidate_name),
           paste(ags, election_date) %in% paste(bb_long$ags, bb_long$election_date))
  shown_keys <- function(d, date_col) {
    pk <- split_person_name(d$candidate_name)
    k <- if_else(is.na(pk$last), NA_character_,
                 str_squish(tolower(paste(pk$last, coalesce(pk$first, "")))))
    bind_rows(tibble(ags = d$ags, x_d = d[[date_col]], x_k = k),
              tibble(ags = d$ags, x_d = d[[date_col]], x_k = paste0("<verbatim>", d$candidate_name)))
  }
  shown <- bind_rows(shown_keys(pub_named, "election_date"),
                     shown_keys(pub_named %>% filter(!is.na(election_date_sw)), "election_date_sw")) %>%
    filter(!is.na(x_k), !is.na(x_d)) %>%
    distinct()
  keep <- paste(bb_long$ags, bb_long$election_date, key) %in% paste(shown$ags, shown$x_d, shown$x_k)
  cyc <- bb_long %>% filter(round == "stichwahl") %>% distinct(ags, x_sw = election_date) %>%
    inner_join(bb_long %>% filter(round == "hauptwahl") %>% distinct(ags, x_hw = election_date),
               by = "ags", relationship = "many-to-many") %>%
    mutate(gap = as.numeric(x_sw - x_hw)) %>%
    filter(gap > 0, gap < 60) %>%
    group_by(ags, x_sw) %>%
    slice_min(gap, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(ags, x_sw, x_hw)
  out <- bb_long %>%
    mutate(x_row = row_number(), x_k = key) %>%
    left_join(cyc, by = c("ags", "election_date" = "x_sw")) %>%
    mutate(x_cycle = if_else(round == "stichwahl" & !is.na(x_hw), x_hw, election_date)) %>%
    group_by(ags, x_cycle) %>%
    mutate(pair_key = paste0("c", match(x_k, unique(x_k)))) %>%
    ungroup() %>%
    arrange(x_row)
  stopifnot(nrow(out) == nrow(bb_long), !anyNA(key))
  # a losing candidate's own-name label is made generic, as in the public file
  if (!is.null(generic_label)) {
    pk_all <- split_person_name(out$candidate_name)
    gen <- generic_label(out$candidate_party, pk_all$last, pk_all$first)
    out$candidate_party[!keep] <- gen[!keep]
  }
  out$candidate_name[!keep] <- NA
  # a share that is not votes / valid is one the source prints (ST 2015)
  recomputed <- if_else(!is.na(out$valid_votes) & out$valid_votes > 0,
                        out$candidate_votes / out$valid_votes, NA_real_)
  same <- (is.na(recomputed) & is.na(out$candidate_voteshare)) |
    (!is.na(recomputed) & !is.na(out$candidate_voteshare) & recomputed == out$candidate_voteshare)
  out$share_printed <- if_else(same, NA_real_, round(out$candidate_voteshare * 100, 4))
  # every elected person the public file names keeps a named row, and nobody else
  pub_dates <- unique(c(paste(pub_named$ags, pub_named$election_date),
                        paste(pub_named$ags, pub_named$election_date_sw)))
  stopifnot(all(paste(pub_named$ags, pub_named$election_date) %in%
                  paste(out$ags, out$election_date)[keep] |
                  paste(pub_named$ags, pub_named$election_date_sw) %in%
                  paste(out$ags, out$election_date)[keep]),
            all(paste(out$ags, out$election_date)[keep] %in% pub_dates))
  fwrite(out %>% select(ags, ags_name, state, state_name, election_date, election_type,
                        round, eligible_voters, number_voters, valid_votes, invalid_votes,
                        candidate_name, candidate_party, candidate_votes, pair_key,
                        any_of(if (any(!is.na(out$share_printed))) "share_printed")),
         f, na = "")
  # read back: every column but the names must reproduce the parse exactly
  back <- read_landrat_public(f)
  for (cc in c("candidate_votes", "candidate_voteshare", "ags", "ags_name", "state",
               "state_name", "election_year", "election_date", "election_type", "round",
               "eligible_voters", "number_voters", "valid_votes", "invalid_votes", "turnout")) {
    if (!isTRUE(all.equal(back[[cc]], bb_long[[cc]], tolerance = 0, check.attributes = FALSE))) {
      stop(f, ": the copy does not reproduce column ", cc)
    }
  }
  cat("\n✓ Saved", f, ":", nrow(out), "rows,", sum(keep),
      "named (elected persons),", sum(!keep), "unnamed\n")
}

# ============================================================================
# Build candidate-level wide format
# ============================================================================
# Merge HW + SW per (ags, candidate_name) for the new scraped states (ST/BB/SN/TH)
# and concat with the existing landrat_candidates (from mayoral pipeline).

cat("\n=== Building landrat_candidates wide format ===\n")

# Combine all new long-format data
new_long <- bind_rows(st_data, bb_data, sn_data, th_data, sl_extra_data)
cat("New long-format rows:", nrow(new_long), "\n")

if (nrow(new_long) > 0) {
  # Compute candidate_rank and n_candidates per (ags, election_date, round).
  # When candidate_votes is NA across the group (e.g. SN 2002 winner-only XLS,
  # SL Wikipedia hardcoded rows with %s only), fall back to candidate_voteshare
  # so we still get a valid rank-1 winner.
  new_long <- new_long %>%
    group_by(ags, election_date, election_type, round) %>%
    mutate(
      candidate_rank = if (any(!is.na(candidate_votes))) {
        rank(-candidate_votes, ties.method = "min", na.last = "keep")
      } else if (any(!is.na(candidate_voteshare))) {
        rank(-candidate_voteshare, ties.method = "min", na.last = "keep")
      } else {
        rep(NA_integer_, n())
      },
      n_candidates = n(),
      is_winner = !is.na(candidate_rank) & candidate_rank == 1
    ) %>%
    ungroup()

  # A candidate's two rounds are paired on a normalised surname + given-name
  # key, not on the verbatim candidate_name. The Landeswahlleiter spells the
  # same runoff candidate "First Last" on the Märkisch-Oderland Hauptwahl page of
  # 22.09.2013 and "Last, First" on its Stichwahl page (Uckermark 2010 the
  # other way round); joining on the exact string split each runoff candidate
  # into a Hauptwahl row and a vote-less "SW-only" row and crowned both. A key
  # that is missing, or not unique within some round of that Kreis, falls back
  # to the verbatim name in every round of the Kreis, so both rounds of a
  # cycle always use the same rule.
  # Rows from a tracked state copy carry the key of the full parse
  # (write_landrat_public()), as their losers are unnamed.
  new_long$.pair_key <- landrat_pair_key(new_long)
  new_long$.pub_key <- NULL

  # Split HW and SW
  hw <- new_long %>% filter(round == "hauptwahl")
  sw <- new_long %>% filter(round == "stichwahl")

  cat("  HW candidate rows:", nrow(hw), "\n")
  cat("  SW candidate rows:", nrow(sw), "\n")

  # Find HW-SW date pairs (per ags, SW within 60 days after HW)
  date_pairs <- sw %>%
    distinct(ags, sw_date = election_date) %>%
    inner_join(hw %>% distinct(ags, hw_date = election_date),
               by = "ags", relationship = "many-to-many") %>%
    mutate(gap = as.numeric(sw_date - hw_date)) %>%
    filter(gap > 0, gap < 60) %>%
    group_by(ags, sw_date) %>%
    slice_min(gap, n = 1, with_ties = FALSE) %>%
    ungroup() %>% select(ags, hw_date, sw_date)
  cat("  Election cycles with Stichwahl:", nrow(date_pairs), "\n")

  # Tag SW rows with their matching HW date
  sw_keyed <- sw %>%
    inner_join(date_pairs, by = c("ags", "election_date" = "sw_date")) %>%
    transmute(
      ags, hw_date, .pair_key,
      election_date_sw = election_date,
      candidate_votes_sw = candidate_votes,
      candidate_voteshare_sw = candidate_voteshare,
      candidate_rank_sw = candidate_rank,
      is_winner_sw = is_winner,
      n_candidates_sw = n_candidates
    ) %>%
    distinct(ags, hw_date, .pair_key, .keep_all = TRUE)

  # Build wide HW + SW
  hw_wide <- hw %>%
    left_join(date_pairs %>% select(ags, hw_date, election_date_sw = sw_date),
              by = c("ags", "election_date" = "hw_date")) %>%
    left_join(sw_keyed,
              by = c("ags", "election_date" = "hw_date", ".pair_key")) %>%
    mutate(
      election_date_sw = coalesce(election_date_sw.x, election_date_sw.y),
      has_stichwahl = !is.na(election_date_sw)
    ) %>%
    select(-election_date_sw.x, -election_date_sw.y) %>%
    rename(
      candidate_votes_hw = candidate_votes,
      candidate_voteshare_hw = candidate_voteshare,
      candidate_rank_hw = candidate_rank,
      n_candidates_hw = n_candidates
    ) %>%
    mutate(
      is_winner = case_when(
        has_stichwahl & !is.na(is_winner_sw) ~ is_winner_sw,
        TRUE ~ is_winner
      )
    ) %>%
    select(-is_winner_sw, -round)

  # SW-only candidates (joined runoff but didn't run in HW)
  sw_only <- sw %>%
    inner_join(date_pairs, by = c("ags", "election_date" = "sw_date")) %>%
    anti_join(hw,
              by = c("ags", "hw_date" = "election_date", ".pair_key")) %>%
    mutate(
      election_date_sw = election_date,
      election_date = hw_date,
      has_stichwahl = TRUE,
      candidate_votes_sw = candidate_votes,
      candidate_voteshare_sw = candidate_voteshare,
      candidate_rank_sw = candidate_rank,
      n_candidates_sw = n_candidates,
      candidate_votes_hw = NA_real_,
      candidate_voteshare_hw = NA_real_,
      candidate_rank_hw = NA_integer_,
      n_candidates_hw = NA_integer_
    ) %>%
    select(-round, -hw_date,
           -candidate_votes, -candidate_voteshare, -candidate_rank, -n_candidates)

  new_wide <- bind_rows(hw_wide, sw_only)

  # Orphaned SW rows: a Stichwahl with NO Hauptwahl partner in the raw grab
  # (SN 2022's six runoff Kreise, whose 12 June first round was never
  # downloaded, and three SL Stichwahlen). date_pairs only holds SW dates that
  # have an HW within 60 days, and both sw_keyed and sw_only inner_join it — so
  # without this branch these candidates vanish from landrat_candidates
  # entirely, even though build_unharm keeps the election in landrat_unharm.
  # Mirrors Step 6 of code/mayoral_elections/01b_mayoral_candidates.R: the SW
  # date stays the primary election_date and the HW columns are NA.
  sw_orphaned <- sw %>%
    anti_join(date_pairs, by = c("ags", "election_date" = "sw_date"))

  # ... except a Stichwahl dated the SAME DAY as a Hauptwahl of the same Kreis.
  # That is never a real runoff-without-first-round; it only happens when
  # 00_th_parse.R could not read a date and fell back to <year>-01-01 for BOTH
  # rounds (TH Saale-Orla-Kreis 16075000 in 2006/2012 — those sheets carry no
  # "Stand:"/"erstellt am:" timestamp). The zero-day gap keeps the pair out of
  # date_pairs, and emitting the SW as an orphan would produce wide rows that
  # collide with the Hauptwahl's own rows on (ags, election_date,
  # candidate_name). Keep them out, but say so.
  hw_dates <- hw %>% distinct(ags, election_date)
  same_day <- sw_orphaned %>% semi_join(hw_dates, by = c("ags", "election_date"))
  if (nrow(same_day) > 0) {
    cat("  NOTE: dropping", nrow(same_day),
        "SW rows dated the same day as their own Hauptwahl (unreadable source",
        "date):", paste(unique(paste0(same_day$ags, " ", same_day$election_date)),
                        collapse = ", "), "\n")
    sw_orphaned <- sw_orphaned %>% anti_join(hw_dates, by = c("ags", "election_date"))
  }

  if (nrow(sw_orphaned) > 0) {
    cat("  WARNING: Orphaned SW rows (no matching HW date):", nrow(sw_orphaned), "\n")
    orphaned_wide <- sw_orphaned %>%
      mutate(
        election_date_sw = election_date,
        has_stichwahl = TRUE,
        candidate_votes_sw = candidate_votes,
        candidate_voteshare_sw = candidate_voteshare,
        candidate_rank_sw = candidate_rank,
        n_candidates_sw = n_candidates,
        candidate_votes_hw = NA_real_,
        candidate_voteshare_hw = NA_real_,
        candidate_rank_hw = NA_integer_,
        n_candidates_hw = NA_integer_
      ) %>%
      select(-round,
             -candidate_votes, -candidate_voteshare, -candidate_rank, -n_candidates)
    new_wide <- bind_rows(new_wide, orphaned_wide)
  } else {
    cat("  No orphaned SW rows\n")
  }

  # Runoff turnout from the Stichwahl rows themselves (was hard-coded NA for
  # every scraped state until September 2026)
  sw_turnout <- sw %>%
    distinct(ags, election_date, turnout_sw = turnout) %>%
    distinct(ags, election_date, .keep_all = TRUE)
  new_wide <- new_wide %>%
    left_join(sw_turnout, by = c("ags", "election_date_sw" = "election_date"))

  # Add columns to match existing landrat_candidates schema (32 cols)
  new_wide <- new_wide %>%
    mutate(
      candidate_last_name = split_person_name(candidate_name)$last,
      candidate_first_name = split_person_name(candidate_name)$first,
      candidate_gender = NA_character_,
      candidate_birth_year = NA_real_,
      candidate_profession = NA_character_,
      office_type = NA_character_
    )

  # Read existing candidates from mayoral pipeline.
  #
  # Prefer the RESTRICTED twin written by 01b_mayoral_candidates.R: it is the
  # same frame with the Sachsen-Anhalt losers still named. Building on it lets
  # this script emit its own restricted twin below; the public file is then
  # produced from it by anonymise_losers(), which is exactly what 01b did.
  # A restricted file that no longer matches the public one in shape means 01b
  # has not been re-run since — bind that and the restricted twin silently goes
  # stale, so stop instead.
  public_cands_path <- "data/landrat_elections/final/landrat_candidates.rds"
  restricted_cands_path <-
    "data/landrat_elections/final_restricted/landrat_candidates_restricted.rds"

  existing_cands <- if (file.exists(public_cands_path)) {
    readRDS(public_cands_path)
  } else NULL

  build_restricted <- FALSE
  if (!is.null(existing_cands) && file.exists(restricted_cands_path)) {
    restricted_cands <- readRDS(restricted_cands_path)
    if (nrow(restricted_cands) != nrow(existing_cands) ||
        !identical(names(restricted_cands), names(existing_cands))) {
      stop("data/landrat_elections/final_restricted/landrat_candidates_restricted.rds ",
           "is out of step with the published landrat_candidates.rds (",
           nrow(restricted_cands), " vs ", nrow(existing_cands), " rows). ",
           "Re-run code/mayoral_elections/01b_mayoral_candidates.R first.")
    }
    existing_cands <- restricted_cands
    build_restricted <- TRUE
    cat("Using the RESTRICTED landrat_candidates as the base (ST losers named)\n")
  } else if (!is.null(existing_cands)) {
    cat("No restricted landrat_candidates found — public file only.",
        "Run 01b_mayoral_candidates.R to create the restricted twin.\n")
  }

  # Defensive filter for kreisfreie-Stadt leaks
  if (!is.null(existing_cands)) {
    existing_cands <- existing_cands %>% filter(
      !grepl("Kreisfreie|Krfr\\.|Landeshauptstadt", ags_name, ignore.case = TRUE)
    )
    # Idempotency: drop the rows this script rebuilds (see is_scraper_owned()
    # above). The bind_rows() below has no distinct(), so without this a second
    # consecutive run appends a byte-identical copy of every scraper-state
    # candidate row, and every further run adds another.
    drop_idx <- is_scraper_owned(existing_cands)
    cat("Dropping", sum(drop_idx),
        "scraper-owned rows from existing landrat_candidates (rebuilt below)\n")
    existing_cands <- existing_cands[!drop_idx, , drop = FALSE]
  }

  # Align column sets
  cols_existing <- names(existing_cands)
  for (c in cols_existing) {
    if (!c %in% names(new_wide)) new_wide[[c]] <- NA
  }
  new_wide <- new_wide[, cols_existing]

  # Filter new_wide to the states this script owns, to avoid cross-pipeline
  # duplication: the mayoral pipeline owns BY/NRW/RLP/NI/HE/MV for candidates
  # and the Regionalverband Saarbrücken row of SL. Same predicate that removed
  # those rows from existing_cands above — the two MUST stay in lockstep.
  new_wide <- new_wide[is_scraper_owned(new_wide), , drop = FALSE]

  combined_cands <- bind_rows(existing_cands, new_wide) %>%
    arrange(state, ags, election_year, election_date)
  combined_cands <- apply_elected_by_council(combined_cands, bb_council)
  combined_cands <- apply_decisive_round_missing(combined_cands, st_missing_runoff)
  # Party family of the rows this script adds (code/shared/party_family.R);
  # the rows from 01b keep the family 01b computed on the full frame, so a
  # build from the public file alone gives the same values.
  if (!"candidate_party_family" %in% names(combined_cands)) {
    combined_cands$candidate_party_family <- NA_character_
  }
  pf_i <- which(is.na(combined_cands$candidate_party_family))
  combined_cands$candidate_party_family[pf_i] <- party_family(
    combined_cands$candidate_party[pf_i], substr(as.character(combined_cands$ags[pf_i]), 1, 2),
    combined_cands$candidate_last_name[pf_i], combined_cands$candidate_first_name[pf_i])
  combined_cands <- combined_cands %>% relocate(candidate_party_family, .after = candidate_party)

  # RESTRICTED twin — see write_restricted_candidates() in
  # code/mayoral_elections/01b_mayoral_candidates.R; KEEP THE TWO IN SYNC. This
  # script rewrites landrat_candidates, so it has to rewrite the restricted twin
  # too or that twin loses the named ST losers its own scraper contributes.
  # Written before the anonymisation, which is destructive and in-place.
  # Gitignored; scientific use only; never redistribute.
  if (build_restricted) {
    dir.create("data/landrat_elections/final_restricted",
               recursive = TRUE, showWarnings = FALSE)
    write_rds(combined_cands, restricted_cands_path, compress = "gz")
    fwrite(combined_cands,
           "data/landrat_elections/final_restricted/landrat_candidates_restricted.csv")
    cat("\n✓ Saved RESTRICTED landrat_candidates_restricted.{rds,csv}:",
        nrow(combined_cands), "rows (",
        sum(substr(as.character(combined_cands$ags), 1, 2) %in% withheld_loser_states &
              !(combined_cands$is_winner %in% TRUE) &
              !is.na(combined_cands$candidate_last_name)),
        "named ST/TH non-winners retained )\n")
  }

  # Brandenburg: a losing candidate's own-name label becomes the plain list type
  # (code/shared/bb_own_name_label.R); the twin above keeps it.
  bb_lr_i <- which(combined_cands$state %in% "12" & !(combined_cands$is_winner %in% TRUE))
  combined_cands$candidate_party[bb_lr_i] <- bb_generic_own_label(
    combined_cands$candidate_party[bb_lr_i], combined_cands$candidate_last_name[bb_lr_i],
    combined_cands$candidate_first_name[bb_lr_i])

  # Re-apply the ST/TH anonymisation (see helper above). 01b applies it
  # to landrat_candidates, but this script rewrites that file, so it has to be
  # re-applied to the newly bound rows or the anonymisation is order-dependent.
  cat("\n=== Anonymising Bayern, Brandenburg, Sachsen-Anhalt and Thüringen losing candidates ===\n")
  combined_cands <- anonymise_losers(combined_cands, "landrat_candidates")
  # The Thüringen Landrat runoffs of 28.05.2000 come from the TLS report 29924
  # (00_th_tls_reports_parse.py) and are the only Thüringen Landrat rows before
  # 2006. The TLS consented to publishing its reports' results only "unter
  # Löschung sämtlicher personenbezogenen Daten zu Bewerbern und gewählten
  # Kandidaten" (§ 50 Abs. 2 ThürKWO; e-mail of 12.10.2026), so the winners'
  # names are withheld too. The restricted twin above keeps them.
  th_tls <- combined_cands$state %in% "16" &
    combined_cands$election_date < as.Date("2006-01-01")
  stopifnot(all(combined_cands$election_date[th_tls] == as.Date("2000-05-28")),
            n_distinct(combined_cands$ags[th_tls]) %in% c(0, 3))
  for (cl in intersect(st_personal_cols, names(combined_cands))) {
    combined_cands[[cl]][th_tls] <- NA
  }
  cat("  landrat_candidates: withheld the names of", sum(th_tls),
      "Thüringen rows from the TLS report 29924 (winners included)\n")
  # Bayern: before the 2026 Mandatsträger file, every Landrat name, birth year and
  # profession comes from the LfStat registers and candidate lists (B VII 3-2 /
  # 3-7), whose redistribution the LfStat declined on 16.10.2026, winners
  # included (see anonymise_restricted_names() in 01b). The restricted twin above
  # keeps them.
  by_lfstat <- combined_cands$state %in% "09" &
    combined_cands$election_date < as.Date("2026-01-01")
  for (cl in intersect(st_personal_cols, names(combined_cands))) {
    combined_cands[[cl]][by_lfstat] <- NA
  }
  by_named_26 <- combined_cands$state %in% "09" & !is.na(combined_cands$candidate_last_name)
  stopifnot(all(combined_cands$is_winner[by_named_26] %in% TRUE))
  cat("  landrat_candidates: withheld the personal fields of", sum(by_lfstat),
      "Bayern rows before 2026 (LfStat registers and candidate lists, winners included)\n")
  # Losing candidates of 2026 elections (and of Gifhorn's Landratswahl of
  # 2025): twin only (Vincent, 2026-12-22; code/shared/restricted_losers_2026.R,
  # also applied in 01b).
  r26 <- restricted_loser_2026(combined_cands)
  for (cl in intersect(st_personal_cols, names(combined_cands))) {
    combined_cands[[cl]][r26] <- NA
  }
  cat("  landrat_candidates: withheld the personal fields of", sum(r26),
      "losing rows of 2026 elections (and Gifhorn 2025)\n")

  cat("Final landrat_candidates rows:", nrow(combined_cands), "\n")
  cat("By state:\n")
  print(combined_cands %>% count(state, state_name))

  write_rds(combined_cands, "data/landrat_elections/final/landrat_candidates.rds", compress = "gz")
  fwrite(combined_cands, "data/landrat_elections/final/landrat_candidates.csv")
  cat("\n✓ Saved landrat_candidates.{rds,csv}\n")
  if (st_full_parse) write_landrat_public(st_data, combined_cands, st_public_file, "15")
  if (bb_full_parse) write_landrat_public(bb_data, combined_cands, bb_public_file, "12",
                                          bb_generic_own_label)
}
