### Clean and combine mayoral election data
# Vincent Heddesheimer
# November 2025
#
# Note: Mayoral elections are available for:
# - Bayern (Bavaria) — 1945-2024
# - NRW (North Rhine-Westphalia) — various years
# - Saarland — 2019-2025
# - Sachsen (Saxony) — 2001-2025
# - Rheinland-Pfalz — 1994-2024 (percentages only, no absolute counts)
# - Niedersachsen (Lower Saxony) — 2019 pilot (PDF extraction)
# - Schleswig-Holstein, Mecklenburg-Vorpommern, Thüringen — see blocks below
# - Baden-Württemberg — last election per Gemeinde as of 31.12.2024
#   (~2016-2024; winner-only, no party; StaLA Bericht B VII 3-j/25)
# - Brandenburg — hauptamtliche Bürgermeister-/OB-wahlen of amtsfreie Gemeinden +
#   kreisfreie Städte, 2010-2026 (with party; Landeswahlleiter workbook supplied
#   on request, merged with the older portal scrape), plus 1993-2008 and the
#   ehrenamtliche Bürgermeister 1998-2024 from the Statistische Berichte B VII 3-6
#   (mostly winner-only)
# - Sachsen-Anhalt — Bürgermeister-/OB-wahlen 2024-2026 (with party;
#   Landeswahlleiter portal scrape)
# - Hessen — most recent Direktwahl per Gemeinde/Landkreis (~2017-2024; winner +
#   party + gender + Wahlvorschlag 1; StaLA report B VII m Direktwahlen)
#
# Data covers different time periods for each state

rm(list = ls())
gc()

# Load libraries
pacman::p_load(
  tidyverse,
  readxl,
  data.table,
  lubridate,
  conflicted,
  here,
  pdftools
)

conflict_prefer("filter", "dplyr")
conflict_prefer("select", "dplyr")
conflict_prefer("year", "lubridate")

# Set working directory
setwd(here::here())

# Disallow scientific notation
options(scipen = 999)

# Helper function to pad AGS codes
pad_zero_conditional <- function(x, n, pad = "0") {
  x <- as.character(x)
  x[nchar(x) < n] <- paste0(pad, x[nchar(x) < n])
  return(x)
}

# Flag non-decisive Bayern rounds — i.e. rounds that did NOT seat the mayor and
# are superseded by a later valid round. The Bayern "Wahlen seit 1945" source
# records each of these as its own dated row, which would otherwise stand as a
# spurious completed election with its own "winner". Two cases:
#   (A) annulled rounds: Wahlart contains "ungültig" (Hauptwahl/Stichwahl ungültig).
#   (B) a Hauptwahl that did NOT seat a mayor — no absolute majority
#       (winner_voteshare < 0.5), NOT resolved by a Stichwahl within 60 days, and
#       followed by a repeat Hauptwahl (Neuwahl) for the same office within 250
#       days. This covers a failed first attempt and the early-postwar multi-ballot
#       council elections (only the final ballot seated the person).
# The majority test is essential: it separates a FAILED first round (<50%, repeated)
# from a by-election whose predecessor was duly ELECTED (>=50%, seated, then left
# office) — without it, ~60 legitimate >=50% Hauptwahlen followed by a later
# by-election within months would be wrongly flagged. The "completed by Stichwahl"
# test likewise spares the normal first round of a runoff cycle.
# Rows are KEPT (never dropped), so no election is lost — the flag simply lets
# users exclude precursor rounds. The mayor_panel is already correct (it excludes
# "ungültig" rows and dedups by Amtsantritt), so it is unaffected. Returns a
# logical vector aligned to the inputs; non-Bayern callers default it to FALSE.
compute_flag_superseded <- function(ags, election_type, election_date, round, wahlart,
                                    winner_voteshare) {
  d <- data.table::data.table(
    .i = seq_along(ags),
    ags = as.character(ags),
    etype = as.character(election_type),
    dt = as.Date(election_date),
    rnd = as.character(round),
    wa = as.character(wahlart),
    wv = as.numeric(winner_voteshare)
  )
  d[, annulled := !is.na(wa) & grepl("ungültig", wa, ignore.case = TRUE)]
  d[, `:=`(has_later_hw = FALSE, completed_by_sw = FALSE)]
  d[, `:=`(
    has_later_hw = vapply(seq_len(.N),
      function(k) any(rnd == "hauptwahl" & dt > dt[k] & dt <= dt[k] + 250, na.rm = TRUE),
      logical(1)),
    completed_by_sw = vapply(seq_len(.N),
      function(k) any(rnd == "stichwahl" & dt > dt[k] & dt - dt[k] < 60, na.rm = TRUE),
      logical(1))
  ), by = .(ags, etype)]
  d[, superseded_hw := rnd == "hauptwahl" & !is.na(wv) & wv < 0.5 &
                       has_later_hw & !completed_by_sw]
  d[order(.i), annulled | superseded_hw]
}

# ----------------------------------------------------------------------------
# Bayern office classifier — DUPLICATED VERBATIM in 01b_mayoral_candidates.R.
# KEEP THE TWO COPIES IN SYNC (same convention as compute_flag_superseded above).
# ----------------------------------------------------------------------------
# The "Wahlen seit 1945" sheet leaves Amtstitel BLANK on many non-decisive rounds.
# A bare `TRUE ~ "Bürgermeisterwahl"` default therefore filed 125 Landrat rounds
# in the mayoral dataset (where they are also MISSING from landrat_unharm, which
# orphaned 119 of 148 Bayern Landrat runoffs) and typed the Hauptwahl of 129
# Oberbürgermeister cycles as an ordinary Bürgermeisterwahl.
# Two independent discriminators fill the blanks:
#   (1) THE AGS, at Kreis level. An 8-digit AGS ending in "000" is a Kreis: in
#       Bayern that is either one of the 25 kreisfreie Städte (Oberbürgermeister)
#       or a Landkreis (Landrat). The discriminator is clean — all 1,222
#       Landkreis-AGS rows in the raw sheet are Landrat elections and NOT ONE
#       carries a mayoral Amtstitel.
#   (2) THE COMPANION ROUND, below Kreis level. The ~57 blank rows sitting on a
#       Große-Kreisstadt AGS are the first round of a cycle whose Stichwahl two
#       weeks later IS labelled "Oberbürgermeister*in" — take the office from the
#       labelled round of the same election (same AGS, within 120 days).
# Anything still unresolved stays a Bürgermeisterwahl, as before.
BY_KREISFREIE_KREIS <- c(
  "09161", "09162", "09163",                              # Oberbayern
  "09261", "09262", "09263",                              # Niederbayern
  "09361", "09362", "09363",                              # Oberpfalz
  "09461", "09462", "09463", "09464",                     # Oberfranken
  "09561", "09562", "09563", "09564", "09565",            # Mittelfranken
  "09661", "09662", "09663",                              # Unterfranken
  "09761", "09762", "09763", "09764"                      # Schwaben
)

classify_bayern_office <- function(ags, amtstitel, election_date) {
  ags <- as.character(ags)
  dt  <- as.Date(election_date)

  # Office as stated by the source, NA where Amtstitel is blank
  titled <- dplyr::case_when(
    grepl("^Landrat|^Landrät", amtstitel)                 ~ "Landratswahl",
    grepl("^Oberbürgermeister", amtstitel)                ~ "Oberbürgermeisterwahl",
    !is.na(amtstitel) & nzchar(trimws(amtstitel))         ~ "Bürgermeisterwahl",
    TRUE                                                  ~ NA_character_
  )

  # (1) Kreis-level AGS
  kreis_level <- !is.na(ags) & nchar(ags) == 8 & substr(ags, 6, 8) == "000"
  from_ags <- ifelse(!kreis_level, NA_character_,
                     ifelse(substr(ags, 1, 5) %in% BY_KREISFREIE_KREIS,
                            "Oberbürgermeisterwahl", "Landratswahl"))
  out <- dplyr::coalesce(titled, from_ags)

  # (2) companion round of the same election
  # (skip NA/blank AGS — those rows are filtered out downstream anyway, and
  #  list[[NA_character_]] is an error, not a miss)
  need <- which(is.na(out) & !is.na(ags) & nzchar(ags))
  if (length(need) > 0) {
    idx_by_ags <- split(seq_along(ags), ags)
    for (i in need) {
      cand <- idx_by_ags[[ags[i]]]
      if (is.null(cand)) next
      cand <- cand[!is.na(titled[cand]) &
                     !is.na(dt[cand]) & !is.na(dt[i]) &
                     abs(as.numeric(dt[cand] - dt[i])) <= 120]
      if (!length(cand)) next
      lv <- unique(titled[cand])
      out[i] <- if ("Oberbürgermeisterwahl" %in% lv) "Oberbürgermeisterwahl" else
                if ("Landratswahl" %in% lv) "Landratswahl" else "Bürgermeisterwahl"
    }
  }

  dplyr::coalesce(out, "Bürgermeisterwahl")
}

# Initialize list to store all state data
all_mayoral_data <- list()

# ============================================================================
# BAYERN (Bavaria)
# ============================================================================

cat("\n=== Processing Bayern mayoral elections ===\n")

bayern_file <- "data/mayoral_elections/raw/bayern/20251114_Wahlen_seit_1945.xlsx"

# Read Bayern data
bayern_raw <- read_excel(bayern_file, sheet = "20251114_bewerberRBZ1-7") %>%
  as.data.table()
source("code/mayoral_elections/by_source_duplicates.R")
source("code/shared/restricted_losers_2026.R")  # pc26_source(): tracked copies of tables naming 2026 losers
bayern_raw <- drop_by_source_duplicates(bayern_raw)

# Clean Bayern data
bayern_clean <- bayern_raw %>%
  # Filter out rows with missing key information
  filter(!is.na(Gemeindeschlüssel), !is.na(`Tag der Wahl`)) %>%
  mutate(
    # Create AGS (8 digits) - Gemeindeschlüssel is typically 6 digits for cities
    # Bayern state code is 09, so AGS = 09 + Gemeindeschlüssel (padded to 6 digits) + 00
    gemeindeschluessel_char = as.character(Gemeindeschlüssel),
    gemeindeschluessel_padded = str_pad(gemeindeschluessel_char, width = 6, side = "left", pad = "0"),
    ags = paste0("09", gemeindeschluessel_padded),
    # Extract election date
    election_date = as.Date(`Tag der Wahl`),
    election_year = lubridate::year(election_date),
    # Basic election info
    state = "09",  # Bayern state code
    state_name = "Bayern",
    # Classify by the source's own Amtstitel column, falling back to the AGS and
    # to the companion round where Amtstitel is blank — see
    # classify_bayern_office() above and
    # docs/mayoral_elections_known_issues.md §14.
    election_type = classify_bayern_office(ags, Amtstitel, election_date),
    # Voter information
    eligible_voters = as.numeric(Stimmberechtigte),
    number_voters = as.numeric(Wähler),
    valid_votes = as.numeric(`Gültige Stimmen`),
    invalid_votes = as.numeric(`ungültige Stimmen`),
    turnout = ifelse(!is.na(eligible_voters) & eligible_voters > 0,
                    number_voters / eligible_voters, NA),
    # Round: Wahlart distinguishes "erster Wahlgang" from "Stichwahl"
    round = case_when(
      Wahlart %in% c("Stichwahl", "Stichwahl ungültig", "Losentscheid") ~ "stichwahl",
      TRUE ~ "hauptwahl"  # "erster Wahlgang", "Hauptwahl ungültig", NA
    )
  ) %>%
  # Extract winner information
  mutate(
    winner_party = `Wahlvorschlag Wahlgewinner`,
    winner_votes = as.numeric(`gültige Stimmen Wahlgewinner`),
    winner_voteshare = ifelse(!is.na(valid_votes) & valid_votes > 0,
                             winner_votes / valid_votes, NA)
  ) %>%
  # Flag annulled / superseded precursor rounds (see compute_flag_superseded)
  mutate(
    flag_superseded = compute_flag_superseded(ags, election_type, election_date,
                                              round, Wahlart, winner_voteshare)
  ) %>%
  # Extract candidate information (up to 14 candidates)
  mutate(
    candidate_2_party = `Wahlvorschlag Bewerber 2`,
    candidate_2_votes = as.numeric(`gültige Stimmen Bewerber 2`),
    candidate_3_party = `Wahlvorschlag Bewerber 3`,
    candidate_3_votes = as.numeric(`gültige Stimmen Bewerber 3`),
    candidate_4_party = `Wahlvorschlag Bewerber 4`,
    candidate_4_votes = as.numeric(`gültige Stimmen Bewerber 4`),
    candidate_5_party = `Wahlvorschlag Bewerber 5`,
    candidate_5_votes = as.numeric(`gültige Stimmen Bewerber 5`)
  ) %>%
  # Select relevant columns
  select(
    ags, ags_name = Gemeindename, state, state_name, election_year, election_date,
    election_type, round, eligible_voters, number_voters, valid_votes, invalid_votes,
    turnout, winner_party, winner_votes, winner_voteshare, flag_superseded
  ) %>%
  # Filter out rows with missing AGS
  filter(!is.na(ags), nchar(ags) == 8)

cat("Bayern: Processed", nrow(bayern_clean), "elections (",
    sum(bayern_clean$flag_superseded), "flagged superseded )\n")
all_mayoral_data[["bayern"]] <- bayern_clean

# ============================================================================
# NRW (North Rhine-Westphalia)
# ============================================================================

cat("\n=== Processing NRW mayoral elections ===\n")

# Find NRW files - handle special characters in filename
nrw_all_files <- list.files("data/mayoral_elections/raw/nrw/",
                             pattern = "\\.xlsx$",
                             full.names = TRUE,
                             ignore.case = TRUE)
# BM files = Bürgermeisterwahlen (kreisangehörige Gemeinden), skip 2 header rows
nrw_bm_files <- nrw_all_files[grepl("B.*rgermeisterwahlen", basename(nrw_all_files), ignore.case = TRUE) &
                                !grepl("Oberb.*rgermeister", basename(nrw_all_files), ignore.case = TRUE)]
# OB files = Oberbürgermeister-Landratswahlen (kreisfreie Städte + Kreise), skip 3 header rows
nrw_ob_files <- nrw_all_files[grepl("Oberb.*rgermeister", basename(nrw_all_files), ignore.case = TRUE)]

cat("Found", length(nrw_bm_files), "NRW BM files,", length(nrw_ob_files), "NRW OB files\n")
for (f in c(nrw_bm_files, nrw_ob_files)) cat("  -", basename(f), "\n")

# Helper function to process a single NRW Excel file (works for both BM and OB)
# Both file types have the same column structure:
# col1=GKZ, col2=Gemeinde, col3=Datum, col4=Wahlberechtigte, col5=Wähler,
# col6=Ungültige, col7=Gültige, then repeating 3-col candidate blocks (Name, Wahlvorschlag, Stimmen)
process_nrw_file <- function(file, skip_rows, default_election_type) {
  election_year <- as.numeric(str_extract(basename(file), "\\d{4}"))

  nrw_raw <- read_excel(file, sheet = 1, skip = skip_rows, col_names = FALSE) %>%
    as.data.table()

  # Filter out any remaining header rows
  nrw_raw <- nrw_raw %>%
    filter(!grepl("GKZ|Gemeinde|Kreis", as.character(.[[1]]), ignore.case = TRUE))

  if (ncol(nrw_raw) < 10) return(NULL)

  # Reshape: each candidate is a 3-column block starting at column 8
  # Fixed columns: 1-7 (GKZ, Gemeinde, Datum, Wahlberechtigte, Wähler, Ungültige, Gültige)
  # Candidate blocks: cols 8-10, 11-13, 14-16, ... (Name, Wahlvorschlag, Stimmen)
  n_cand_cols <- ncol(nrw_raw) - 7
  n_candidates <- n_cand_cols %/% 3

  # Build long-format: one row per municipality-candidate
  cand_list <- list()
  for (i in seq_len(n_candidates)) {
    start_col <- 7 + (i - 1) * 3 + 1
    if (start_col + 2 > ncol(nrw_raw)) break
    cand_df <- nrw_raw[, c(1:7, start_col, start_col + 1, start_col + 2), with = FALSE]
    names(cand_df) <- c("gkz", "gemeinde", "datum", "wahlberechtigte", "waehler",
                         "ungueltige", "gueltige", "name", "wahlvorschlag", "stimmen")
    cand_list[[i]] <- cand_df
  }
  nrw_long <- bind_rows(cand_list)

  nrw_clean <- nrw_long %>%
    mutate(
      gkz = as.character(gkz),
      gemeinde = as.character(gemeinde),
      datum = as.character(datum),
      wahlberechtigte = as.numeric(wahlberechtigte),
      waehler = as.numeric(waehler),
      ungueltige = as.numeric(ungueltige),
      gueltige = as.numeric(gueltige),
      name = as.character(name),
      wahlvorschlag = as.character(wahlvorschlag),
      stimmen = as.numeric(stimmen)
    ) %>%
    filter(!is.na(gkz),
           !grepl("GKZ|Gemeinde|Kreis", gkz, ignore.case = TRUE),
           grepl("^[0-9]+$", gsub("[^0-9]", "", gkz)),
           nchar(gsub("[^0-9]", "", gkz)) >= 4,
           !is.na(stimmen))

  if (nrow(nrw_clean) == 0) return(NULL)

  # Default date from filename
  date_from_title <- str_extract(basename(file), "\\d{2}\\.\\d{2}\\.\\d{4}")
  default_date <- if (!is.na(date_from_title)) {
    as.Date(date_from_title, format = "%d.%m.%Y")
  } else {
    as.Date(paste0(election_year, "-01-01"))
  }

  nrw_clean <- nrw_clean %>%
    mutate(
      gkz_clean = str_pad(gsub("[^0-9]", "", gkz), width = 6, side = "left", pad = "0"),
      # IT.NRW still lists Aachen under its pre-reform code 313000 in every
      # file. The kreisfreie Stadt was dissolved into the Staedteregion on
      # 21.10.2009 and the city's code has been 05334002 since; 05313000 exists
      # in no crosswalk year after 2008, so the 2014 and 2020 elections were
      # silently dropped at harmonisation and 2025 was published under a code
      # that no longer exists. Recode everything after the reform.
      # (the 2009 election fell on 30 August, before the 21 October reform)
      ags = ifelse(gkz_clean == "313000" & election_year > 2009,
                   "05334002", paste0("05", gkz_clean)),
      state = "05",
      state_name = "Nordrhein-Westfalen",
      # Determine election type from the gemeinde (name) column. The AGS suffix
      # alone is ambiguous in NRW — both kreisfreie Städte and Landkreise have
      # AGS ending in "000". Use the source's own naming convention:
      #   "Krfr. Stadt X" / "Kreisfreie Stadt X" → Oberbürgermeisterwahl
      #   "Kreis X" / "Rhein-Erft-Kreis" / "Hochsauerlandkreis" / "Städteregion X" → Landratswahl
      election_type = case_when(
        default_election_type == "Bürgermeisterwahl" ~ "Bürgermeisterwahl",
        grepl("^Kreis |[Kk]reis$|-Kreis|, Kreis|Städteregion|Stadtregion", gemeinde) ~ "Landratswahl",
        grepl("Stadt", gemeinde) ~ "Oberbürgermeisterwahl",
        TRUE ~ "Oberbürgermeisterwahl"
      ),
      # Parse date — datum may be Excel numeric serial or text
      datum_num = suppressWarnings(as.numeric(datum)),
      datum_text = suppressWarnings(as.Date(datum, format = "%d.%m.%Y")),
      election_date = as.Date(case_when(
        !is.na(datum_num) & datum_num > 30000 & datum_num < 60000 ~
          as.character(as.Date(datum_num, origin = "1899-12-30")),
        !is.na(datum_text) ~ as.character(datum_text),
        TRUE ~ as.character(default_date)
      )),
      # Derive election_year from parsed date (not filename) — files may contain
      # rows from multiple years (e.g. 2025 OB file includes 2020 runoff rows)
      election_year = year(election_date)
    )

  # IT.NRW data error: in `KW 2025 Oberbürgermeister-Landratswahlen.xlsx` every
  # Stichwahl row has cell value 44101 (= 2020-09-27) hardcoded in column C
  # instead of 45928 (= 2025-09-28). Verified via direct XML inspection of the
  # source file — the row's vote totals match the 2025 SW (e.g. Düsseldorf
  # Keller 120430 ≠ 2020 SW 118308; Bonn row pairs Déus + Dörner, but Déus
  # only ran in 2025). Patch the dates so the 2025 SW data is usable. Remove
  # this once IT.NRW corrects the source file.
  if (election_year == 2025 && grepl("Oberb", basename(file))) {
    n_patch <- sum(nrw_clean$election_date == as.Date("2020-09-27"), na.rm = TRUE)
    if (n_patch > 0) {
      cat("  IT.NRW 2025 patch:", n_patch, "rows 2020-09-27 → 2025-09-28\n")
      nrw_clean <- nrw_clean %>%
        mutate(
          election_date = if_else(election_date == as.Date("2020-09-27"),
                                  as.Date("2025-09-28"),
                                  election_date),
          election_year = year(election_date)
        )
    }
  }

  nrw_clean <- nrw_clean %>%
    group_by(ags, gemeinde, state, state_name, election_year, election_date, election_type) %>%
    summarise(
      eligible_voters = first(wahlberechtigte),
      valid_votes = first(gueltige),
      invalid_votes = first(ungueltige),
      number_voters = first(waehler),
      turnout = if (!is.na(eligible_voters) && eligible_voters > 0 && !is.na(number_voters)) {
        number_voters / eligible_voters
      } else NA,
      winner_party = wahlvorschlag[which.max(stimmen)],
      winner_votes = max(stimmen, na.rm = TRUE),
      winner_voteshare = if (!is.na(valid_votes) && valid_votes > 0) {
        winner_votes / valid_votes
      } else NA,
      .groups = "drop"
    ) %>%
    mutate(ags_name = gemeinde) %>%
    select(ags, ags_name, state, state_name, election_year, election_date, election_type,
           eligible_voters, number_voters, valid_votes, invalid_votes, turnout,
           winner_party, winner_votes, winner_voteshare)

  return(nrw_clean)
}

nrw_list <- list()

# Process Bürgermeisterwahl files (skip = 2)
for (file in nrw_bm_files) {
  cat("Processing BM:", basename(file), "\n")
  result <- process_nrw_file(file, skip_rows = 2, default_election_type = "Bürgermeisterwahl")
  if (!is.null(result) && nrow(result) > 0) {
    nrw_list[[basename(file)]] <- result
  }
}

# Process Oberbürgermeister-Landratswahl files (skip = 3)
for (file in nrw_ob_files) {
  cat("Processing OB:", basename(file), "\n")
  result <- process_nrw_file(file, skip_rows = 3, default_election_type = "Oberbürgermeisterwahl")
  if (!is.null(result) && nrow(result) > 0) {
    nrw_list[[basename(file)]] <- result
  }
}

# Combine NRW data only if we have data
if (length(nrw_list) > 0 && any(sapply(nrw_list, nrow) > 0)) {
  nrw_combined <- bind_rows(nrw_list) %>%
    # Deduplicate: same election can appear in multiple files (e.g. 2020 runoff
    # rows appear in both the KW 2020 and KW 2025 OB files)
    distinct(ags, election_date, election_type, .keep_all = TRUE) %>%
    # Detect Stichwahl: elections within 60 days for same ags+type form a cycle
    group_by(ags, election_type) %>%
    arrange(election_date) %>%
    mutate(
      date_gap = as.numeric(election_date - lag(election_date)),
      cycle_id = cumsum(is.na(date_gap) | date_gap > 60)
    ) %>%
    group_by(ags, election_type, cycle_id) %>%
    mutate(
      round = ifelse(election_date == min(election_date), "hauptwahl", "stichwahl")
    ) %>%
    ungroup() %>%
    select(-date_gap, -cycle_id) %>%
    arrange(ags, election_year, election_date)
} else {
  nrw_combined <- data.frame(
    ags = character(0), ags_name = character(0), state = character(0),
    state_name = character(0), election_year = numeric(0),
    election_date = as.Date(character(0)), election_type = character(0),
    round = character(0),
    eligible_voters = numeric(0), number_voters = numeric(0),
    valid_votes = numeric(0), invalid_votes = numeric(0), turnout = numeric(0),
    winner_party = character(0), winner_votes = numeric(0),
    winner_voteshare = numeric(0), stringsAsFactors = FALSE
  ) %>% as.data.table()
}

# 1999-2004 (Kommunalwahlen 12.09.1999 and 26.09.2004, by-elections in between)
# from the LDS NRW final reports: nrw_historical_1999_2004.R and the README in
# raw/nrw/historical_1999_2004/. Bürgermeister winner-only (no counts),
# OB/Landrat per round with counts. The IT.NRW workbooks start in 2009.
source("code/mayoral_elections/nrw_historical_1999_2004.R")
nrw_hist <- nrw_hist_rounds()
if (nrow(nrw_combined) > 0 &&
    max(nrw_hist$election_date) >= min(nrw_combined$election_date)) {
  stop("NRW 1999-2004 rounds overlap the IT.NRW workbooks")
}
nrw_combined <- bind_rows(
  as_tibble(nrw_hist) %>% select(all_of(names(nrw_combined))),
  nrw_combined
)
cat("NRW 1999-2004 (LDS final reports):", nrow(nrw_hist), "rounds (",
    sum(nrw_hist$election_type == "Bürgermeisterwahl"), "Bürgermeister winner-only )\n")

cat("NRW: Processed", nrow(nrw_combined), "elections\n")
all_mayoral_data[["nrw"]] <- nrw_combined

# ============================================================================
# SAARLAND
# ============================================================================

cat("\n=== Processing Saarland mayoral elections ===\n")

saarland_file <- "data/mayoral_elections/raw/saarland/Wahldaten_Bürgermeisterwahlen_2019-2025.xlsx"

saarland_raw <- read_excel(saarland_file, sheet = "Erfassung") %>%
  as.data.table()

# The long-format info_type column holds EITHER one of these five election-level
# statistics OR a candidate's Wahlvorschlagsträger. Enumerating the statistics and
# treating everything else as a candidate is the only safe direction: a whitelist
# of party labels (which is what this block used to do) silently drops every
# label not on it. Same vector, same reason, as in 01b_mayoral_candidates.R.
summary_types <- c("Wahlberechtigte", "Wähler/-innen", "Wähler", "Gültige", "Ungültige")

# Clean Saarland data
# The data is in long format: each row is either a summary stat or a party/candidate
saarland_clean <- saarland_raw %>%
  mutate(
    # Create AGS (8 digits)
    # The source AGS column omits the state prefix. Municipalities carry a
    # 5-digit code ("41511" -> 10041511), but the Kreis-level Regionalverband
    # Saarbrücken carries only its 2-digit Kreis code ("41"). Left-padding that
    # to six digits produced 10000041, which is not a valid AGS: for a
    # Kreis-level unit the Kreis code belongs in positions 3-5 with "000" as the
    # municipality part, i.e. 10041000 (matching county_elec_unharm's 10041100
    # and the sibling Landkreise 10042000, 10043000, ...).
    ags = ifelse(
      nchar(as.character(AGS)) <= 3,
      paste0("10", str_pad(as.character(AGS), width = 3, side = "left", pad = "0"), "000"),
      paste0("10", str_pad(as.character(AGS), width = 6, side = "left", pad = "0"))
    ),
    state = "10",  # Saarland state code
    state_name = "Saarland",
    election_year = Wahljahr,
    # Round: Wahlart...3 distinguishes "Bürgermeisterwahl" from "Stichwahl"
    round = case_when(
      `Wahlart...3` == "Stichwahl" ~ "stichwahl",
      TRUE ~ "hauptwahl"
    ),
    # Create election date
    election_date = as.Date(paste(Wahljahr, Monat, Tag, sep = "-")),
    ags_name = `Gemeinde/Kreis`,
    info_type = `Wahlberechtigte/Wähler/Gültige/Ungültige/Partei/Einzelbewerber`,
    value = as.numeric(`Absolute Stimmen`)
  ) %>%
  # Filter out rows with missing AGS
  filter(!is.na(ags), nchar(ags) == 8) %>%
  # An "…abwahl" round is a RECALL referendum (Ja/Nein), not an election. Homburg
  # 10045114 2021-11-28 was being published as a mayoral election won by a party
  # called "Ja" with 75.0% — and entered the panel as a mayor taking office.
  filter(!grepl("abwahl", `Wahlart...3`, ignore.case = TRUE)) %>%
  # Classify the office. Regionalverband Saarbrücken is the SL equivalent of a
  # Landkreis (its head election is the "Regionalvebandsdirektor"). The Wahlart
  # column names the office only on the Hauptwahl rows — runoff rows just say
  # "Stichwahl" — so resolve it per municipality: an Oberbürgermeister-Stadt is
  # one for the whole 2019-2025 window. Without this SL contributed 0 of the
  # ~1,400 Oberbürgermeisterwahl rows the other 11 states supply.
  group_by(ags) %>%
  mutate(
    election_type = case_when(
      grepl("Regionalverband", ags_name) ~ "Landratswahl",
      any(grepl("Oberbürgermeister", `Wahlart...3`)) ~ "Oberbürgermeisterwahl",
      TRUE ~ "Bürgermeisterwahl"
    )
  ) %>%
  ungroup() %>%
  # Group by municipality and election
  group_by(ags, ags_name, state, state_name, election_year, election_date, election_type, round) %>%
  summarise(
    # Extract summary statistics
    eligible_voters = value[info_type == "Wahlberechtigte"][1],
    number_voters = value[info_type %in% c("Wähler/-innen", "Wähler")][1],
    invalid_votes = value[info_type == "Ungültige"][1],
    valid_votes = value[info_type == "Gültige"][1],
    # Calculate turnout
    turnout = if(!is.na(eligible_voters) && eligible_voters > 0 && !is.na(number_voters)) {
      number_voters / eligible_voters
    } else NA,
    # Get winner (party/candidate with most votes, excluding summary rows).
    # This used to be a 6-label WHITELIST of party names, so the 12 labels
    # outside it (DIE LINKE, Grüne, Freie Wähler, FWG Saarwellingen, WIR BÜRGER
    # Völklingen, GUD Lebach, Einzelbewerberin, ...) were invisible and the
    # published "winner" was the best-placed whitelisted candidate: Völklingen
    # 2024 was recorded as won by the SPD's 4,532 votes when WIR BÜRGER
    # Völklingen polled 5,644, and Saarwellingen 2024 as an Einzelbewerber's
    # 2,220 when FWG Saarwellingen took 3,787 of 7,425 (51.0%) outright.
    party_votes = list(value[!is.na(info_type) & !info_type %in% summary_types]),
    party_names = list(info_type[!is.na(info_type) & !info_type %in% summary_types]),
    .groups = "drop"
  ) %>%
  # Extract winner information
  rowwise() %>%
  mutate(
    winner_idx = if(length(party_votes) > 0 && !all(is.na(party_votes))) {
      which.max(party_votes)
    } else NA,
    winner_party = if(!is.na(winner_idx) && length(party_names) > 0) {
      party_names[winner_idx]
    } else NA,
    winner_votes = if(!is.na(winner_idx) && length(party_votes) > 0) {
      party_votes[winner_idx]
    } else NA,
    winner_voteshare = if(!is.na(winner_votes) && !is.na(valid_votes) && valid_votes > 0) {
      winner_votes / valid_votes
    } else NA
  ) %>%
  ungroup() %>%
  select(ags, ags_name, state, state_name, election_year, election_date, election_type,
         round, eligible_voters, number_voters, valid_votes, invalid_votes, turnout,
         winner_party, winner_votes, winner_voteshare) %>%
  # Remove rows where we don't have valid vote information
  filter(!is.na(valid_votes) | !is.na(eligible_voters))

# 1994-2014 from the Statistisches Landesamt's Monatsheft 5/2004 and
# Einzelschriften 113/118/126 (saarland_historical_1994_2014.R). The inputs are
# gitignored until the office consents to electronic distribution; without them
# this adds nothing.
source("code/mayoral_elections/saarland_historical_1994_2014.R")
if (sl_hist_available()) {
  sl_hist <- sl_hist_rounds()
  if (max(sl_hist$election_date) >= min(saarland_clean$election_date)) {
    stop("Saarland 1994-2014 rounds overlap the 2019-2025 workbook")
  }
  saarland_clean <- bind_rows(as_tibble(sl_hist) %>% select(all_of(names(saarland_clean))),
                              saarland_clean)
  cat("Saarland 1994-2014 (Monatsheft 5/2004, Einzelschriften 113/118/126):",
      nrow(sl_hist), "rounds\n")
} else {
  cat("Saarland 1994-2014: not added (inputs absent or GERDA_SAARLAND_1994_2014 not set; consent pending)\n")
}

cat("Saarland: Processed", nrow(saarland_clean), "elections\n")
all_mayoral_data[["saarland"]] <- saarland_clean

# ============================================================================
# SACHSEN (Saxony)
# ============================================================================

cat("\n=== Processing Sachsen mayoral elections ===\n")

# 2001-2025 edition (Statistisches Landesamt, downloaded 2026-12-17 from
# wahlen.sachsen.de). Its 2,176 rows of 2001-2024 equal the 2001-2024 edition
# used before, apart from notes on renamed Gemeinden; it adds 39 rounds of 2025.
sachsen_file <- "data/mayoral_elections/raw/sachsen/statistik-sachsen_buergermeisteratlas_2001-2025.xlsx"

# Read Sachsen data - wide format with up to 13 candidates per row
# Columns: Jahr, WG, ORTNR (8-digit AGS), ORTNAME, KW_TERMIN (dd.mm.yyyy),
#   Status (EE=final, VE=runoff required), SIEGER (winner with party in parens),
#   Wahlberechtigte, Wähler, gültige/ungültige Stimmen, 1_Stimmen..13_Stimmen
sachsen_raw <- read_excel(sachsen_file, sheet = "Bürgermeisteratlas", col_names = TRUE) %>%
  as.data.table()

# Winner votes = the HIGHEST candidate vote total in the row (the round's winner /
# front-runner). The "1_Stimmen".."13_Stimmen" columns are candidate SLOTS in ballot
# order, NOT sorted by votes, so column 1 is usually NOT the winner. Take the row max.
.stimmen_cols <- intersect(paste0(1:13, "_Stimmen"), names(sachsen_raw))
sachsen_raw[, .winmax := suppressWarnings(
  do.call(pmax, c(lapply(.SD, as.numeric), list(na.rm = TRUE)))), .SDcols = .stimmen_cols]
sachsen_raw[is.infinite(.winmax), .winmax := NA_real_]

sachsen_clean <- sachsen_raw %>%
  filter(!is.na(ORTNR)) %>%
  mutate(
    ags = as.character(ORTNR),  # Already 8-digit with state prefix 14
    ags_name = ORTNAME,
    state = "14",
    state_name = "Sachsen",
    election_year = as.numeric(Jahr),
    election_date = dmy(KW_TERMIN),
    # The workbook's own KW_OB column (documented on its Erklärung_Legende
    # sheet: J = Oberbürgermeister, N = Bürgermeister) — 273 J rows across 96
    # ORTNR, i.e. the kreisfreie Städte PLUS the Großen Kreisstädte, the same
    # convention BW (96 GKS) and BY (Amtstitel) already follow. Hard-coding
    # "Bürgermeisterwahl" made Sachsen contribute 0 Oberbürgermeisterwahl rows
    # while 11 other states supply ~1,400. Do NOT substitute an
    # AGS-ends-in-"000" rule: it catches only 31 of the 273 rows and is static,
    # while Radeberg, Geithain, Torgau and Klingenthal switch J<->N over the
    # period as they gain or lose Große-Kreisstadt status.
    election_type = ifelse(!is.na(KW_OB) & KW_OB == "J",
                           "Oberbürgermeisterwahl", "Bürgermeisterwahl"),
    eligible_voters = as.numeric(Wahlberechtigte),
    number_voters = as.numeric(`Wähler`),
    valid_votes = as.numeric(`gültige Stimmen`),
    invalid_votes = as.numeric(`ungültige Stimmen`),
    turnout = ifelse(!is.na(eligible_voters) & eligible_voters > 0,
                     number_voters / eligible_voters, NA),
    # Parse winner party from SIEGER column: "Name (Party)" -> "Party"
    # For VE rows (runoff required), SIEGER = "2. Wahlgang erforderlich"
    winner_party = case_when(
      Status == "VE" ~ NA_character_,  # First round requiring runoff — no winner yet
      TRUE ~ str_extract(SIEGER, "\\(([^)]+)\\)", group = 1)
    ),
    # Winner votes = highest candidate vote total in the round (see .winmax above).
    winner_votes = as.numeric(.winmax),
    winner_voteshare = ifelse(!is.na(valid_votes) & valid_votes > 0 & !is.na(winner_votes),
                              winner_votes / valid_votes, NA),
    # Keep Status for round detection
    status_raw = Status
  ) %>%
  select(
    ags, ags_name, state, state_name, election_year, election_date,
    election_type, eligible_voters, number_voters, valid_votes, invalid_votes,
    turnout, winner_party, winner_votes, winner_voteshare, status_raw
  )

# Detect round from Status: VE = first round (runoff needed), EE = final result
# Every VE row has a matching EE row 14–28 days later for the same municipality
ve_dates <- sachsen_clean %>%
  filter(status_raw == "VE") %>%
  select(ags, ve_date = election_date)

# For each EE row, check if there's a VE row for same municipality within 7–35 days before
ee_has_ve <- sachsen_clean %>%
  filter(status_raw == "EE") %>%
  select(ags, election_date) %>%
  left_join(ve_dates, by = "ags", relationship = "many-to-many") %>%
  mutate(gap = as.numeric(election_date - ve_date)) %>%
  filter(gap > 0, gap < 60) %>%
  distinct(ags, election_date) %>%
  mutate(is_stichwahl_ee = TRUE)

sachsen_clean <- sachsen_clean %>%
  left_join(ee_has_ve, by = c("ags", "election_date")) %>%
  mutate(
    round = case_when(
      status_raw == "VE" ~ "hauptwahl",
      is_stichwahl_ee == TRUE ~ "stichwahl",
      TRUE ~ "hauptwahl"  # Standalone EE = won outright in first round
    )
  ) %>%
  select(-status_raw, -is_stichwahl_ee)

# 2026 OB elections of Große Kreisstädte not yet in the atlas (sn_ob_2026.R)
source("code/mayoral_elections/sn_ob_2026.R")
sn26_u <- sn26_unharm_rows()
if (any(sachsen_clean$ags %in% sn26_u$ags & sachsen_clean$election_year >= 2026)) {
  stop("Sachsen 2026: the atlas now holds 2026 elections of the transcribed ",
       "cities; drop the rows of sn_ob_2026.R that it covers")
}
cat("Sachsen 2026 OB (city result documents):", nrow(sn26_u), "rounds\n")
sachsen_clean <- bind_rows(sachsen_clean, sn26_u)

cat("Sachsen: Processed", nrow(sachsen_clean), "elections\n")
cat("  Years:", paste(range(sachsen_clean$election_year, na.rm = TRUE), collapse = "-"), "\n")
cat("  Status: EE =", sum(sachsen_raw$Status == "EE"), ", VE =", sum(sachsen_raw$Status == "VE"), "\n")
all_mayoral_data[["sachsen"]] <- sachsen_clean

# ============================================================================
# RHEINLAND-PFALZ (Rhineland-Palatinate)
# ============================================================================

cat("\n=== Processing Rheinland-Pfalz mayoral elections ===\n")

# The 2025 edition of the StaLA workbook is the base; the 2026 edition adds the
# elections it lacks, and pinned cell corrections fix its known errors (see
# rlp_direktwahlen.R, shared with 01b).
source("code/mayoral_elections/rlp_direktwahlen.R")
rlp_file <- RLP_FILE_2025

# RLP has 4 sheets with different municipality types and code formats.
# All sheets share a multi-row-per-election format: row 1 = election info + first/winner
# candidate, subsequent rows = other candidates (same election, empty Wahltag).
# Data has ONLY percentages (no absolute vote counts).
# Headers are in rows 1-4; data starts at row 5 (skip = 4).

# Helper function to process one RLP sheet
# Column positions vary slightly by sheet type (see mappings below).
process_rlp_sheet <- function(rlp_file, sheet_name, sheet_type) {

  # Column mapping depends on sheet type:
  # Landräte (12 relevant cols): 1=Wahltag, 2=Stichwahltag, 3=Schlüssel(numeric),
  #   4=Name, 5=Partei, 6=Kandidatname, 7=Ergebnis%HW, 8=Ergebnis%SW,
  #   9=Wahlbeteiligung%HW, 10=Wahlbeteiligung%SW
  # OB Krfr.Städte (13 cols): 1=Wahltag, 2=Stichwahltag, 3=Schlüssel(char 8-digit),
  #   4=Stadt, 5=Partei, 6=Kandidatname, 7=Geschlecht, 8=Ergebnis%HW,
  #   9=Ergebnis%SW, 10=Wahlbeteiligung%HW, 11=Wahlbeteiligung%SW
  # VG + Vfr.Gemeinden (14 cols): 1=Wahltag, 2=Stichwahltag, 3=Schlüssel(char),
  #   4=Name, 5=WVT/Partei, 6=Nachname, 7=Vorname, 8=Geschlecht,
  #   9=Ergebnis%HW, 10=Ergebnis%SW, 11=Wahlbeteiligung%HW, 12=Wahlbeteiligung%SW

  if (sheet_type == "landraete") {
    col_wahltag <- 1; col_stichwahltag <- 2; col_schluessel <- 3; col_name <- 4
    col_partei <- 5; col_kandidat <- 6; col_ergebnis_hw <- 7; col_ergebnis_sw <- 8
    col_beteiligung_hw <- 9; col_beteiligung_sw <- 10
  } else if (sheet_type == "ob") {
    col_wahltag <- 1; col_stichwahltag <- 2; col_schluessel <- 3; col_name <- 4
    col_partei <- 5; col_kandidat <- 6; col_ergebnis_hw <- 8; col_ergebnis_sw <- 9
    col_beteiligung_hw <- 10; col_beteiligung_sw <- 11
  } else {
    # VG and Vfr.Gemeinden
    col_wahltag <- 1; col_stichwahltag <- 2; col_schluessel <- 3; col_name <- 4
    col_partei <- 5; col_kandidat <- 6; col_ergebnis_hw <- 9; col_ergebnis_sw <- 10
    col_beteiligung_hw <- 11; col_beteiligung_sw <- 12
  }

  raw <- rlp_read_sheet(sheet_name, list(
    wahltag = col_wahltag, stichwahltag = col_stichwahltag, schluessel = col_schluessel,
    kandidat = col_kandidat, ergebnis_hw = col_ergebnis_hw, ergebnis_sw = col_ergebnis_sw))

  # Remove completely blank rows
  raw <- raw[!apply(raw, 1, function(x) all(is.na(x))), ]

  if (nrow(raw) == 0) return(NULL)

  # Assign a group ID: each row with a Schlüssel starts a new election group.
  # Group on the SCHLÜSSEL, not on the Wahltag: grouping on
  # cumsum(!is.na(Wahltag)) merged the eight Verbandsgemeinde elections whose
  # Wahltag read as NA into the group before them, and the loop kept only the
  # first (Altenahr, Treis-Karden, Rheinböllen, Monsheim, Wörrstadt, Eisenberg
  # (Pfalz), Altenglan, Landau-Land). Their Wahltag was never missing: the source
  # types it as text ("27.03.2011", with the Landtagswahl), which read_excel()
  # turned into NA, and the fill-down below then dated them 07.11.2010 until
  # October 2026. rlp_read_sheet() now parses those cells; the fill-down stays
  # as a guard and changes nothing.
  raw$group_id <- cumsum(!is.na(raw[[col_schluessel]]))
  fill_down <- function(x) {
    if (all(is.na(x))) return(x)
    i <- cumsum(!is.na(x)); i[i == 0] <- NA_integer_
    x[!is.na(x)][i]
  }
  raw[[col_wahltag]] <- fill_down(raw[[col_wahltag]])
  raw[[col_stichwahltag]] <- fill_down(raw[[col_stichwahltag]])

  # For each group, the first row is the winner (or leading candidate for Hauptwahl)
  results_list <- list()

  for (gid in unique(raw$group_id)) {
    group <- raw[raw$group_id == gid, ]
    first_row <- group[1, ]

    wahltag <- as.Date(first_row[[col_wahltag]])
    stichwahltag <- as.Date(first_row[[col_stichwahltag]])
    schluessel <- as.character(first_row[[col_schluessel]])
    ort_name <- as.character(first_row[[col_name]])

    if (is.na(schluessel)) next

    # The Hauptwahl row must report the HAUPTWAHL's LEADER, not the eventual
    # winner. The source lists the eventual winner FIRST, whatever his first-round
    # placing, so first_row[[col_ergebnis_hw]] is often the RUNNER-UP's share (54
    # groups; in 53 of them the eventual winner then took the Stichwahl). The
    # 54th, VG Leiningerland 2025-06-15, had no Stichwahl: the source lists Krauß
    # (SPD) first but swaps the two shares, so this rule seated Rüttger (CDU)
    # until the official result (Krauß 53.43 %) was pinned in
    # metadata/rlp_source_corrections.csv on 2026-10-12.
    hw_shares <- suppressWarnings(as.numeric(group[[col_ergebnis_hw]]))
    lead_idx <- if (any(!is.na(hw_shares))) which.max(hw_shares) else 1L
    lead_row <- group[lead_idx, ]

    winner_partei_hw <- as.character(lead_row[[col_partei]])
    winner_name_hw <- as.character(lead_row[[col_kandidat]])
    winner_ergebnis_hw <- as.numeric(lead_row[[col_ergebnis_hw]])
    beteiligung_hw <- as.numeric(first_row[[col_beteiligung_hw]])

    # Hauptwahl row
    results_list[[length(results_list) + 1]] <- data.frame(
      wahltag = wahltag,
      schluessel = schluessel,
      ort_name = ort_name,
      winner_party = winner_partei_hw,
      winner_voteshare = winner_ergebnis_hw / 100,  # Convert % to proportion
      turnout = beteiligung_hw / 100,
      is_stichwahl = FALSE,
      stringsAsFactors = FALSE
    )

    # Stichwahl row. Here the FIRST row IS the right one: the source lists the
    # eventual winner first and puts his runoff share in col_ergebnis_sw.
    winner_partei_sw <- as.character(first_row[[col_partei]])
    winner_ergebnis_sw <- as.numeric(first_row[[col_ergebnis_sw]])
    beteiligung_sw <- as.numeric(first_row[[col_beteiligung_sw]])

    if (!is.na(winner_ergebnis_sw) & !is.na(stichwahltag)) {
      results_list[[length(results_list) + 1]] <- data.frame(
        wahltag = stichwahltag,
        schluessel = schluessel,
        ort_name = ort_name,
        winner_party = winner_partei_sw,   # the Stichwahl winner
        winner_voteshare = winner_ergebnis_sw / 100,
        turnout = beteiligung_sw / 100,
        is_stichwahl = TRUE,
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(results_list) == 0) return(NULL)

  result <- bind_rows(results_list) %>%
    mutate(
      election_date = wahltag,
      election_year = lubridate::year(election_date)
    )

  return(result)
}

# Process each sheet
rlp_landraete <- process_rlp_sheet(rlp_file, "Landräte", "landraete")
rlp_ob <- process_rlp_sheet(rlp_file, "Oberbürgermeister Krfr.Städte", "ob")
rlp_vg <- process_rlp_sheet(rlp_file, "Bürgermeister Verbandsgemeinden", "vg")
rlp_vfr <- process_rlp_sheet(rlp_file, "Bürgermeister Vfr.Gemeinden", "vfr")

cat("  Landräte:", nrow(rlp_landraete), "rows\n")
cat("  OB Krfr.Städte:", nrow(rlp_ob), "rows\n")
cat("  VG:", nrow(rlp_vg), "rows\n")
cat("  Vfr.Gemeinden:", nrow(rlp_vfr), "rows\n")

# Map Schlüsselnummer to AGS for each sheet type
# Landräte: 3-digit county code → "07" + pad(code, 3) + "000"
if (!is.null(rlp_landraete)) {
  rlp_landraete <- rlp_landraete %>%
    mutate(
      ags = paste0("07", str_pad(schluessel, width = 3, side = "left", pad = "0"), "000"),
      election_type = "Landratswahl"
    )
}

# OB Krfr.Städte: 8-digit code (e.g., 11100000 = Koblenz) → "07" + substr(1,3) + "000"
if (!is.null(rlp_ob)) {
  rlp_ob <- rlp_ob %>%
    mutate(
      ags = paste0("07", substr(schluessel, 1, 3), "000"),
      election_type = "Oberbürgermeisterwahl"
    )
}

# VG: 5-6 digit VG-level code — not a municipality, store as VG election type
# VG codes (e.g. 13203) are Verbandsgemeinde identifiers, not AGS
# Map to 8-digit pseudo-AGS: "07" + pad left to 6 digits
if (!is.null(rlp_vg)) {
  rlp_vg <- rlp_vg %>%
    mutate(
      schluessel_clean = gsub("\\s", "", schluessel),
      ags = paste0("07", str_pad(schluessel_clean, width = 6, side = "left", pad = "0")),
      election_type = "VG-Bürgermeisterwahl"
    ) %>%
    select(-schluessel_clean)
}

# Vfr.Gemeinden: codes may have spaces (e.g. "231 00 134"), 8-10 chars
# Pattern: first 3 digits = county, last 3 digits = municipality
# Strip spaces first, then: "07" + first 3 digits + last 3 digits
if (!is.null(rlp_vfr)) {
  rlp_vfr <- rlp_vfr %>%
    mutate(
      schluessel_clean = gsub("\\s", "", schluessel),
      ags = paste0("07",
                   substr(schluessel_clean, 1, 3),
                   substr(schluessel_clean, nchar(schluessel_clean) - 2, nchar(schluessel_clean))),
      election_type = "Bürgermeisterwahl"
    ) %>%
    select(-schluessel_clean)
}

# Combine all RLP sheets
rlp_combined <- bind_rows(rlp_landraete, rlp_ob, rlp_vg, rlp_vfr) %>%
  mutate(
    state = "07",
    state_name = "Rheinland-Pfalz",
    ags_name = ort_name,
    # Map is_stichwahl flag to round column
    round = ifelse(is_stichwahl, "stichwahl", "hauptwahl"),
    # RLP only has percentages, no absolute counts
    eligible_voters = NA_real_,
    number_voters = NA_real_,
    valid_votes = NA_real_,
    invalid_votes = NA_real_,
    winner_votes = NA_real_
  ) %>%
  select(
    ags, ags_name, state, state_name, election_year, election_date,
    election_type, round, eligible_voters, number_voters, valid_votes, invalid_votes,
    turnout, winner_party, winner_votes, winner_voteshare
  )

# Elections only the 2026 edition has: the elected person and the share with
# which they were elected. A runoff cycle gets a result-less Hauptwahl row
# (turnout only), as the Brandenburg winner-only runoffs do.
rlp_known <- rlp_combined %>%
  distinct(ags, election_type) %>%
  mutate(office = c("Landratswahl" = "landrat", "Oberbürgermeisterwahl" = "ob",
                    "Bürgermeisterwahl" = "vfr", "VG-Bürgermeisterwahl" = "vg")[election_type])
rlp_add <- rlp_additions_2026(rlp_known)
rlp_add_rows <- bind_rows(
  rlp_add %>% transmute(
    ags, ags_name, state = "07", state_name = "Rheinland-Pfalz",
    election_year = lubridate::year(election_date), election_date, election_type,
    round = "hauptwahl", eligible_voters = NA_real_, number_voters = NA_real_,
    valid_votes = NA_real_, invalid_votes = NA_real_, turnout = turnout_hw / 100,
    winner_party = if_else(runoff, NA_character_, candidate_party), winner_votes = NA_real_,
    winner_voteshare = if_else(runoff, NA_real_, pct / 100)),
  rlp_add %>% filter(runoff) %>% transmute(
    ags, ags_name, state = "07", state_name = "Rheinland-Pfalz",
    election_year = lubridate::year(stichwahl_date), election_date = stichwahl_date, election_type,
    round = "stichwahl", eligible_voters = NA_real_, number_voters = NA_real_,
    valid_votes = NA_real_, invalid_votes = NA_real_, turnout = turnout_sw / 100,
    winner_party = candidate_party, winner_votes = NA_real_, winner_voteshare = pct / 100))
rlp_combined <- bind_rows(rlp_combined, rlp_add_rows)

# Ortsbürgermeister (ehrenamtlich) of 9 June 2024 and the runoffs of 23 June
# 2024 from the Landeswahlleiter's results app (rlp_kw2024_ortsbuergermeister.R,
# shared with 01b; no names). One row per round: the elected person, or in a
# first round that went to a runoff its leader (a tied lead stays NA); a round
# that seated nobody (flag_decisive_round_missing) has no winner.
source("code/mayoral_elections/rlp_kw2024_ortsbuergermeister.R")
rlp_obm <- rlp_kw2024_ortsbuergermeister()
rlp_obm_rounds <- as_tibble(rlp_obm) %>%
  group_by(ags, election_date, round) %>%
  mutate(.pick = if (any(is_winner %in% TRUE)) is_winner %in% TRUE else
           candidate_rank == 1 & sum(candidate_rank == 1) == 1,
         .pick = .pick & !flag_decisive_round_missing) %>%
  summarise(
    ags_name = first(ags_name), state = "07", state_name = "Rheinland-Pfalz",
    election_year = 2024, election_type = first(election_type),
    eligible_voters = as.numeric(first(eligible_voters)),
    number_voters = as.numeric(first(number_voters)),
    valid_votes = as.numeric(first(valid_votes)),
    invalid_votes = as.numeric(first(invalid_votes)),
    turnout = first(turnout),
    winner_party = if (any(.pick)) candidate_party[.pick] else NA_character_,
    winner_votes = if (any(.pick)) as.numeric(candidate_votes[.pick]) else NA_real_,
    winner_voteshare = if (any(.pick)) candidate_voteshare[.pick] else NA_real_,
    .groups = "drop"
  ) %>%
  select(names(rlp_combined))
stopifnot(
  nrow(rlp_obm_rounds) == 1747,
  !any(rlp_obm_rounds$ags %in% rlp_combined$ags[rlp_combined$election_year == 2024])
)
rlp_combined <- bind_rows(rlp_combined, rlp_obm_rounds)
stopifnot(!anyDuplicated(rlp_combined[c("ags", "election_date", "round")]))

cat("RLP: Processed", nrow(rlp_combined), "elections total\n")
cat("  Years:", paste(range(rlp_combined$election_year, na.rm = TRUE), collapse = "-"), "\n")
cat("  By type:\n")
print(table(rlp_combined$election_type))
all_mayoral_data[["rlp"]] <- rlp_combined

# ============================================================================
# NIEDERSACHSEN (Lower Saxony) - All years (2006-2025)
# ============================================================================

cat("\n=== Processing Niedersachsen mayoral elections (2006-2026) ===\n")

ns_base <- "data/mayoral_elections/raw/niedersachsen/Direktwahlen in Niedersachsen 2006-2025"
# 2026 Landrat/OB (LSN Hauptwahl + portal runoffs) and Gifhorn 2025
source("code/mayoral_elections/ni_2026.R")

if (requireNamespace("pdftools", quietly = TRUE)) {

  # --------------------------------------------------------------------------
  # Party name mapping for 2006 (full names → abbreviations)
  # --------------------------------------------------------------------------
  ns_party_map_2006 <- c(
    "Christlich Demokratische Union Deutschlands" = "CDU",
    "Sozialdemokratische Partei Deutschlands" = "SPD",
    "BÜNDNIS 90/DIE GRÜNEN" = "GRÜNE",
    "B\u00dcNDNIS 90/DIE GR\u00dcNEN" = "GRÜNE",
    "Die Linkspartei." = "LINKE",
    "Freie Demokratische Partei" = "FDP",
    "Einzelwahlvorschlag" = "EB"
  )

  # A page is a Samtgemeinde election only if its HEADING (the text above
  # "Schlüssel:") names the Samtgemeindebürgermeister, or its key is a
  # Samtgemeinde key (Kreis + 4nn: SG Wathlingen 2014 is headed plain
  # "Bürgermeister/Bürgermeisterin"). Testing the whole page also matched a
  # candidate's Beruf (Stuhr 2019: Holle, Frank, "Samtgemeindebürgermeister")
  # and typed four town elections as SG-Bürgermeisterwahl, which the panel
  # drops: Bad Fallingbostel 2006, Stuhr and Cuxhaven 2019, Rotenburg (Wümme)
  # 2021.
  ns_is_sg_page <- function(page, schluessel) {
    head <- sub("(?s)Schlüssel:.*$", "", page, perl = TRUE)
    grepl("Samtgemeindebürgermeister", head) |
      (grepl("Samtgemeindebürgermeister", page) & grepl("^\\d{3}4\\d{2}$", schluessel))
  }

  # --------------------------------------------------------------------------
  # Standard page parser (works for 2011, 2014, 2016, 2019, 2021, 2024, 2025
  # and 2006 with german_nums=TRUE)
  # --------------------------------------------------------------------------
  parse_ns_standard_page <- function(page, election_year, election_date,
                                     german_nums = FALSE) {

    # Extract Schlüssel (key identifier)
    schluessel <- str_extract(page, "Schlüssel:\\s*(\\d+)", group = 1)
    if (is.na(schluessel)) return(NULL)

    # Extract municipality name from "in <Name>" line
    # 2006 uses "in der Stadt X" / "in dem Landkreis X"; later years use "in X"
    ort_name <- str_extract(page,
      "in (?:der |dem )?(?:Stadt |Landkreis |SG |Samtgemeinde |Gemeinde |Flecken )?(.+?)\\n\\s*Schlüssel",
      group = 1)
    if (is.na(ort_name)) {
      # Fallback: try simpler pattern
      ort_name <- str_extract(page, "in\\s+(.+?)\\n", group = 1)
    }
    ort_name <- str_trim(ort_name)

    # Determine election type from header.
    # The Regionspräsident branch MUST come first: the Region Hannover
    # (03241000) elects a Regionspräsident/-in, i.e. the Kreis-level office, and
    # its pages say neither "Landrat" nor "Bürgermeister". Without this branch
    # all four Region Hannover elections fell through to Bürgermeisterwahl and a
    # non-municipality was carried into the municipality-level harmonised file
    # (03241000 has no row at all in ags_crosswalks.csv).
    election_type_raw <- case_when(
      grepl("Regionspräsident", page) ~ "Landratswahl",
      grepl("Landrat/Landrätin|Landrätin/Landrat|Landrätin / des Landrates", page) ~ "Landratswahl",
      grepl("Oberbürgermeister", page) ~ "Oberbürgermeisterwahl",
      ns_is_sg_page(page, schluessel) ~ "SG-Bürgermeisterwahl",
      TRUE ~ "Bürgermeisterwahl"
    )

    # Detect if Stichwahl (runoff required)
    is_stichwahl_required <- grepl("Stichwahl erforderlich", page)

    # Parse line-by-line: str_extract with $ fails on multiline PDF text
    page_lines <- str_split(page, "\n")[[1]]

    # Helper: extract last number from the first line matching a pattern
    extract_last_num <- function(lines, pattern) {
      for (l in lines) {
        if (grepl(pattern, l)) {
          l_clean <- if (german_nums) gsub("\\.", "", l) else l
          nums <- str_extract_all(l_clean, "\\d+")[[1]]
          if (length(nums) > 0) return(as.numeric(tail(nums, 1)))
        }
      }
      return(NA_real_)
    }

    wahlberechtigte <- extract_last_num(page_lines, "Wahlberechtigte")
    waehler <- extract_last_num(page_lines, "Wählerinnen")
    ungueltige <- extract_last_num(page_lines, "Ungültige")
    gueltige <- extract_last_num(page_lines, "Gültige Stimmen")

    # Extract winner info
    winner_party <- NA_character_

    if (!is_stichwahl_required) {
      if (german_nums) {
        # 2006 format: "kann als gewählt gelten:" on one line,
        # then "Herr/Frau  Name" on the next line,
        # then party name on the line after that
        winner_block <- str_extract(page,
          "kann als gewählt gelten:\\s*\n\\s*(?:Herr|Frau)\\s+(.+?)\\n\\s*(.+?)\\n",
          group = c(1, 2))
        if (!is.na(winner_block[1])) {
          winner_name <- str_trim(winner_block[1])
          party_line <- str_trim(winner_block[2])
          # Map full party name to abbreviation
          if (party_line %in% names(ns_party_map_2006)) {
            winner_party <- unname(ns_party_map_2006[party_line])
          } else {
            # Keep as-is for local parties / Wählergruppen
            winner_party <- party_line
          }
        }
      } else {
        # Post-2006 format: "kann als gewählt gelten:" then "Name, PARTY" on next/same line
        winner_line <- str_extract(page,
          "kann als gewählt gelten:\\s*\n\\s*(.+?)\\n", group = 1)
        if (is.na(winner_line)) {
          winner_line <- str_extract(page,
            "kann als gewählt gelten:\\s*(.+?)\\n", group = 1)
        }
        if (!is.na(winner_line)) {
          winner_line <- str_trim(winner_line)
          winner_party <- str_extract(winner_line, ",\\s*([^,]+)$", group = 1)
          winner_party <- str_trim(winner_party)
        }
      }
    }

    # Extract candidate votes
    candidate_votes <- c()
    for (l in page_lines) {
      if (german_nums) {
        # 2006: "    55.300   58,0" — numbers with dots, percentage with comma
        m <- str_match(l, "^\\s{30,}([\\d.]+)\\s+\\d+[,.]\\d+")
        if (!is.na(m[1])) {
          vote_str <- gsub("\\.", "", m[2])  # Remove thousands separator
          candidate_votes <- c(candidate_votes, as.numeric(vote_str))
        }
      } else {
        # Post-2006: "    93148        89.8"
        m <- str_match(l, "^\\s{30,}(\\d+)\\s+\\d+\\.\\d+")
        if (!is.na(m[1])) {
          candidate_votes <- c(candidate_votes, as.numeric(m[2]))
        }
      }
    }

    winner_votes <- if (length(candidate_votes) > 0 && !is_stichwahl_required) {
      max(candidate_votes, na.rm = TRUE)
    } else {
      NA_real_
    }

    # Map Schlüssel to AGS
    # 3-digit = Landkreise → "03" + pad(code, 3) + "000"
    # 6-digit = Gemeinden → "03" + pad(code, 6)
    ags <- case_when(
      nchar(schluessel) <= 3 ~ paste0("03", str_pad(schluessel, 3, "left", "0"), "000"),
      nchar(schluessel) <= 6 ~ paste0("03", str_pad(schluessel, 6, "left", "0")),
      TRUE ~ paste0("03", schluessel)
    )
    ags <- str_pad(ags, width = 8, side = "right", pad = "0")

    data.frame(
      ags = ags,
      ags_name = ort_name,
      state = "03",
      state_name = "Niedersachsen",
      election_year = election_year,
      election_date = as.Date(election_date),
      election_type = election_type_raw,
      # Carried so the separate Stichwahl tables can be attached to the right
      # Hauptwahl. Do NOT infer this from a missing winner instead: in 2016 and
      # 2019 two more rows lack a winner than actually went to a runoff.
      needs_stichwahl = is_stichwahl_required,
      eligible_voters = wahlberechtigte,
      number_voters = waehler,
      valid_votes = gueltige,
      invalid_votes = ungueltige,
      turnout = ifelse(!is.na(wahlberechtigte) & wahlberechtigte > 0 & !is.na(waehler),
                       waehler / wahlberechtigte, NA),
      winner_party = winner_party,
      winner_votes = winner_votes,
      winner_voteshare = ifelse(!is.na(gueltige) & gueltige > 0 & !is.na(winner_votes),
                                winner_votes / gueltige, NA),
      stringsAsFactors = FALSE
    )
  }

  # --------------------------------------------------------------------------
  # Stichwahl summary-table parser (2014, 2016, 2019)
  # --------------------------------------------------------------------------
  # For 2014, 2016 and 2019 the Landeswahlleitung published the runoffs only as
  # a one-page summary table, never as Einzelergebnisse pages, so none of the 83
  # runoffs were in GERDA at all. These tables carry NO Schlüssel, only the
  # Kommune name -- but the runoffs are a closed set: every row must correspond
  # to a Hauptwahl page of the same year that says "Stichwahl erforderlich".
  # The AGS is therefore inherited from that matched Hauptwahl row rather than
  # re-derived from the name, and attach_ns_stichwahl() below refuses to proceed
  # unless the match is exactly one-to-one.
  #
  # Two layouts:
  #   "rich"  (2014, 2016) lfd | Kommune | Bezeichnung | Bewerberzahl-or-LK |
  #           Wahlsieger | Wahlvorschlagsträger | Stimmen | % | Wahlberechtigte |
  #           Wähler | Gültige | Wahlbeteiligung  -- a full result.
  #   "names" (2019) Bezirk | Landkreis | Kommune | Bezeichnung | Name | Partei
  #           -- winner and party only, no counts. Those columns stay NA.
  ns_de_num <- function(x) as.numeric(gsub("\\.", "", x))
  ns_de_pct <- function(x) as.numeric(gsub(",", ".", sub("%", "", x))) / 100

  parse_ns_sw_rich <- function(pdf_path) {
    lines <- unlist(str_split(pdftools::pdf_text(pdf_path), "\n"))
    # Anchor on the trailing block of six numbers; everything before it is
    # lfd | Kommune | <middle> | Träger, and the winner is the last
    # 2+-space-separated field of <middle> that carries a comma.
    pat <- paste0("^\\s*(\\d{1,3})\\s+(.+?)\\s{2,}(.+?)\\s{2,}(\\S+)\\s+",
                  "([\\d.]+)\\s+(\\d+,\\d+%)\\s+([\\d.]+)\\s+([\\d.]+)\\s+([\\d.]+)\\s+(\\d+,\\d+%)\\s*$")
    hit <- str_match(lines, pat)
    hit <- hit[!is.na(hit[, 1]), , drop = FALSE]
    if (nrow(hit) == 0) return(NULL)
    mid <- lapply(str_trim(hit[, 4]), function(z) str_split(z, "\\s{2,}")[[1]])
    win <- vapply(mid, function(z) {
      g <- grep(",", z, fixed = TRUE)
      if (length(g)) z[max(g)] else NA_character_
    }, character(1))
    data.frame(
      sw_name = str_trim(hit[, 3]),
      winner_name = win,
      winner_party = hit[, 5],
      winner_votes = ns_de_num(hit[, 6]),
      winner_voteshare = ns_de_pct(hit[, 7]),
      eligible_voters = ns_de_num(hit[, 8]),
      number_voters = ns_de_num(hit[, 9]),
      valid_votes = ns_de_num(hit[, 10]),
      turnout = ns_de_pct(hit[, 11]),
      stringsAsFactors = FALSE
    )
  }

  parse_ns_sw_names <- function(pdf_path) {
    lines <- unlist(str_split(pdftools::pdf_text(pdf_path), "\n"))
    pat <- paste0("^(Braunschweig|Hannover|Lüneburg|Weser-Ems)\\s{2,}(.+?)\\s{2,}(.*?)\\s*",
                  "(Stadt|Gemeinde|Samtgemeinde|Flecken|Landkreis|Hansestadt|Region)\\s{2,}",
                  "([^,]+,\\s*\\S.*?)\\s{2,}(\\S+)\\s*$")
    hit <- str_match(lines, pat)
    hit <- hit[!is.na(hit[, 1]), , drop = FALSE]
    if (nrow(hit) == 0) return(NULL)
    lk <- str_trim(hit[, 3])
    kom <- str_trim(hit[, 4])
    # A Landkreis row names no Kommune. Elsewhere the two columns can end up
    # separated by a single space (Rotenburg (Wümme) / Sittensen), leaving the
    # Kommune empty and its name stuck to the Landkreis; recover the trailing
    # token in that case. Any residual error is caught by the 1:1 assertion.
    kom <- ifelse(hit[, 5] == "Landkreis", lk,
                  ifelse(nzchar(kom), kom, sub("^.*\\s", "", lk)))
    data.frame(
      sw_name = kom,
      winner_name = str_trim(hit[, 6]),
      winner_party = hit[, 7],
      winner_votes = NA_real_, winner_voteshare = NA_real_,
      eligible_voters = NA_real_, number_voters = NA_real_,
      valid_votes = NA_real_, turnout = NA_real_,
      stringsAsFactors = FALSE
    )
  }

  # Names as printed in the summary tables differ from the Einzelergebnisse
  # headings by abbreviation. Listed explicitly rather than fuzzy-matched: the
  # set is closed and the assertion below proves it complete.
  ns_sw_aliases <- c(
    "buchholzidnordheide" = "buchholzindernordheide",
    "neustadtarbge"       = "neustadtamruebenberge"
  )
  ns_norm_name <- function(x) {
    x <- tolower(x)
    x <- sub(",.*$", "", x)          # drop ", Stadt", ", Nordseebad", ...
    x <- gsub("\\s*\\(.*?\\)", "", x)
    x <- gsub("ä", "ae", x); x <- gsub("ö", "oe", x); x <- gsub("ü", "ue", x)
    x <- gsub("[^a-z]", "", x)
    ifelse(x %in% names(ns_sw_aliases), unname(ns_sw_aliases[x]), x)
  }

  # --------------------------------------------------------------------------
  # 2017 Übersicht table — a whole year GERDA had no rows for at all
  # --------------------------------------------------------------------------
  # Niedersachsen holds off-cycle Direktwahlen in most years. 2015, 2017, 2018
  # and 2020 were entirely absent from GERDA; of those only 2017 has published
  # results, as a two-page summary (5 elections on 24.09.2017).
  #
  # Unlike the runoff tables there is no Hauptwahl already in the data to
  # inherit an AGS from, so the five are mapped explicitly. Each was confirmed
  # against the report's own "im LK" column: Aue is the Samtgemeinde in Uelzen
  # (360) and NOT Auetal in Schaumburg, Berne is in Wesermarsch (461),
  # Helmstedt 154, Langwedel in Verden (361), Uplengen in Leer (457).
  ns_2017_ags <- c(
    "Aue"       = "03360408",  # SG, LK Uelzen
    "Berne"     = "03461001",  # Gemeinde, LK Wesermarsch
    "Helmstedt" = "03154010",  # Stadt, LK Helmstedt
    "Langwedel" = "03361006",  # Flecken, LK Verden
    "Uplengen"  = "03457020"   # Gemeinde, LK Leer
  )

  parse_ns_2017 <- function(pdf_path) {
    lines <- unlist(str_split(pdftools::pdf_text(pdf_path), "\n"))
    # Anchor on the trailing Wahlberechtigte / Wähler / Gültige / Beteiligung
    # block, which every row has -- including Aue, whose winner columns are
    # empty because it went to a runoff.
    pat <- paste0("^\\s*(\\d{1,2})\\s+(.+?)\\s{2,}(.+?)\\s+",
                  "([\\d.]+)\\s+([\\d.]+)\\s+([\\d.]+)\\s+(\\d+,\\d+%)\\s*$")
    hit <- str_match(lines, pat)
    hit <- hit[!is.na(hit[, 1]), , drop = FALSE]
    if (nrow(hit) == 0) return(NULL)
    out <- vector("list", nrow(hit))
    for (i in seq_len(nrow(hit))) {
      kom <- str_trim(hit[i, 3])
      mid <- str_split(str_trim(hit[i, 4]), "\\s{2,}")[[1]]
      bez <- mid[1]
      won <- any(grepl("Wahlsieg", mid))
      # Winner name carries a comma; the party is the field after it, and the
      # votes/share are the two fields before the counts block.
      # The winner is the field holding "Nachname, Vorname". Match on a comma
      # PRECEDED BY LETTERS: the votes/share field ("7.872 55,50%") also carries
      # a comma, as the German decimal separator, and taking the last
      # comma-bearing field therefore picked it and lost the party entirely.
      wi <- grep("^[^0-9]+,", mid)
      nm <- if (length(wi)) mid[max(wi)] else NA_character_
      party <- NA_character_; votes <- NA_real_; share <- NA_real_
      if (length(wi)) {
        tail_bits <- mid[(max(wi) + 1):length(mid)]
        party <- tail_bits[1]
        # Votes and share are printed as ONE field separated by a single space
        # ("7.872 55,50%"), so they survive the 2+-space split together and have
        # to be pulled out by pattern rather than by position.
        rest <- paste(tail_bits[-1], collapse = " ")
        vm <- str_match(rest, "([\\d.]+)\\s+(\\d+,\\d+)%")
        if (!is.na(vm[1, 1])) {
          votes <- as.numeric(gsub("\\.", "", vm[1, 2]))
          share <- as.numeric(gsub(",", ".", vm[1, 3])) / 100
        }
      }
      ags <- unname(ns_2017_ags[kom])
      if (is.na(ags)) stop("NS 2017: no AGS mapped for '", kom, "'")
      out[[i]] <- data.frame(
        ags = ags, ags_name = kom, state = "03", state_name = "Niedersachsen",
        election_year = 2017L, election_date = as.Date("2017-09-24"),
        election_type = if (bez == "SG") "SG-Bürgermeisterwahl" else "Bürgermeisterwahl",
        needs_stichwahl = !won,
        eligible_voters = as.numeric(gsub("\\.", "", hit[i, 5])),
        number_voters   = as.numeric(gsub("\\.", "", hit[i, 6])),
        valid_votes     = as.numeric(gsub("\\.", "", hit[i, 7])),
        invalid_votes   = NA_real_,
        turnout = as.numeric(gsub(",", ".", sub("%", "", hit[i, 8]))) / 100,
        winner_party = party, winner_votes = votes, winner_voteshare = share,
        stringsAsFactors = FALSE
      )
    }
    df <- bind_rows(out)
    df$invalid_votes <- df$number_voters - df$valid_votes
    if (nrow(df) != length(ns_2017_ags)) {
      stop("NS 2017: parsed ", nrow(df), " rows, expected ", length(ns_2017_ags))
    }
    df
  }

  attach_ns_stichwahl <- function(sw, hw_all, year, sw_date) {
    hw <- hw_all[hw_all$election_year == year & hw_all$needs_stichwahl, , drop = FALSE]
    hk <- ns_norm_name(hw$ags_name)
    sk <- ns_norm_name(sw$sw_name)
    if (anyDuplicated(hk) || anyDuplicated(sk)) {
      stop("NS ", year, " Stichwahl: ambiguous names (HW dups: ",
           paste(hk[duplicated(hk)], collapse = ", "), "; SW dups: ",
           paste(sk[duplicated(sk)], collapse = ", "), ")")
    }
    idx <- match(sk, hk)
    if (anyNA(idx) || nrow(sw) != nrow(hw)) {
      stop("NS ", year, " Stichwahl: ", nrow(sw), " runoff rows vs ", nrow(hw),
           " Hauptwahl pages marked 'Stichwahl erforderlich'. Unmatched runoffs: ",
           paste(sw$sw_name[is.na(idx)], collapse = " | "),
           " | Hauptwahl with no runoff row: ",
           paste(hw$ags_name[!hk %in% sk], collapse = " | "))
    }
    out <- hw[idx, c("ags", "ags_name", "state", "state_name",
                     "election_year", "election_type"), drop = FALSE]
    out$election_date <- as.Date(sw_date)
    out$needs_stichwahl <- FALSE
    for (cc in c("winner_party", "winner_votes", "winner_voteshare",
                 "eligible_voters", "number_voters", "valid_votes", "turnout")) {
      out[[cc]] <- sw[[cc]]
    }
    out$invalid_votes <- ifelse(!is.na(out$number_voters) & !is.na(out$valid_votes),
                                out$number_voters - out$valid_votes, NA_real_)
    # A runoff winner takes more than half the valid votes by definition; a
    # violation means rows were matched or parsed wrongly.
    bad <- which(!is.na(out$winner_voteshare) & out$winner_voteshare <= 0.5)
    if (length(bad) > 0) {
      stop("NS ", year, " Stichwahl: winner below 50 % in ",
           paste(out$ags_name[bad], collapse = ", "))
    }
    rownames(out) <- NULL
    out
  }

  # --------------------------------------------------------------------------
  # 2006 Stichwahl parser (two-column layout: first round + runoff)
  # --------------------------------------------------------------------------
  parse_ns_2006_stichwahl_page <- function(page, election_year, election_date) {

    schluessel <- str_extract(page, "Schlüssel:\\s*(\\d+)", group = 1)
    if (is.na(schluessel)) return(NULL)

    ort_name <- str_extract(page,
      "in (?:der |dem )?(?:Stadt |Landkreis |SG |Samtgemeinde |Gemeinde |Flecken )?(.+?)\\n\\s*Schlüssel",
      group = 1)
    if (is.na(ort_name)) {
      ort_name <- str_extract(page, "in\\s+(.+?)\\n", group = 1)
    }
    ort_name <- str_trim(ort_name)

    election_type_raw <- case_when(
      grepl("Landrätin / des Landrates|Landrat", page) ~ "Landratswahl",
      grepl("Oberbürgermeister", page) ~ "Oberbürgermeisterwahl",
      ns_is_sg_page(page, schluessel) ~ "SG-Bürgermeisterwahl",
      TRUE ~ "Bürgermeisterwahl"
    )

    page_lines <- str_split(page, "\n")[[1]]

    # For Stichwahl two-column layout, the A/B/C/D lines have two values:
    # first-round value (left) and Stichwahl value (right)
    # We want the rightmost (Stichwahl) value
    extract_rightmost_num <- function(lines, pattern) {
      for (l in lines) {
        if (grepl(pattern, l)) {
          l_clean <- gsub("\\.", "", l)  # Remove thousands separators
          nums <- str_extract_all(l_clean, "\\d+")[[1]]
          if (length(nums) >= 2) return(as.numeric(tail(nums, 1)))
          if (length(nums) == 1) return(as.numeric(nums[1]))
        }
      }
      return(NA_real_)
    }

    wahlberechtigte <- extract_rightmost_num(page_lines, "Wahlberechtigte")
    waehler <- extract_rightmost_num(page_lines, "Wählerinnen")
    ungueltige <- extract_rightmost_num(page_lines, "Ungültige")
    gueltige <- extract_rightmost_num(page_lines, "Gültige Stimmen")

    # Winner info
    winner_party <- NA_character_
    winner_block <- str_extract(page,
      "kann als gewählt gelten:\\s*\n\\s*(?:Herr|Frau)\\s+(.+?)\\n\\s*(.+?)\\n",
      group = c(1, 2))
    if (!is.na(winner_block[1])) {
      party_line <- str_trim(winner_block[2])
      if (party_line %in% names(ns_party_map_2006)) {
        winner_party <- unname(ns_party_map_2006[party_line])
      } else {
        winner_party <- party_line
      }
    }

    # Candidate votes in the Stichwahl column
    # The format has: "Name  Beruf  STICHWAHL_VOTES  STICHWAHL_%"
    # followed by: "Party  FIRSTROUND_VOTES  FIRSTROUND_%"
    # We want the Stichwahl votes from the candidate name lines
    candidate_votes <- c()
    for (l in page_lines) {
      # Match the candidate name line with Stichwahl results
      # Pattern: "1   Name   Beruf   16.212   48,3%"
      m <- str_match(l, "^\\s+\\d+\\s+\\S.*\\s+([\\d.]+)\\s+\\d+[,.]\\d+%?\\s*$")
      if (!is.na(m[1])) {
        vote_str <- gsub("\\.", "", m[2])
        candidate_votes <- c(candidate_votes, as.numeric(vote_str))
      }
    }

    winner_votes <- if (length(candidate_votes) > 0) {
      max(candidate_votes, na.rm = TRUE)
    } else {
      NA_real_
    }

    ags <- case_when(
      nchar(schluessel) <= 3 ~ paste0("03", str_pad(schluessel, 3, "left", "0"), "000"),
      nchar(schluessel) <= 6 ~ paste0("03", str_pad(schluessel, 6, "left", "0")),
      TRUE ~ paste0("03", schluessel)
    )
    ags <- str_pad(ags, width = 8, side = "right", pad = "0")

    data.frame(
      ags = ags,
      ags_name = ort_name,
      state = "03",
      state_name = "Niedersachsen",
      election_year = election_year,
      election_date = as.Date(election_date),
      election_type = election_type_raw,
      eligible_voters = wahlberechtigte,
      number_voters = waehler,
      valid_votes = gueltige,
      invalid_votes = ungueltige,
      turnout = ifelse(!is.na(wahlberechtigte) & wahlberechtigte > 0 & !is.na(waehler),
                       waehler / wahlberechtigte, NA),
      winner_party = winner_party,
      winner_votes = winner_votes,
      winner_voteshare = ifelse(!is.na(gueltige) & gueltige > 0 & !is.na(winner_votes),
                                winner_votes / gueltige, NA),
      stringsAsFactors = FALSE
    )
  }

  # --------------------------------------------------------------------------
  # 2013 tabular parser (one-page summary table, not page-per-election)
  # Uses token-based parsing: extract numeric columns from right side first,
  # then parse text portion (kommune, bezeichnung, party) from what remains.
  # --------------------------------------------------------------------------
  parse_ns_2013_tabular <- function(pdf_file, election_date, is_stichwahl = FALSE) {
    pages <- pdftools::pdf_text(pdf_file)
    results <- list()

    page <- pages[1]
    page_lines <- str_split(page, "\n")[[1]]

    for (l in page_lines) {
      l_trimmed <- str_trim(l)
      if (l_trimmed == "" || !grepl("^\\d+\\s", l_trimmed)) next
      # Skip the "Gesamt:" summary row
      if (grepl("Gesamt:", l_trimmed)) next

      # Extract all numeric/percentage tokens
      all_tokens <- str_extract_all(l_trimmed, "[\\d.,]+%?")[[1]]
      nr <- all_tokens[1]
      n <- length(all_tokens)

      # Detect Stichwahl-required row (main file only): has "Stichwahl" but not "Wahlsieg"
      is_stichwahl_required <- !is_stichwahl &&
        grepl("Stichwahl", l_trimmed) && !grepl("Wahlsieg", l_trimmed)

      if (is_stichwahl_required) {
        # Only 4 numeric tokens after Nr: Wahlber, Wähler, Gültige, Wahlbet%
        wahlber <- as.numeric(gsub("\\.", "", all_tokens[n-3]))
        waehler <- as.numeric(gsub("\\.", "", all_tokens[n-2]))
        gueltige <- as.numeric(gsub("\\.", "", all_tokens[n-1]))

        bez_match <- str_match(l_trimmed,
          "^\\d+\\s+(.+?)\\s+(LK|LHH|Stadt|Gem\\.|SG|Flecken)")
        kommune <- if (!is.na(bez_match[1])) str_trim(bez_match[2]) else NA_character_
        bezeichnung <- if (!is.na(bez_match[1])) bez_match[3] else NA_character_

        el_type <- case_when(
          bezeichnung %in% c("LK", "LHH") ~ "Landratswahl",
          bezeichnung == "SG" ~ "SG-Bürgermeisterwahl",
          TRUE ~ "Bürgermeisterwahl"
        )

        results[[length(results) + 1]] <- data.frame(
          ags = NA_character_,
          ags_name = kommune,
          state = "03",
          state_name = "Niedersachsen",
          election_year = 2013L,
          election_date = as.Date(election_date),
          election_type = el_type,
          eligible_voters = wahlber,
          number_voters = waehler,
          valid_votes = gueltige,
          invalid_votes = NA_real_,
          turnout = ifelse(!is.na(wahlber) & wahlber > 0,
                           waehler / wahlber, NA),
          winner_party = NA_character_,
          winner_votes = NA_real_,
          winner_voteshare = NA_real_,
          stringsAsFactors = FALSE
        )
        next
      }

      # Winner row: last 6 tokens = Stimmen, %, Wahlber, Wähler, Gültige, Wahlbet%
      stimmen <- as.numeric(gsub("\\.", "", all_tokens[n-5]))
      wahlber <- as.numeric(gsub("\\.", "", all_tokens[n-3]))
      waehler <- as.numeric(gsub("\\.", "", all_tokens[n-2]))
      gueltige <- as.numeric(gsub("\\.", "", all_tokens[n-1]))

      # Get text portion: everything between lfd.Nr and first vote number (stimmen)
      stimmen_str <- all_tokens[n-5]
      stimmen_pos <- regexpr(stimmen_str, l_trimmed, fixed = TRUE)[1]
      text_part <- str_trim(substr(l_trimmed, nchar(nr) + 1, stimmen_pos - 1))

      # For main file: strip "Wahlsieg" keyword
      text_part <- sub("\\s+Wahlsieg\\s+", " ", text_part)

      # Extract party (last word in text portion)
      winner_party_val <- str_extract(text_part, "\\S+$")
      text_rest <- str_trim(sub("\\S+\\s*$", "", text_part))

      # Extract Bezeichnung and Kommune
      bez_match <- str_match(text_rest,
        "^(.+?)\\s+(LK|LHH|Stadt|Gem\\.|SG|Flecken)\\s*(.*)")
      if (!is.na(bez_match[1])) {
        kommune <- str_trim(bez_match[2])
        bezeichnung <- bez_match[3]
      } else {
        kommune <- NA_character_
        bezeichnung <- NA_character_
      }

      el_type <- case_when(
        bezeichnung %in% c("LK", "LHH") ~ "Landratswahl",
        bezeichnung == "SG" ~ "SG-Bürgermeisterwahl",
        TRUE ~ "Bürgermeisterwahl"
      )

      results[[length(results) + 1]] <- data.frame(
        ags = NA_character_,
        ags_name = kommune,
        state = "03",
        state_name = "Niedersachsen",
        election_year = 2013L,
        election_date = as.Date(election_date),
        election_type = el_type,
        eligible_voters = wahlber,
        number_voters = waehler,
        valid_votes = gueltige,
        invalid_votes = NA_real_,
        turnout = ifelse(!is.na(wahlber) & wahlber > 0,
                         waehler / wahlber, NA),
        winner_party = winner_party_val,
        winner_votes = stimmen,
        winner_voteshare = ifelse(!is.na(gueltige) & gueltige > 0 & !is.na(stimmen),
                                  stimmen / gueltige, NA),
        stringsAsFactors = FALSE
      )
    }

    if (length(results) > 0) bind_rows(results) else NULL
  }

  # --------------------------------------------------------------------------
  # AGS lookup for 2013 (name-based matching)
  # --------------------------------------------------------------------------
  # Keys use "Kommune Bezeichnung" format when disambiguation is needed.
  #
  # 15 of these codes were WRONG and are corrected below, each verified against
  # data/crosswalks/final/ags_crosswalks.csv for vintage 2013 (the name printed
  # there for the corrected code is quoted in the trailing comment). Nine of them
  # were another municipality's live code, so those elections were published
  # under the wrong Gemeinde entirely; the other six do not exist in 2013 at all
  # and their rows were silently dropped by 02_mayoral_harm.R.
  # NOT a bug, do not "fix": Cappeln 03453003 (register name "Cappeln
  # (Oldenburg)") and the 2021 Langelsheim code 03153019, which is the 2021
  # boundary code ags_crosswalks maps 03153007 onto.
  ns_2013_ags_lookup <- c(
    "Adelebsen" = "03152001",
    "Bakum" = "03460001",            # was 03460002 = Damme, Stadt
    "Belm" = "03459008",             # was 03459002 = Ankum
    "Bückeburg" = "03257009",        # was 03257007 = Beckedorf
    "Cappeln" = "03453003",
    "Dahlenburg" = "03355401",
    "Faßberg" = "03351010",          # was 03350007 = not a 2013 code
    # Goslar, Stadt is 03153005 until the 2014 Kreis reform and 03153017 from
    # 2014; this lookup serves the 2013 election, and the 2006 and 2011 rows
    # already use 03153005. Harmonisation converges on 03153017 either way.
    "Goslar" = "03153005",
    "Hameln-Pyrmont" = "03252000",
    "Hannover" = "03241001",
    "Hildesheim" = "03254021",
    "Hollenstedt" = "03353403",
    "Jever" = "03455007",            # was 03455008 = not a 2013 code
    "Katlenburg-Lindau" = "03155007",# was 03155011 = Northeim, Stadt
    "Langelsheim" = "03153007",      # was 03153022 = not a 2013 code
    "Liebenburg" = "03153008",       # was 03153023 = not a 2013 code
    "Marklohe" = "03256403",
    "Neuenkirchen" = "03461401",
    "Northeim LK" = "03155000",
    "Northeim Stadt" = "03155011",   # was 03155024 = not a 2013 code
    "Osnabrück" = "03404000",
    "Osterholz" = "03356000",
    "Ronnenberg" = "03241014",       # was 03241016 = Sehnde, Stadt
    "Schladen-Werla" = "03158039",
    "Schüttorf" = "03456404",
    "Seevetal" = "03353031",         # was 03353029 = Rosengarten
    "Steyerberg" = "03256030",       # was 03256025 = Rehburg-Loccum, Stadt
    "Sulingen" = "03251040",         # was 03251037 = Stuhr
    "Syke" = "03251041",             # was 03251038 = Sudwalde
    "Velpke" = "03154403",
    "Wesermarsch" = "03461000",
    "Wiefelstede" = "03451008",      # was 03451020 = not a 2013 code
    "Wolfenbüttel" = "03158000"
  )

  # NI kreisfreie Städte (+ the Landeshauptstadt): their head of government is an
  # Oberbürgermeister/-in. The 2013 tabular parser has only the "Bezeichnung"
  # column (LK / LHH / Stadt / Gem. / SG / Flecken), which does not distinguish a
  # kreisfreie Stadt from any other Stadt — so Osnabrück 03404000 came out
  # "Bürgermeisterwahl" in 2013 while being "Oberbürgermeisterwahl" in 2006 and
  # 2021. Applied after the AGS lookup, where the code is known.
  ns_ob_ags <- c("03101000", "03102000", "03103000", "03241001",
                 "03401000", "03402000", "03403000", "03404000", "03405000")

  # --------------------------------------------------------------------------
  # Year configuration
  # --------------------------------------------------------------------------
  ns_year_config <- list(
    list(year = 2006L, date = "2006-09-10",
         files = list(
           list(path = "DW2006/KW 2006 - Vorläufiges Ergebnis Direktwahlen.pdf",
                parser = "standard", german_nums = TRUE),
           list(path = "DW2006/Stichwahlen 2006.pdf",
                parser = "stichwahl_2006", date = "2006-09-24")
         )),
    list(year = 2011L, date = "2011-09-11",
         files = list(
           list(path = "DW2011/Einzelergebnisse.pdf", parser = "standard")
         )),
    list(year = 2013L, date = "2013-09-22",
         files = list(
           list(path = "DW2013/20130923_Direktwahlen_am_22-09-2013_Ergebnisse.pdf",
                parser = "tabular_2013"),
           list(path = "DW2013/20131007_Stichwahlen_am_06-10-2013_Ergebnisse.pdf",
                parser = "tabular_2013_sw", date = "2013-10-06")
         )),
    # 2014/2016/2019: the runoffs exist only as a one-page summary table, so
    # they are parsed separately and attached to their Hauptwahl afterwards.
    # DW2016/Einzelergebnisse.pdf is byte-identical in text to DW_Einzel.pdf --
    # a duplicate of the Hauptwahl, not the runoff -- so it is not read.
    list(year = 2014L, date = "2014-05-25",
         files = list(
           list(path = "DW2014/einzelergebnisse-direktwahlen14.pdf", parser = "standard"),
           list(path = "DW2014/SW_Vorlaeufige_Ergebnisse_Stichwahlen_15.06.2014.pdf",
                parser = "sw_rich", date = "2014-06-15")
         )),
    list(year = 2016L, date = "2016-09-11",
         files = list(
           list(path = "DW2016/DW_Einzel.pdf", parser = "standard"),
           list(path = "DW2016/SW_Vorlaeufige_Ergebnisse_Stichwahlen_25.09.2016.pdf",
                parser = "sw_rich", date = "2016-09-25")
         )),
    # 2017: an off-cycle year GERDA had no rows for at all, published only as a
    # summary table. Aue went to a runoff whose result was never published.
    list(year = 2017L, date = "2017-09-24",
         files = list(
           list(path = "DW2017/HW_Ergebnisuebersicht_Direktwahlen_24.09.2017.pdf",
                parser = "ue_2017")
         )),
    list(year = 2019L, date = "2019-05-26",
         files = list(
           list(path = "DW2019/DW_Einzel.pdf", parser = "standard"),
           # 2019 published only names and parties for the runoffs; the vote
           # columns are genuinely absent from the source and stay NA.
           list(path = "DW2019/SW_Ergebnisuebersicht_Stichwahlen_16.06.2019.pdf",
                parser = "sw_names", date = "2019-06-16")
         )),
    list(year = 2021L, date = "2021-09-12",
         files = list(
           list(path = "DW2021/20210912_DW_Einzel.pdf", parser = "standard"),
           # DW_Einzel.pdf is the STICHWAHL file of 26.09.2021, not a duplicate of
           # the Hauptwahl: 85 pages, zero "Stichwahl erforderlich" and 85x "kann
           # als gewählt gelten". Registered with the Hauptwahl's date and round
           # it collided with the first-round rows on the distinct() key and all
           # 85 runoff results were discarded, leaving 78 mayoral + 8 Landrat
           # elections with no winner at all.
           list(path = "DW2021/DW_Einzel.pdf", parser = "standard",
                date = "2021-09-26", round = "stichwahl")
         )),
    list(year = 2024L, date = "2024-06-09",
         files = list(
           list(path = "DW2024/DW_Einzel.pdf", parser = "standard")
         )),
    list(year = 2025L, date = "2025-02-23",
         files = list(
           list(path = "DW2025/DW_Einzel.pdf", parser = "standard")
         )),
    # 2026: Landrat/OB only (see ni_2026.R); read with pdftotext because
    # pdf_text crops these pages. Runoffs and Gifhorn 2025 come from the portals.
    list(year = 2026L, date = "2026-09-13",
         files = list(
           list(path = "DW2026/DW_Einzel.pdf", parser = "standard",
                engine = "pdftotext", keep_types = ni26_types, ni26 = TRUE)
         ))
  )

  # --------------------------------------------------------------------------
  # Process all years
  # --------------------------------------------------------------------------
  ns_all_results <- list()

  for (yc in ns_year_config) {
    cat("  Processing NS", yc$year, "...\n")

    for (fc in yc$files) {
      pdf_path <- file.path(ns_base, fc$path)
      if (isTRUE(fc$ni26) && !ni26_have_raw()) {
        # a clone without the gitignored raw files (ni_2026.R)
        ns_all_results[[length(ns_all_results) + 1]] <- ni26_read_public(ni26_public_unharm)
        next
      }
      if (!file.exists(pdf_path)) {
        if (isTRUE(fc$ni26)) stop("NI 2026: ", fc$path, " not found")
        cat("    WARNING: File not found:", fc$path, "\n")
        next
      }

      file_date <- if (!is.null(fc$date)) fc$date else yc$date
      file_year <- yc$year

      if (fc$parser == "standard") {
        pages <- if (identical(fc$engine, "pdftotext")) ni_pdf_pages_pdftotext(pdf_path)
                 else pdftools::pdf_text(pdf_path)
        german_nums <- isTRUE(fc$german_nums)
        file_results <- list()

        for (i in seq_along(pages)) {
          row <- parse_ns_standard_page(pages[i], file_year, file_date,
                                        german_nums = german_nums)
          if (!is.null(row)) {
            file_results[[length(file_results) + 1]] <- row
          }
        }

        if (length(file_results) > 0) {
          file_df <- bind_rows(file_results)
          # The "standard" parser also reads runoff files (2021), so the round
          # comes from the file configuration, not from a hard-coded constant.
          file_df$round <- if (!is.null(fc$round)) fc$round else "hauptwahl"
          if (!is.null(fc$keep_types)) {
            file_df <- file_df[file_df$election_type %in% fc$keep_types, , drop = FALSE]
          }
          cat("    ", fc$path, ":", nrow(file_df), "elections\n")
          ns_all_results[[length(ns_all_results) + 1]] <- file_df
          if (isTRUE(fc$ni26)) {
            ni26_check_scope(file_df, bind_rows(ns_all_results[-length(ns_all_results)]))
            ni26 <- ni26_unharm_rows(file_df, pages)
            cat("     NI 2026 portals:", sum(ni26$round == "stichwahl"),
                "runoffs + Gifhorn 2025\n")
            ni26 <- ni26_unharm_public(bind_rows(file_df, ni26))
            ni26_write_public(ni26, ni26_public_unharm)
            ns_all_results[[length(ns_all_results)]] <- ni26
          }
        } else if (isTRUE(fc$ni26)) {
          stop("NI 2026: no elections read from ", fc$path)
        }

      } else if (fc$parser == "ue_2017") {
        file_df <- parse_ns_2017(pdf_path)
        file_df$round <- "hauptwahl"
        cat("    ", fc$path, ":", nrow(file_df), "elections\n")
        ns_all_results[[length(ns_all_results) + 1]] <- file_df

      } else if (fc$parser %in% c("sw_rich", "sw_names")) {
        # Runoff summary table. The Hauptwahl file of the same year is listed
        # first in the config, so its rows are already in ns_all_results and
        # supply the AGS this table lacks.
        sw <- if (fc$parser == "sw_rich") parse_ns_sw_rich(pdf_path)
              else parse_ns_sw_names(pdf_path)
        if (is.null(sw) || nrow(sw) == 0) {
          stop("NS ", file_year, ": no rows parsed from ", fc$path)
        }
        hw_all <- bind_rows(ns_all_results)
        file_df <- attach_ns_stichwahl(sw, hw_all, file_year, file_date)
        file_df$round <- "stichwahl"
        cat("    ", fc$path, ":", nrow(file_df), "runoffs matched to their Hauptwahl\n")
        ns_all_results[[length(ns_all_results) + 1]] <- file_df

      } else if (fc$parser == "stichwahl_2006") {
        pages <- pdftools::pdf_text(pdf_path)
        file_results <- list()

        for (i in seq_along(pages)) {
          row <- parse_ns_2006_stichwahl_page(pages[i], file_year, file_date)
          if (!is.null(row)) {
            file_results[[length(file_results) + 1]] <- row
          }
        }

        if (length(file_results) > 0) {
          file_df <- bind_rows(file_results)
          file_df$round <- "stichwahl"
          cat("    ", fc$path, ":", nrow(file_df), "elections\n")
          ns_all_results[[length(ns_all_results) + 1]] <- file_df
        }

      } else if (fc$parser %in% c("tabular_2013", "tabular_2013_sw")) {
        is_sw <- fc$parser == "tabular_2013_sw"
        file_df <- parse_ns_2013_tabular(pdf_path, file_date, is_stichwahl = is_sw)

        if (!is.null(file_df) && nrow(file_df) > 0) {
          file_df$round <- if (is_sw) "stichwahl" else "hauptwahl"
          # Apply AGS lookup: try name first, then name + type suffix for disambiguation
          file_df$ags <- ns_2013_ags_lookup[file_df$ags_name]
          # For rows where simple name didn't match, try "Name Bezeichnung" key
          na_mask <- is.na(file_df$ags)
          if (any(na_mask)) {
            # Build "Name Typ" key using election_type → Bezeichnung mapping
            type_suffix <- case_when(
              file_df$election_type == "Landratswahl" ~ "LK",
              file_df$election_type == "Oberbürgermeisterwahl" ~ "Stadt",
              TRUE ~ "Stadt"
            )
            compound_key <- paste(file_df$ags_name, type_suffix)
            file_df$ags[na_mask] <- ns_2013_ags_lookup[compound_key[na_mask]]
          }
          na_ags <- sum(is.na(file_df$ags))
          if (na_ags > 0) {
            cat("    WARNING:", na_ags, "municipalities without AGS mapping:",
                paste(file_df$ags_name[is.na(file_df$ags)], collapse = ", "), "\n")
          }
          # kreisfreie Stadt / Landeshauptstadt -> Oberbürgermeisterwahl
          # (the 2013 Bezeichnung column cannot express this; see ns_ob_ags)
          ob_mask <- !is.na(file_df$ags) & file_df$ags %in% ns_ob_ags &
                       file_df$election_type == "Bürgermeisterwahl"
          if (any(ob_mask)) {
            file_df$election_type[ob_mask] <- "Oberbürgermeisterwahl"
            cat("    Retyped", sum(ob_mask), "kreisfreie-Stadt row(s) as",
                "Oberbürgermeisterwahl\n")
          }
          cat("    ", fc$path, ":", nrow(file_df), "elections\n")
          ns_all_results[[length(ns_all_results) + 1]] <- file_df
        }
      }
    }
  }

  # Combine all NS results
  if (length(ns_all_results) > 0) {
    ns_combined <- bind_rows(ns_all_results)

    # Deduplicate within same round: handles 2021 where two identical PDFs exist
    # Keep both hauptwahl and stichwahl rows (different dates/rounds)
    ns_combined <- ns_combined %>%
      distinct(ags, election_date, round, .keep_all = TRUE)

    # Internal only: needed to pair the runoff tables with their Hauptwahl, and
    # meaningless for the other 15 states, so it is not published.
    ns_combined$needs_stichwahl <- NULL

    cat("Niedersachsen: Processed", nrow(ns_combined), "elections across",
        length(unique(ns_combined$election_year)), "years\n")
    cat("  By year:\n")
    print(table(ns_combined$election_year))
    cat("  By type:\n")
    print(table(ns_combined$election_type))
    all_mayoral_data[["niedersachsen"]] <- ns_combined
  } else {
    cat("WARNING: No Niedersachsen data processed\n")
  }

} else {
  cat("Note: pdftools package not available, skipping Niedersachsen PDF extraction\n")
}

# ============================================================================
# SCHLESWIG-HOLSTEIN
# ============================================================================
# Data is scraped from wahlen-sh.de by 00_sh_scrape.R and saved as
# data/mayoral_elections/raw/sh/sh_mayoral_scraped.rds
# Coverage: 2023–2025, 35 municipalities, 45 elections
# Special cases:
#   - 4 confirmation elections (Ja/Nein votes for a single candidate)
#   - Candidate-level data is aggregated to winner-level for unharm

cat("\n=== Processing Schleswig-Holstein mayoral elections ===\n")

sh_file <- pc26_source("data/mayoral_elections/raw/sh/sh_mayoral_scraped.rds")

if (file.exists(sh_file)) {
  sh_raw <- readRDS(sh_file)

  # In a single-candidate confirmation election the portal puts the ballot
  # option, not a party, in the party column -- and spells it three different
  # ways across pages: "Ja-Stimmen", "Ja Stimmen" and plain "Ja" (likewise for
  # Nein). Matching the literal "Ja-Stimmen"/"Nein-Stimmen" therefore let the
  # 2026 elections through with winner_party = "Ja Stimmen" / "Ja".
  sh_is_ja   <- function(x) !is.na(x) & grepl("^ja[ -]?(stimmen)?$",   x, ignore.case = TRUE)
  sh_is_nein <- function(x) !is.na(x) & grepl("^nein[ -]?(stimmen)?$", x, ignore.case = TRUE)

  # A confirmation vote that the candidate LOSES must not seat anybody. Dropping
  # the Nein rows and taking the top row by votes would do exactly that, quietly
  # reporting the rejection as a win -- the same failure the Saarland "…abwahl"
  # rounds produce (see the recall note earlier in this file). No such case
  # exists in the data today, so stop rather than guess a representation.
  # A confirmation election is identified by the presence of a Nein row, not by
  # the yes-row's label: on some pages the yes-row carries the candidate's real
  # party instead ("EB" for Lütjenburg 2024), so counting only sh_is_ja rows
  # would score the yes side as zero and call every such election a defeat.
  sh_conf_lost <- sh_raw %>%
    group_by(ags, ags_name, election_date, round) %>%
    filter(any(sh_is_nein(candidate_party))) %>%
    summarise(nein = sum(candidate_votes[sh_is_nein(candidate_party)], na.rm = TRUE),
              ja = suppressWarnings(max(c(candidate_votes[!sh_is_nein(candidate_party)], 0),
                                        na.rm = TRUE)),
              .groups = "drop") %>%
    filter(ja <= nein)
  if (nrow(sh_conf_lost) > 0) {
    print(sh_conf_lost)
    stop("SH: ", nrow(sh_conf_lost), " confirmation election(s) where Nein won. ",
         "These seat no mayor and must not be published as a win.")
  }

  sh_clean <- sh_raw %>%
    # Keep the "Ja" row as the winner; the "Nein" row is not a candidate.
    filter(!sh_is_nein(candidate_party)) %>%
    # For each election-round, identify the winner (highest votes)
    group_by(ags, election_date, round) %>%
    arrange(desc(candidate_votes)) %>%
    slice(1) %>%
    ungroup() %>%
    mutate(
      state = "01",
      state_name = "Schleswig-Holstein",
      election_year = year(election_date),
      # For Ja/Nein elections the party belongs to the candidate, and the portal
      # does not report one, so they are recorded as Einzelbewerber.
      winner_party = ifelse(sh_is_ja(candidate_party), "EB", candidate_party),
      winner_votes = candidate_votes,
      winner_voteshare = candidate_voteshare,
      turnout = ifelse(!is.na(number_voters) & !is.na(eligible_voters) &
                         eligible_voters > 0,
                       number_voters / eligible_voters, NA_real_)
    ) %>%
    select(
      ags, ags_name, state, state_name, election_year, election_date,
      election_type, round, eligible_voters, number_voters, valid_votes,
      invalid_votes, turnout, winner_party, winner_votes, winner_voteshare
    )

  cat("Schleswig-Holstein: Processed", nrow(sh_clean), "elections across",
      length(unique(sh_clean$election_year)), "years\n")
  cat("  By year:\n")
  print(table(sh_clean$election_year))
  cat("  By type:\n")
  print(table(sh_clean$election_type))
  all_mayoral_data[["schleswig_holstein"]] <- sh_clean
} else {
  cat("Note: SH scraped data not found at", sh_file, "\n")
  cat("  Run 00_sh_scrape.R first to generate the data.\n")
}

# ============================================================================
# MECKLENBURG-VORPOMMERN
# ============================================================================
# Two candidate-level sources, both produced by Stage-0 scripts. They cover
# disjoint offices, so they are simply stacked:
#   - mv_parsed.csv     : Oberbürgermeister (kreisfreie / große Städte) and
#     Landrat direct elections, 2000-2026, from 69 LAIV-MV PDFs (00_mv_parse.py).
#     AGS is year-aware there (the 2011 Kreisgebietsreform renumbered the
#     Landkreise and merged four kreisfreie Städte).
#   - mv_lup_parsed.csv : Bürgermeister of the five AMTSFREIE GEMEINDEN of the
#     Landkreis Ludwigslust-Parchim, 2014-2023 (00_mv_lup_parse.py). The LAIV
#     does not publish these centrally — the Landeswahlleitung refers to the
#     Kreiswahlleitungen, and this Landkreis supplied them on request.
# Here we aggregate to winner-level per round (highest votes), like SH.

cat("\n=== Processing Mecklenburg-Vorpommern mayoral/Landrat elections ===\n")

mv_files <- c(pc26_source("data/mayoral_elections/raw/mecklenburg_vorpommern/mv_parsed.csv"),
              "data/mayoral_elections/raw/mecklenburg_vorpommern/mv_lup_parsed.csv")
mv_file <- mv_files[1]  # the LAIV file is required; the Kreis file is optional

if (file.exists(mv_file)) {
  mv_raw <- rbindlist(lapply(mv_files[file.exists(mv_files)], fread,
                             encoding = "UTF-8",
                             colClasses = list(character = c("ags", "ags_name",
                               "state", "state_name", "election_date",
                               "candidate_party", "candidate_name"))),
                      fill = TRUE)

  if (!"flag_decisive_round_missing" %in% names(mv_raw)) mv_raw[, flag_decisive_round_missing := NA]
  mv_clean <- mv_raw %>%
    mutate(election_date = as.Date(election_date),
           election_year = as.integer(election_year),
           # a cycle that seated nobody (Rügen 2001-05: the Ja/Nein runoff missed
           # the quorum of 25 % of the electorate; 00_mv_parse.py)
           .no_winner = as.character(flag_decisive_round_missing) %in% "TRUE") %>%
    # Winner of each round = highest votes (rounds are kept as separate rows,
    # matching the SH/NI convention — hauptwahl and stichwahl have distinct dates).
    group_by(ags, election_date, round) %>%
    arrange(desc(candidate_votes)) %>%
    slice(1) %>%
    ungroup() %>%
    transmute(
      ags, ags_name, state, state_name, election_year, election_date,
      election_type, round,
      eligible_voters = as.numeric(eligible_voters),
      number_voters = as.numeric(number_voters),
      valid_votes = as.numeric(valid_votes),
      invalid_votes = as.numeric(invalid_votes),
      turnout = as.numeric(turnout),
      winner_party = if_else(.no_winner, NA_character_, candidate_party),
      winner_votes = if_else(.no_winner, NA_real_, as.numeric(candidate_votes)),
      winner_voteshare = if_else(.no_winner, NA_real_, as.numeric(candidate_voteshare))
    )

  cat("Mecklenburg-Vorpommern: Processed", nrow(mv_clean), "round-results across",
      length(unique(mv_clean$election_year)), "years\n")
  cat("  By type:\n")
  print(table(mv_clean$election_type))
  all_mayoral_data[["mecklenburg_vorpommern"]] <- mv_clean
} else {
  cat("Note: MV parsed data not found at", mv_file, "\n")
  cat("  Run 00_mv_parse.py first to generate the data.\n")
}

# ============================================================================
# THÜRINGEN
# ============================================================================
# Two candidate-level sources, both produced by Stage-0 scripts:
#   - th_bm_scraped.csv  : Bürgermeisterwahlen of ALL Gemeinden, scraped from
#     wahlen.thueringen.de by 00_th_scrape.py (1994-2026, hauptamtlich +
#     ehrenamtlich; candidate names redacted by §50 ThürKWO -> candidate_party
#     holds the Wahlvorschlag/party or Einzelbewerber label).
#   - th_ob_parsed.csv   : Oberbürgermeisterwahlen of the 6 kreisfreie Städte,
#     parsed from the raw Info/Daten files by 00_th_mayoral_parse.py.
# BM (Gemeinden) and OB (kreisfreie Städte) have disjoint AGS. Here we aggregate
# to winner-level per round. Landrat stays in the landrat pipeline.
# 00_th_tls_reports_parse.py merges both files with the TLS Kommunalwahl
# reports 2000/2004/2010 into th_mayoral_tls_augmented.csv: the same rows plus
# grafted names, plus the 2004 rounds of the 381 Gemeinden the database lacks,
# five 2000 runoffs, 63 winner-only elections (1999-2004) and the 300 elections
# of 06.06.2010 the database lacks. Read that file
# when it exists (the TLS reports are gitignored).

cat("\n=== Processing Thüringen mayoral elections (BM + OB) ===\n")

th_files <- c("data/mayoral_elections/raw/thueringen_bm/th_bm_scraped.csv",
              "data/mayoral_elections/raw/thueringen/th_ob_parsed.csv")
th_aug <- "data/mayoral_elections/raw/thueringen_bm/th_mayoral_tls_augmented.csv"
th_have <- th_files[file.exists(th_files)]
if (file.exists(th_aug)) th_have <- th_aug

if (length(th_have) > 0) {
  th_raw <- bind_rows(lapply(th_have, function(f)
    fread(f, encoding = "UTF-8",
          colClasses = list(character = c("ags", "ags_name", "state", "state_name",
            "election_date", "candidate_party", "candidate_name")))))
  if (identical(th_have, th_aug)) {
    # stale if the database was re-scraped after the merge
    n_scraped <- nrow(fread(th_files[1], select = "ags"))
    if (sum(th_raw$source == "wahlen.thueringen.de") != n_scraped)
      stop("th_mayoral_tls_augmented.csv is out of date: re-run 00_th_tls_reports_parse.py")
  }
  # Eisenach 2018: the database repeats an OB election of the OB file
  source("code/mayoral_elections/th_ob_overlap.R")
  th_raw <- drop_th_db_ob_repeats(th_raw)

  # The database writes a named candidate's Wahlvorschlag as "Nachname, Vorname"
  # or "Nachname, Vorname (Träger)"; winner_party takes the Träger, or NA when
  # the source gives none -- not the name (known issues §16).
  source("code/mayoral_elections/th_wahlvorschlag.R")
  from_db <- th_raw$source == "wahlen.thueringen.de"
  th_raw$candidate_party[from_db] <- split_th_wahlvorschlag(th_raw$candidate_party[from_db])$party

  # In the 2009-2010 no-runoff window the top NAMED candidate won, never the
  # pooled write-ins ("Weitere Personen"); Stage 0 marks that row is_winner_src.
  if (!"is_winner_src" %in% names(th_raw)) th_raw$is_winner_src <- ""
  th_clean <- th_raw %>%
    mutate(election_date = as.Date(election_date),
           election_year = as.integer(election_year)) %>%
    group_by(ags, election_date, round) %>%
    arrange(desc(is_winner_src %in% "TRUE"), desc(candidate_votes)) %>%
    slice(1) %>%
    ungroup() %>%
    transmute(
      ags, ags_name, state = "16", state_name = "Thüringen",
      election_year, election_date, election_type, round,
      eligible_voters = as.numeric(eligible_voters),
      number_voters = as.numeric(number_voters),
      valid_votes = as.numeric(valid_votes),
      invalid_votes = as.numeric(invalid_votes),
      turnout = as.numeric(turnout),
      winner_party = na_if(candidate_party, ""),
      winner_votes = as.numeric(candidate_votes),
      winner_voteshare = as.numeric(candidate_voteshare)
    )

  # The elected person of a declined round ("Wahl nicht angenommen") was never
  # seated, so that round has no winner (see the Thüringen block in 01b).
  # So did the four write-in elections of 27.06.2004 in which nobody won a
  # majority ("Wiederholungswahl erforderlich", TLS 20421), flagged in Stage 0.
  th_failed <- if ("flag_decisive_round_missing" %in% names(th_raw))
    as.logical(th_raw$flag_decisive_round_missing) %in% TRUE else FALSE
  th_declined <- paste(th_raw$ags, th_raw$election_date, th_raw$round)[
    (from_db & grepl("nicht angenommen", th_raw$winner_name_raw)) | th_failed]
  di <- paste(th_clean$ags, th_clean$election_date, th_clean$round) %in% th_declined
  th_clean$winner_party[di] <- NA
  th_clean$winner_votes[di] <- NA
  th_clean$winner_voteshare[di] <- NA

  cat("Thüringen: Processed", nrow(th_clean), "round-results across",
      length(unique(th_clean$election_year)), "years\n")
  cat("  By type:\n"); print(table(th_clean$election_type))
  all_mayoral_data[["thueringen"]] <- th_clean
} else {
  cat("Note: Thüringen parsed data not found.\n")
  cat("  Run 00_th_scrape.py and 00_th_mayoral_parse.py first.\n")
}

# ============================================================================
# BADEN-WÜRTTEMBERG  (hybrid: Komm.ONE + StaLA winner-only fallback)
# ============================================================================
# Two sources (see 01b for the full description), merged at the winner level:
#   (1) StaLA report -> bw_parsed.csv (00_bw_parse.py): winner-only, no party,
#       most-recent election per Gemeinde @31.12.2024.
#   (2) Komm.ONE votemanager -> bw_komm_one_parsed.csv (00_bw_komm_one_scrape.py):
#       full per-round results; here reduced to the winner of each round.
# Komm.ONE supersedes StaLA where it covers an election (same ags + date). BW has
# no party (winner_party = NA); Neuwahl + Stichwahl both -> round = "stichwahl".

cat("\n=== Processing Baden-Württemberg mayoral elections ===\n")

bw_file <- "data/mayoral_elections/raw/baden_wuerttemberg/bw_parsed.csv"
bw_komm_file <- "data/mayoral_elections/raw/baden_wuerttemberg/bw_komm_one_parsed.csv"
bw_augmented <- "data/mayoral_elections/raw/baden_wuerttemberg/bw_komm_one_augmented.csv"
if (file.exists(bw_augmented)) bw_komm_file <- bw_augmented
# Elections after 11.01.2026 from Komm.ONE's new result pages
# (00_bw_2026_komm_one.py; same layout as the augmented file plus
# result_status). No StaLA row exists for them, so a cycle enters only if
# complete (the cycle_complete filter below). Shared with 01b.
source("code/mayoral_elections/bw_2026_komm_one.R")

if (file.exists(bw_file)) {
  bw_raw <- fread(bw_file, encoding = "UTF-8",
                  colClasses = list(character = c("ags", "ags_name", "state",
                    "state_name", "election_date", "candidate_party",
                    "candidate_name", "candidate_gender", "round")))

  bw_stala <- bw_raw %>%
    mutate(election_date = as.Date(election_date),
           election_year = as.integer(election_year)) %>%
    transmute(
      ags, ags_name, state, state_name, election_year, election_date,
      election_type, round,
      eligible_voters = as.numeric(eligible_voters),
      number_voters = as.numeric(number_voters),
      valid_votes = as.numeric(valid_votes),
      invalid_votes = as.numeric(invalid_votes),
      turnout = as.numeric(turnout),
      winner_party = NA_character_,                   # BW collects no party affiliation
      winner_votes = as.numeric(candidate_votes),     # NA on non-decisive Hauptwahl
      winner_voteshare = as.numeric(candidate_voteshare)
    )

  if (file.exists(bw_komm_file)) {
    bk_full <- fread(bw_komm_file, encoding = "UTF-8",
                colClasses = list(character = c("ags", "ags_name", "state",
                  "state_name", "election_date", "round"))) %>%
      mutate(election_date = as.Date(election_date),
             election_year = as.integer(election_year),
             candidate_voteshare = as.numeric(candidate_voteshare),
             is_winner = as.logical(is_winner))
    bk_full <- bw_bind_2026(bk_full, bw_stala)
    # The supplement identifies cycles by their first-round date. Multiple
    # elections in one calendar year must remain separate. Keep StaLA for any
    # absent/rejected round even when the other round was recovered.
    if ("cycle_complete" %in% names(bk_full)) {
      bk_full <- bk_full %>% filter(as.logical(cycle_complete))
      komm_complete <- distinct(bk_full, ags, cycle_start)
    } else {
      komm_complete <- bk_full %>% group_by(ags, election_year) %>%
        summarise(decisive = any(round == "stichwahl") ||
                    any(round == "hauptwahl" & is_winner &
                        !is.na(candidate_voteshare) & candidate_voteshare > 0.5),
                  .groups = "drop") %>% filter(decisive) %>% select(ags, election_year)
      bk_full <- semi_join(bk_full, komm_complete, by = c("ags", "election_year"))
    }
    if (!"flag_superseded" %in% names(bk_full)) bk_full$flag_superseded <- FALSE
    if (!"flag_decisive_round_missing" %in% names(bk_full)) bk_full$flag_decisive_round_missing <- FALSE
    bk_full <- bk_full %>% mutate(is_winner = is_winner & !as.logical(flag_decisive_round_missing))
    komm_dates <- distinct(bk_full, ags, election_date)
    bk <- bk_full %>%
      group_by(ags, election_date, round) %>%
      arrange(desc(is_winner), desc(candidate_votes), .by_group = TRUE) %>%
      slice_head(n = 1) %>% ungroup() %>%
      transmute(
        ags, ags_name, state, state_name, election_year, election_date,
        election_type, round,
        eligible_voters = as.numeric(eligible_voters),
        number_voters = as.numeric(number_voters),
        valid_votes = as.numeric(valid_votes),
        invalid_votes = as.numeric(invalid_votes),
        turnout = as.numeric(turnout),
        winner_party = NA_character_,
        winner_votes = if_else(is_winner, as.numeric(candidate_votes), NA_real_),
        winner_voteshare = if_else(is_winner, as.numeric(candidate_voteshare), NA_real_),
        flag_superseded = as.logical(flag_superseded)
      )
    bw_clean <- bind_rows(bk, bw_stala %>% anti_join(komm_dates, by = c("ags", "election_date")))
    # A StaLA round under a misprinted date survives next to its recovered
    # municipal round (Singen 2021 was also listed as 11.07.2023). The same four
    # counts on two dates in one Gemeinde must be settled in
    # metadata/bw_municipal_date_corrections.csv.
    bw_same_counts <- bw_clean %>%
      filter(!is.na(eligible_voters), !is.na(number_voters),
             !is.na(valid_votes), !is.na(invalid_votes)) %>%
      group_by(ags, eligible_voters, number_voters, valid_votes, invalid_votes) %>%
      filter(n_distinct(election_date) > 1) %>% ungroup()
    if (nrow(bw_same_counts) > 0) {
      print(bw_same_counts %>% select(ags, ags_name, election_date, round, valid_votes))
      stop("Baden-Württemberg: identical counts on two dates in one Gemeinde (misdated duplicate)")
    }
    cat(sprintf("  Komm.ONE: %d round-results across %d complete cycles; StaLA kept: %d\n",
                nrow(bk), nrow(komm_complete),
                nrow(bw_stala %>% anti_join(komm_dates, by = c("ags", "election_date")))))
  } else {
    bw_clean <- bw_stala
    cat("  Note: Komm.ONE file not found; using StaLA winner-only data only.\n")
  }

  cat("Baden-Württemberg: Processed", nrow(bw_clean), "round-results across",
      length(unique(bw_clean$election_year)), "years\n")
  cat("  By type:\n"); print(table(bw_clean$election_type))
  all_mayoral_data[["baden_wuerttemberg"]] <- bw_clean
} else {
  cat("Note: BW parsed data not found at", bw_file, "\n")
  cat("  Run 00_bw_parse.py first to generate the data.\n")
}

# ============================================================================
# BRANDENBURG
# ============================================================================
# Bürgermeister-/Oberbürgermeisterwahlen of the amtsfreie Gemeinden/Städte and
# the 4 kreisfreie Städte (hauptamtliche Bürgermeister/OB), 2010-2026.
#
# PRIMARY: bb_lwl_parsed.csv, built by 00_bb_lwl_parse.py from the workbook the
# Geschäftsstelle des Landeswahlleiters supplied on request (31.07.2026). That
# parser also folds in the older web-portal scrape (00_bb_scrape.py ->
# bb_bm_parsed.csv) for the 2 elections the workbook does not carry, so this
# block consumes ONE candidate-level long file. If only the portal scrape
# exists, fall back to it (current cycle only, ~2018-2026).
#
# HISTORICAL + EHRENAMTLICHE (October 2026): bb_afs_parsed.csv, built by
# 00_bb_afs_reports_parse.py from the LDS/AfS Statistische Berichte B VII 3-6,
# adds the hauptamtliche elections 1993-2008 and the ehrenamtliche Bürgermeister
# of the amtsangehörige Gemeinden elected on the general Kommunalwahl days
# 1998-2024. Most of its rounds are winner-only (votes and counts NA). Rounds
# that seated nobody (flag_decisive_round_missing: 1993 runoffs below the quorum,
# 1998 single candidates rejected) keep their counts but no winner. Those rows
# carry the AGS of the report year, not the 2026 Gebietsstand.
#
# HAUPTAMTLICHE 2004-2013 (October 2026): bb_lwl_scans_parsed.csv, built by
# 00_bb_lwl_scans_parse.py from the Gemeinden's result reports in the
# Landeswahlleiter's archive (scans sent 15.10.2026), adds the full results of
# the hauptamtliche elections the workbook lacks (all of 2004-2009, part of
# 2010-2012). Elections the workbook holds are left out there; the B VII 3-6
# parser drops its winner-only copies of elections held here. Rows carry the
# AGS of the election day.
#
# BOUNDARIES: the Landeswahlleiter back-casts every result onto the CURRENT
# Gebietsstand (01.01.2026), so — as in Rheinland-Pfalz — BB rows are already
# harmonised at source rather than carried on election-year boundaries.

cat("\n=== Processing Brandenburg mayoral elections ===\n")

# bb_lwl_parsed.csv names every Bewerber and is gitignored (user decision
# 2026-10-19); a clone without it reads the tracked name-stripped copy that 01b
# writes from it (losers unnamed, rounds paired by pair_key), and only then the
# portal scrape.
bb_file <- "data/mayoral_elections/raw/brandenburg/bb_lwl_parsed.csv"
bb_public_file <- "data/mayoral_elections/raw/brandenburg/bb_lwl_parsed_public.csv"
if (!file.exists(bb_file) && file.exists(bb_public_file)) bb_file <- bb_public_file
if (!file.exists(bb_file)) {
  bb_file <- "data/mayoral_elections/raw/brandenburg/bb_bm_parsed.csv"
}
bb_afs_file <- "data/mayoral_elections/raw/brandenburg/bb_afs_parsed.csv"
bb_scan_file <- "data/mayoral_elections/raw/brandenburg/bb_lwl_scans_parsed.csv"
bb_arc_file <- "data/mayoral_elections/raw/brandenburg/bb_lwl_archive_parsed.csv"
bb_arc_sup_file <- "data/mayoral_elections/raw/brandenburg/bb_lwl_archive_supersedes.csv"
# The Landeswahlleiter's archived result pages (00_bb_lwl_archive_parse.py)
# replace B VII 3-6 elections held winner-only; the B VII 3-6 rounds they replace
# are listed in bb_lwl_archive_supersedes.csv and dropped here. Only together
# with the archive file, so a list without it can never delete rounds.
bb_drop_superseded <- function(d) {
  if (!file.exists(bb_arc_file)) return(d)
  if (!file.exists(bb_arc_sup_file)) stop(bb_arc_file, " exists without ", bb_arc_sup_file)
  sup <- fread(bb_arc_sup_file, colClasses = "character")
  n0 <- nrow(d)
  d <- d[!sup, on = c("ags", "election_date", "round")]
  stopifnot(n0 - nrow(d) == nrow(sup))      # every listed round existed, once
  d
}

if (file.exists(bb_file)) {
  bb_read <- function(f) fread(f, encoding = "UTF-8",
                  colClasses = list(character = c("ags", "ags_name", "state",
                    "state_name", "election_date", "candidate_party",
                    "candidate_name", "round")))
  bb_raw <- bb_read(bb_file)
  # Portal-only rows carry no elected-person record; rank stands in for them.
  if (!"is_winner" %in% names(bb_raw)) bb_raw[, is_winner := NA]
  # A mayor chosen by the Gemeindevertretung is no direct-election round: the
  # winner-only council records of the B VII 3-6 reports exist only in
  # mayoral_candidates (flag_elected_by_council), where the panel uses them to
  # end the previous mayor's term. A failed popular vote that preceded a council
  # choice (result reports 2004-2013: runoff leader below the 15 % quorum) keeps
  # its rounds here; flag_decisive_round_missing gives them no winner.
  for (f in c(bb_afs_file, bb_scan_file, bb_arc_file)[file.exists(c(bb_afs_file, bb_scan_file, bb_arc_file))]) {
    bb_add <- bb_read(f)
    if (f == bb_afs_file) bb_add <- bb_drop_superseded(bb_add)
    bb_add <- bb_add[!(as.character(elected_by_council) %in% "TRUE" &
                       as.character(winner_only) %in% "TRUE")]
    bb_raw <- rbindlist(list(bb_raw, bb_add), fill = TRUE)
  }
  if (!"flag_decisive_round_missing" %in% names(bb_raw)) {
    bb_raw[, flag_decisive_round_missing := FALSE]
  }
  if (!"first_round_no_result" %in% names(bb_raw)) bb_raw[, first_round_no_result := NA]
  if (!"pair_key" %in% names(bb_raw)) bb_raw[, pair_key := NA_character_]
  source("code/shared/bb_own_name_label.R")

  bb_clean <- bb_raw %>%
    mutate(election_date = as.Date(election_date),
           election_year = as.integer(election_year),
           .is_winner = as.logical(is_winner),
           # a round that seated nobody, or the result-less first round that the
           # reports date for a winner-only runoff cycle
           .no_winner = as.logical(flag_decisive_round_missing) %in% TRUE |
             as.character(first_round_no_result) %in% "TRUE") %>%
    group_by(ags, election_date, round) %>%
    # Prefer the source's own winner flag (it survives Dr. titles and ties);
    # otherwise the top-voted candidate of THIS round.
    arrange(desc(coalesce(.is_winner, FALSE)), desc(candidate_votes)) %>%
    slice(1) %>%
    ungroup() %>%
    # A Hauptwahl leader who lost the runoff is a losing candidate: an own-name
    # label of theirs becomes the plain list type, as in mayoral_candidates
    # (code/shared/bb_own_name_label.R). Person = pair_key, else the name.
    mutate(.key = coalesce(na_if(as.character(pair_key), ""),
                           tolower(trimws(as.character(candidate_name))))) %>%
    (function(top) {
      sw <- top %>% filter(round == "stichwahl") %>% transmute(ags, .sw_date = election_date, .sw_key = .key)
      pairs <- sw %>%
        inner_join(top %>% filter(round == "hauptwahl") %>% transmute(ags, .hw_date = election_date),
                   by = "ags", relationship = "many-to-many") %>%
        mutate(.gap = as.numeric(.sw_date - .hw_date)) %>%
        filter(.gap >= 0, .gap <= 120) %>%
        group_by(ags, .sw_date) %>% slice_min(.gap, n = 1, with_ties = FALSE) %>% ungroup() %>%
        group_by(ags, .hw_date) %>% slice_min(.sw_date, n = 1, with_ties = FALSE) %>% ungroup()
      top %>%
        left_join(pairs %>% transmute(ags, election_date = .hw_date, .hw_sw_key = .sw_key),
                  by = c("ags", "election_date")) %>%
        mutate(.lost = round == "hauptwahl" & !is.na(.hw_sw_key) & .key != .hw_sw_key,
               candidate_party = if_else(.lost, bb_generic_own_label(candidate_party,
                                           as.character(candidate_last_name),
                                           as.character(candidate_first_name)),
                                         candidate_party))
    })() %>%
    transmute(
      ags, ags_name, state, state_name, election_year, election_date,
      election_type, round,
      eligible_voters = as.numeric(eligible_voters),
      number_voters = as.numeric(number_voters),
      valid_votes = as.numeric(valid_votes),
      invalid_votes = as.numeric(invalid_votes),
      turnout = as.numeric(turnout),
      # a round that seated nobody, or whose result is unknown, has no winner
      winner_party = if_else(.no_winner, NA_character_, candidate_party),
      winner_votes = if_else(.no_winner, NA_real_, as.numeric(candidate_votes)),
      winner_voteshare = if_else(.no_winner, NA_real_, as.numeric(candidate_voteshare))
    )

  cat("Brandenburg: Processed", nrow(bb_clean), "round-results across",
      length(unique(bb_clean$election_year)), "years  (source:",
      basename(bb_file), ")\n")
  cat("  By type:\n"); print(table(bb_clean$election_type))
  all_mayoral_data[["brandenburg"]] <- bb_clean
} else {
  cat("Note: BB parsed data not found at", bb_file, "\n")
  cat("  Run 00_bb_lwl_parse.py (and 00_bb_scrape.py) first.\n")
}

# ============================================================================
# SACHSEN-ANHALT
# ============================================================================
# Bürgermeister-/Oberbürgermeisterwahlen — HYBRID of two sources:
#
#   (1) st_stala_parsed.csv (PRIMARY): Statistisches Landesamt Sachsen-Anhalt
#       "Datensatzbeschreibung Bürgermeisterwahlen" extract (bmbm.csv, Stand
#       26.02.2025), parsed by 00_st_stala_parse.py. 218 Gemeinden × most-
#       recent election, covering 2019-11-10 through 2026-02-15 (matches the
#       7-year Amtszeit window). Candidate-level with full names + party +
#       both rounds. Includes an explicit `is_winner` flag from the row-level
#       "Elected" record — more reliable than rank when a Ja/Nein vote polled
#       <50% or when a name has a Dr. title.
#
#   (2) st_bm_parsed.csv (FALLBACK): Landeswahlleiter portal scrape by
#       00_st_scrape.py (bm24/bm25/bm26). Covers 5 (ags, date) pairs
#       post-2026-02-15 that are NOT yet in the StaLA extract, plus a single
#       candidate (Genthin 2024, row 118 corruption) that the StaLA
#       CSV is missing due to a garbled B08/B09 record.
#
# Merge rule (transparent, deterministic):
#   - Start with all StaLA rows.
#   - Append portal rows for (ags, election_date) NOT present in StaLA.
#   - Append portal candidate rows for (ags, election_date) that IS in StaLA
#     but whose (round, candidate_last_name) is NOT — this recovers the
#     Genthin 8th-candidate record without disturbing anything else.
#   Then aggregate to winner-level per (ags, election_date, round).

cat("\n=== Processing Sachsen-Anhalt mayoral elections ===\n")

st_stala_file  <- "data/mayoral_elections/raw/sachsen_anhalt/st_stala_parsed.csv"
st_portal_file <- "data/mayoral_elections/raw/sachsen_anhalt/st_bm_parsed.csv"

st_col_classes <- list(character = c("ags", "ags_name", "state",
    "state_name", "election_date", "candidate_party",
    "candidate_name", "candidate_last_name", "candidate_first_name",
    "round"))

if (file.exists(st_stala_file)) {
  st_stala <- fread(st_stala_file, encoding = "UTF-8", colClasses = st_col_classes)

  if (file.exists(st_portal_file)) {
    st_portal <- fread(st_portal_file, encoding = "UTF-8", colClasses = st_col_classes)
    # Portal file lacks these StaLA-only columns; fill them so bind_rows aligns.
    if (!"candidate_title" %in% names(st_portal)) st_portal[, candidate_title := NA_character_]
    if (!"is_winner"       %in% names(st_portal)) st_portal[, is_winner       := NA]
  } else {
    st_portal <- st_stala[0]   # empty of same schema — falls through cleanly
  }

  stala_pairs <- unique(st_stala[, .(ags, election_date)])
  st_portal[, candidate_votes := as.numeric(candidate_votes)]
  st_stala[, candidate_votes := as.numeric(candidate_votes)]

  # (a) portal-only elections — take everything for AGS-dates StaLA doesn't cover
  portal_extras <- st_portal[!stala_pairs, on = c("ags", "election_date")]

  # ... but drop portal "extras" that are really a StaLA election under a wrong
  # date. Fingerprint = round + Gültige + the ordered multiset of candidate
  # votes; identical fingerprints for one AGS at two dates mean one election.
  # (StaLA's historical file dates Zerbst/Anhalt's Bürgermeisterwahl 2026-02-08;
  #  the portal page carries the byte-identical result as 2026-04-12.)
  round_fp <- function(dt) {
    x <- dt[!is.na(candidate_votes)][order(ags, election_date, round, candidate_votes)]
    if (!nrow(x)) return(x[, .(ags, election_date, round, fp = character(0))])
    x[, .(fp = paste0(round[1], "~", valid_votes[1], "~",
                      paste(candidate_votes, collapse = "|"))),
      by = .(ags, election_date, round)]
  }
  if (nrow(portal_extras)) {
    dup_keys <- round_fp(portal_extras)[round_fp(st_stala), on = c("ags", "fp"),
                                        nomatch = 0][
      election_date != i.election_date, .(ags, election_date, round)]
    if (nrow(dup_keys)) {
      cat("  Dropping ", nrow(dup_keys),
          " portal round(s) duplicating a StaLA round at another date\n", sep = "")
      portal_extras <- portal_extras[!dup_keys, on = c("ags", "election_date", "round")]
    }
  }

  # (b) portal candidates missing from StaLA in shared elections. A portal row
  # is dropped as a duplicate if StaLA has ANY row in the same (ags, date, round)
  # that matches on candidate_last_name OR candidate_first_name OR
  # candidate_votes (case-insensitive). Catches a Genthin surname typo (same
  # votes) and a Barleben off-by-one scrape (same name). Keeps genuinely
  # missing candidates (the Genthin record with 96 votes).
  st_portal[, .row_id := .I]
  portal_shared <- st_portal[stala_pairs, on = c("ags", "election_date"), nomatch = 0]

  claim_set <- function(dt, col, id_col = NULL) {
    vals <- as.character(.subset2(dt, col))
    keep <- !is.na(vals) & nzchar(trimws(vals))
    if (col == "candidate_votes") {
      vals[keep] <- paste0("V:", vals[keep])
    } else {
      vals[keep] <- paste0("N:", tolower(vals[keep]))
    }
    out <- data.table(ags = dt$ags[keep], election_date = dt$election_date[keep],
                      round = dt$round[keep], claim_key = vals[keep])
    if (!is.null(id_col)) out[, (id_col) := dt[[id_col]][keep]]
    out
  }
  stala_claims <- unique(rbindlist(list(
    claim_set(st_stala, "candidate_last_name"),
    claim_set(st_stala, "candidate_first_name"),
    claim_set(st_stala, "candidate_votes")
  )))
  portal_claims <- rbindlist(list(
    claim_set(portal_shared, "candidate_last_name", ".row_id"),
    claim_set(portal_shared, "candidate_first_name", ".row_id"),
    claim_set(portal_shared, "candidate_votes", ".row_id")
  ))

  matched_ids <- unique(portal_claims[stala_claims,
                                      on = c("ags", "election_date", "round", "claim_key"),
                                      nomatch = 0]$.row_id)
  portal_supp <- portal_shared[!.row_id %in% matched_ids]
  st_portal[, .row_id := NULL]
  portal_supp[, .row_id := NULL]

  st_raw <- rbindlist(list(st_stala, portal_extras, portal_supp),
                      use.names = TRUE, fill = TRUE)

  cat("  Sources merged: StaLA=", nrow(st_stala),
      "candidate rows, portal-only elections=", nrow(portal_extras),
      "rows, portal supplements=", nrow(portal_supp), "rows\n", sep = "")

  st_prepped <- st_raw %>%
    mutate(election_date = as.Date(election_date),
           election_year = as.integer(election_year),
           candidate_votes = as.numeric(candidate_votes))
  if (!"flag_shared_ags" %in% names(st_prepped)) st_prepped$flag_shared_ags <- NA
  # Split key: the Gemeinde name, but ONLY where the source itself flags the AGS
  # as shared. Using ags_name unconditionally would be unsafe — the StaLA and the
  # portal file spell five Gemeinde names differently (Osterburg is even
  # truncated), so a portal supplement row would split its own election in two.
  st_prepped <- st_prepped %>%
    mutate(.shared_key = ifelse(flag_shared_ags %in% TRUE, ags_name, NA_character_))

  # ags_name MUST be part of the key. For a handful of 1994-2001 elections the
  # source's "AGS am Wahltag" column carries the POST-merger code, so two
  # then-independent Gemeinden share one AGS on one day (flag_shared_ags). With
  # only (ags, date, round) the slice(1) silently discarded the second Gemeinde's
  # whole election — 3 elections vanished (Heideloh, Cosa, Dannefeld) and, worse,
  # in 01b their elected mayors were demoted to losing candidates of the other
  # Gemeinde's election and then anonymised, erasing 3 real mayors.
  n_elections_pre <- st_prepped %>%
    distinct(ags, .shared_key, election_date, round) %>% nrow()

  st_clean <- st_prepped %>%
    group_by(ags, .shared_key, election_date, round) %>%
    arrange(desc(candidate_votes)) %>%
    slice(1) %>%
    ungroup() %>%
    transmute(
      ags, ags_name, state, state_name, election_year, election_date,
      election_type, round,
      eligible_voters = as.numeric(eligible_voters),
      number_voters = as.numeric(number_voters),
      valid_votes = as.numeric(valid_votes),
      invalid_votes = as.numeric(invalid_votes),
      turnout = as.numeric(turnout),
      winner_party = candidate_party,
      winner_votes = candidate_votes,
      winner_voteshare = as.numeric(candidate_voteshare),
      # source flag: this AGS is shared with another Gemeinde on this date
      flag_shared_ags = as.logical(flag_shared_ags)
    )

  # The slice must lose ROWS, never ELECTIONS.
  stopifnot(nrow(st_clean) == n_elections_pre)

  cat("Sachsen-Anhalt: Processed", nrow(st_clean), "round-results across",
      length(unique(st_clean$election_year)), "years\n")
  cat("  By type:\n"); print(table(st_clean$election_type))
  all_mayoral_data[["sachsen_anhalt"]] <- st_clean
} else {
  cat("Note: ST StaLA data not found at", st_stala_file, "\n")
  cat("  Run 00_st_stala_parse.py first to generate the data.\n")
}

# ============================================================================
# HESSEN
# ============================================================================
# FULL HISTORICAL series 1993-2026: Bürgermeister-/Oberbürgermeister- und
# Landratswahlen from the HSL file "Direktwahlen in Hessen seit 1993" (Stand
# 17.07.2026, supplied on request), parsed by 00_he_hist_parse.py into
# he_hist_parsed.csv — every Wahlvorschlag with votes + full counts + winner
# party/gender, but NO candidate names (HSL data-protection redaction). The
# parser grafts winner names from he_parsed.csv (May-2026 B VII m XLSX +
# 2024-PDF fallback, ~441 names) and all 2026 candidate names from the
# hessenschau scrape, so this ONE file supersedes the old snapshot-only
# `hessen` block. Winners are flagged via is_winner (max-votes Wahlvorschlag
# of a decisive round; the Ahnatal 2020 exact tie is broken by the source's
# winner column = Losentscheid). Single-candidate rounds are Ja/Nein votes
# (candidate votes < valid_votes). Landratswahl rows are routed to the landrat
# dataset by the split at the end of this script. Falls back to the old
# snapshot he_parsed.csv when the historical intermediate is absent.

cat("\n=== Processing Hessen mayoral/Landrat elections ===\n")

he_file <- pc26_source("data/mayoral_elections/raw/hessen/he_hist_parsed.csv")
if (!file.exists(he_file)) he_file <- "data/mayoral_elections/raw/hessen/he_parsed.csv"

if (file.exists(he_file)) {
  he_raw <- fread(he_file, encoding = "UTF-8",
                  colClasses = list(character = c("ags", "ags_name", "state",
                    "state_name", "election_date", "candidate_party",
                    "candidate_name", "round")))

  he_clean <- he_raw %>%
    mutate(election_date = as.Date(election_date),
           election_year = as.integer(election_year),
           is_winner = as.logical(is_winner),
           candidate_votes = as.numeric(candidate_votes),
           candidate_voteshare = as.numeric(candidate_voteshare)) %>%
    # The winner is flagged explicitly (often has NA votes when not Wahlvorschlag 1),
    # so pick the is_winner row; fall back to any row for the non-decisive Hauptwahl.
    group_by(ags, election_date, round) %>%
    arrange(desc(is_winner), desc(candidate_votes)) %>%
    slice(1) %>%
    ungroup() %>%
    transmute(
      ags, ags_name, state, state_name, election_year, election_date,
      election_type, round,
      eligible_voters = as.numeric(eligible_voters),
      number_voters = as.numeric(number_voters),
      valid_votes = as.numeric(valid_votes),
      invalid_votes = as.numeric(invalid_votes),
      turnout = as.numeric(turnout),
      winner_party = if_else(is_winner & nzchar(candidate_party), candidate_party, NA_character_),
      winner_votes = if_else(is_winner, candidate_votes, NA_real_),
      winner_voteshare = if_else(is_winner, candidate_voteshare, NA_real_)
    )

  # Landratswahl Schwalm-Eder-Kreis 08./29.11.2026 (votemanager; he_landrat_2026.R)
  source("code/mayoral_elections/he_landrat_2026.R")
  he26lr_u <- he26lr_unharm_rows()
  # A later HSL table or votemanager supplement that holds this election
  # (on any date from October 2026) would duplicate it.
  if (any(he_clean$ags %in% he26lr_u$ags & he_clean$election_date >= as.Date("2026-10-01"))) {
    stop("Hessen 2026: Schwalm-Eder Landrat 2026 is already in another Hessen ",
         "source; drop he_landrat_2026.R")
  }
  he_clean <- bind_rows(he_clean, he26lr_u)

  cat("Hessen: Processed", nrow(he_clean), "round-results across",
      length(unique(he_clean$election_year)), "years\n")
  cat("  By type:\n"); print(table(he_clean$election_type))
  all_mayoral_data[["hessen"]] <- he_clean
} else {
  cat("Note: HE parsed data not found at", he_file, "\n")
  cat("  Run 00_he_parse.py first to generate the data.\n")
}

# ============================================================================
# BAYERN — Kommunalwahl 2026 (8 March, Stichwahl 22 March)
# ============================================================================
# The main Bayern source ("Wahlen seit 1945", Stand 2025-11) ends at 2025, so the
# 8/22 March 2026 Kommunalwahl (Bürgermeister/OB + Landrat) is added separately
# from the Bayerisches Landesamt Mandatsträger XLSX, parsed by
# 00_by_kommunalwahl2026_parse.py into
# data/mayoral_elections/raw/bayern/by2026_parsed.csv (candidate-level long: one
# row per Wahlvorschlag per round; party = Kennwort, votes = gültige Stimmen;
# winner name/gender/birth year from the Mandatsträger sheet). Only Wahltag-2026
# rows are kept (no overlap with the historical file). Landratswahl rows split to
# the landrat dataset at the end. Aggregate to winner-level per round, like MV/BB.

cat("\n=== Processing Bayern Kommunalwahl 2026 ===\n")

by26_file <- "data/mayoral_elections/raw/bayern/by2026_parsed.csv"

if (file.exists(by26_file)) {
  by26_raw <- fread(by26_file, encoding = "UTF-8",
                    colClasses = list(character = c("ags", "ags_name", "state",
                      "state_name", "election_date", "candidate_party",
                      "candidate_name", "round")))

  by26_clean <- by26_raw %>%
    mutate(election_date = as.Date(election_date),
           election_year = as.integer(election_year)) %>%
    group_by(ags, election_date, round) %>%
    arrange(desc(candidate_votes)) %>%
    slice(1) %>%
    ungroup() %>%
    transmute(
      ags, ags_name, state, state_name, election_year, election_date,
      election_type, round,
      eligible_voters = as.numeric(eligible_voters),
      number_voters = as.numeric(number_voters),
      valid_votes = as.numeric(valid_votes),
      invalid_votes = as.numeric(invalid_votes),
      turnout = as.numeric(turnout),
      winner_party = if_else(nzchar(candidate_party), candidate_party, NA_character_),
      winner_votes = as.numeric(candidate_votes),
      winner_voteshare = as.numeric(candidate_voteshare)
    )

  cat("Bayern 2026: Processed", nrow(by26_clean), "round-results\n")
  cat("  By type:\n"); print(table(by26_clean$election_type))
  all_mayoral_data[["bayern_2026"]] <- by26_clean
} else {
  cat("Note: BY 2026 parsed data not found at", by26_file, "\n")
  cat("  Run 00_by_kommunalwahl2026_parse.py first to generate the data.\n")
}

# ============================================================================
# HESSEN — Kommunalwahl 2026 (15 March, Stichwahl 29 March / 12 April)
# ============================================================================
# The Hessisches Statistisches Landesamt has not yet published the 2026 direct
# elections in its "B VII m Direktwahlen" report (latest issue: May 2024, the
# `hessen` block above). Until then the 2026 elections (15 March Kommunalwahl +
# Stichwahlen + 2026 by-elections) are scraped from the hessenschau result pages
# by 00_he_kommunalwahl2026_scrape.py into he2026_parsed.csv. That source is
# PERCENTAGE-ONLY (like RLP): candidate_voteshare + turnout are known, but NO
# absolute vote counts -> valid_votes / winner_votes are NA. The winner is the
# decisive round's flagged candidate (top voteshare in the Stichwahl if held,
# else the Hauptwahl). No Landrat elections are in this source. No overlap with
# the May-2024 `hessen` block (different election dates).

cat("\n=== Processing Hessen Kommunalwahl 2026 (%-only) ===\n")

he26_file <- pc26_source("data/mayoral_elections/raw/hessen/he2026_parsed.csv")

if (file.exists(he26_file)) {
  he26_raw <- fread(he26_file, encoding = "UTF-8",
                    colClasses = list(character = c("ags", "ags_name", "state",
                      "state_name", "election_date", "candidate_party",
                      "candidate_name", "round")))

  he26_clean <- he26_raw %>%
    mutate(election_date = as.Date(election_date),
           election_year = as.integer(election_year),
           is_winner = as.logical(is_winner),
           candidate_voteshare = as.numeric(candidate_voteshare)) %>%
    # winner flagged on the decisive round; order by voteshare (votes are NA)
    group_by(ags, election_date, round) %>%
    arrange(desc(is_winner), desc(candidate_voteshare)) %>%
    slice(1) %>%
    ungroup() %>%
    transmute(
      ags, ags_name, state, state_name, election_year, election_date,
      election_type, round,
      eligible_voters = NA_real_, number_voters = NA_real_,
      valid_votes = NA_real_, invalid_votes = NA_real_,   # %-only source
      turnout = as.numeric(turnout),
      winner_party = if_else(is_winner & nzchar(candidate_party), candidate_party, NA_character_),
      winner_votes = NA_real_,
      winner_voteshare = if_else(is_winner, candidate_voteshare, NA_real_)
    )

  # The official HSL data (he_hist_parsed, `hessen` block) carries most 2026
  # cycles with FULL votes (and grafted hessenschau names)
  # for the Gemeinden it covers; drop those (ags, election_date) from the
  # hessenschau %-only scrape so each 2026 round has a single source.
  if (!is.null(all_mayoral_data[["hessen"]])) {
    xlsx26 <- all_mayoral_data[["hessen"]] %>%
      filter(election_year == 2026) %>% distinct(ags, election_date)
    n_before <- nrow(he26_clean)
    he26_clean <- he26_clean %>% anti_join(xlsx26, by = c("ags", "election_date"))
    cat("Hessen 2026: dropped", n_before - nrow(he26_clean),
        "%-only round-rows now covered with full votes by the XLSX\n")
  }

  cat("Hessen 2026: Processed", nrow(he26_clean), "round-results across",
      n_distinct(he26_clean$ags), "Gemeinden\n")
  cat("  By type:\n"); print(table(he26_clean$election_type))
  all_mayoral_data[["hessen_2026"]] <- he26_clean
} else {
  cat("Note: HE 2026 parsed data not found at", he26_file, "\n")
  cat("  Run 00_he_kommunalwahl2026_scrape.py first to generate the data.\n")
}

# ============================================================================
# COMBINE ALL DATA
# ============================================================================

cat("\n=== Combining all mayoral election data ===\n")

# Combine all states
mayoral_unharm <- bind_rows(all_mayoral_data)
# fread() leaves RFC-4180 doubled quotes un-collapsed in a quoted field
# ('LV ""Wir für X""' for 'LV "Wir für X"'; Bayern, Brandenburg and
# Sachsen-Anhalt labels). 03's norm_party() already collapses them for its
# comparisons; collapse them in the published label too (audit 2026-10-19).
mayoral_unharm$winner_party <- gsub('""', '"', mayoral_unharm$winner_party, fixed = TRUE)
# Only Sachsen-Anhalt's source supplies flag_shared_ags; make sure the column
# exists even if that block did not run, so the select() below never errors.
if (!"flag_shared_ags" %in% names(mayoral_unharm)) mayoral_unharm$flag_shared_ags <- NA

mayoral_unharm <- mayoral_unharm %>%
  arrange(state, ags, election_year, election_date) %>%
  # Ensure consistent column types
  mutate(
    ags = as.character(ags),
    state = as.character(state),
    election_year = as.numeric(election_year),
    election_date = as.Date(election_date),
    round = as.character(round),
    eligible_voters = as.numeric(eligible_voters),
    number_voters = as.numeric(number_voters),
    valid_votes = as.numeric(valid_votes),
    invalid_votes = as.numeric(invalid_votes),
    turnout = as.numeric(turnout),
    winner_votes = as.numeric(winner_votes),
    winner_voteshare = as.numeric(winner_voteshare),
    # Only Bayern computes this; default every other state to FALSE (not superseded)
    flag_superseded = dplyr::coalesce(as.logical(flag_superseded), FALSE),
    # Only Sachsen-Anhalt's source supplies this (an AGS the source shares with a
    # second Gemeinde on the same day); NA everywhere else means "not applicable".
    flag_shared_ags = as.logical(flag_shared_ags)
  ) %>%
  # Ensure all required columns are present
  select(ags, ags_name, state, state_name, election_year, election_date, election_type,
         round, eligible_voters, number_voters, valid_votes, invalid_votes, turnout,
         winner_party, winner_votes, winner_voteshare, flag_superseded, flag_shared_ags)

# Summary
cat("\n=== Summary ===\n")
cat("Total elections:", nrow(mayoral_unharm), "\n")
cat("By state:\n")
print(table(mayoral_unharm$state_name, mayoral_unharm$election_year))

# Check for duplicates (may be due to multiple rounds - first round vs. runoff)
duplicates <- mayoral_unharm %>%
  count(ags, election_year, election_date) %>%
  filter(n > 1)

if (nrow(duplicates) > 0) {
  cat("\nWarning: Found", nrow(duplicates), "duplicate election records\n")
  cat("These may be multiple rounds (first round vs. runoff) - keeping all records\n")
  print(duplicates)
  
  # For now, we keep all records as they may represent different election rounds
  # If needed, we can add a round indicator later
}

# ============================================================================
# SPLIT MAYORAL VS LANDRAT
# ============================================================================
# Landrat (county/Städteregion head) elections live in their own dataset —
# they cover different geographic units (Kreise, AGS ending in "000") and
# require county-level harmonization rather than municipal-level.

mayoral_types <- c("Bürgermeisterwahl", "Oberbürgermeisterwahl",
                   "VG-Bürgermeisterwahl", "SG-Bürgermeisterwahl")

# A Landratswahl is by definition a Kreis-level office, so its AGS must be a
# Kreis code ending in "000". Any row typed Landratswahl on a municipal AGS is a
# source mislabel and would otherwise sit in the Landrat dataset as a phantom
# county. Two such rows exist:
#   * 03241001 Hannover 2013 — the Landeshauptstadt's Oberbürgermeisterwahl
#     (Sept/Oct 2013, ~402k eligible voters, i.e. the city and not the ~900k
#     Region Hannover). The same AGS already appears in mayoral as an
#     Oberbürgermeisterwahl for 2006.
#   * 09178123 Fahrenzhausen 1945 — the Bayern source gives Amtstitel
#     "Landrat/Landrätin" for this one post-war installation, while every later
#     record for the same Gemeinde is a Bürgermeister; it is the only one of
#     ~1,100 Landrat-titled Bayern rows without a "000" suffix.
# Rather than hard-coding either, infer the municipal office from the same AGS's
# other records and fall back to Bürgermeisterwahl.
lr_misfiled <- mayoral_unharm$election_type == "Landratswahl" &
  !grepl("000$", mayoral_unharm$ags)
if (any(lr_misfiled)) {
  muni_office <- mayoral_unharm %>%
    filter(election_type %in% c("Bürgermeisterwahl", "Oberbürgermeisterwahl")) %>%
    distinct(ags, election_type) %>%
    group_by(ags) %>% slice(1) %>% ungroup() %>%
    rename(inferred_type = election_type)
  fixed <- mayoral_unharm[lr_misfiled, ] %>%
    left_join(muni_office, by = "ags") %>%
    mutate(election_type = coalesce(inferred_type, "Bürgermeisterwahl")) %>%
    select(-inferred_type)
  cat("\nReclassified", sum(lr_misfiled),
      "Landratswahl row(s) on a municipal AGS:\n")
  print(fixed %>% distinct(ags, ags_name, election_year, election_type))
  mayoral_unharm <- bind_rows(mayoral_unharm[!lr_misfiled, ], fixed)
}

# A Hauptwahl and its Stichwahl are one contest and must land in the same
# dataset. Office is read from the result page, and a runoff page does not
# always repeat the office name — Region Hannover's 2006 Hauptwahl says
# "Regionspräsident" while its Stichwahl two weeks later does not, which left
# the runoff behind in the mayoral file after the Hauptwahl moved to Landrat.
# Propagate Landratswahl across every round of the same contest.
lr_cycles <- mayoral_unharm %>%
  filter(election_type == "Landratswahl") %>%
  distinct(ags, election_year)
if (nrow(lr_cycles) > 0) {
  stragglers <- mayoral_unharm$election_type != "Landratswahl" &
    paste(mayoral_unharm$ags, mayoral_unharm$election_year) %in%
      paste(lr_cycles$ags, lr_cycles$election_year)
  if (any(stragglers)) {
    cat("\nRetyped", sum(stragglers),
        "round(s) whose Hauptwahl is a Landratswahl:\n")
    print(mayoral_unharm[stragglers, ] %>%
            distinct(ags, ags_name, election_date, round, election_type))
    mayoral_unharm$election_type[stragglers] <- "Landratswahl"
  }
}

# flag_superseded and flag_shared_ags are scoped to the mayoral datasets; the
# Landrat dataset has its own downstream combine pipeline, so drop both columns
# from the Landrat split to keep landrat_unharm's schema unchanged.
landrat_unharm <- mayoral_unharm %>% filter(election_type == "Landratswahl") %>%
  select(-flag_superseded, -flag_shared_ags)
mayoral_unharm <- mayoral_unharm %>% filter(election_type %in% mayoral_types)

cat("\nDataset split:\n")
cat("  mayoral_unharm:", nrow(mayoral_unharm), "rows (",
    paste(mayoral_types, collapse = " / "), ")\n")
cat("  landrat_unharm:", nrow(landrat_unharm), "rows (Landratswahl)\n")

# ============================================================================
# SAVE DATA
# ============================================================================

cat("\n=== Saving data ===\n")

# Mayoral output
write_rds(mayoral_unharm, "data/mayoral_elections/final/mayoral_unharm.rds", compress = "gz")
fwrite(mayoral_unharm, "data/mayoral_elections/final/mayoral_unharm.csv")

# Landrat output (new standalone dataset)
dir.create("data/landrat_elections/final", recursive = TRUE, showWarnings = FALSE)
write_rds(landrat_unharm, "data/landrat_elections/final/landrat_unharm.rds", compress = "gz")
fwrite(landrat_unharm, "data/landrat_elections/final/landrat_unharm.csv")

cat("Data saved to:\n")
cat("  - data/mayoral_elections/final/mayoral_unharm.rds\n")
cat("  - data/mayoral_elections/final/mayoral_unharm.csv\n")
cat("  - data/landrat_elections/final/landrat_unharm.rds\n")
cat("  - data/landrat_elections/final/landrat_unharm.csv\n")

cat("\n=== Done ===\n")

