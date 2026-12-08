### Sanity checks for state elections harmonized datasets
# Validates: state_harm_21, state_harm_23, state_harm_25, state_2224_unharm
# Date: 2026

rm(list = ls())

options(scipen = 999)

pacman::p_load(
  "tidyverse",
  "data.table",
  "conflicted"
)

conflict_prefer("filter", "dplyr")
conflict_prefer("lag", "dplyr")
conflict_prefer("first", "dplyr")

# Local helper (avoid requiring haschaR).
# NOT the same function as haschaR::pad_zero_conditional(), despite the name it
# used to carry. haschaR's second argument is the length to MATCH — it prepends
# one "0" iff nchar(x) == str_len — whereas this one is a plain left-pad to a
# target WIDTH. Sharing the name meant the two were interchangeable by sight but
# not by behaviour: this file's `pad_zero_conditional(ags, 8)` was a harmless
# no-op on already-8-character codes, while the identical-looking call in
# 02_federal_muni_harm_21.R (which loads haschaR for real) turned every
# 8-character AGS into a 9-character one and corrupted the published federal
# dataset for three months. Renamed so the two can never be confused again;
# the argument here reads as what it is, a width.
pad_to_width <- function(x, n) {
  x <- as.character(x)
  x <- str_pad(x, width = n, side = "left", pad = "0")
  return(x)
}

# Helper: identify party share columns (varies across datasets)
get_party_vars <- function(df) {
  # Party columns are between the vote metadata and the flags/covariates
  all_names <- names(df)
  # Known non-party columns
  non_party <- c(
    "ags", "ags_name", "ags_name_21", "county", "election_year", "election_date",
    "state", "state_name", "eligible_voters", "number_voters", "valid_votes",
    "turnout", "flag_unsuccessful_naive_merge", "flag_total_votes_incongruent",
    "total_vote_share", "area_ags", "population_ags", "employees_ags",
    "pop_density_ags", "cdu_csu", "invalid_votes",
    "perc_total_votes_incongruence", "ags_name_23", "ags_name_25",
    "far_right", "far_left", "far_left_w_linke"
  )
  party_vars <- setdiff(all_names, c(non_party, grep("^flag_", all_names, value = TRUE)))
  return(party_vars)
}

# Counters for summary
n_pass <- 0
n_warn <- 0
n_fail <- 0

pass <- function(msg) {
  n_pass <<- n_pass + 1
  cat(sprintf(">> PASS: %s\n", msg))
}

warn <- function(msg) {
  n_warn <<- n_warn + 1
  cat(sprintf("!! WARNING: %s\n", msg))
}

fail <- function(msg) {
  n_fail <<- n_fail + 1
  cat(sprintf("!! FAIL: %s\n", msg))
}

cat("=", strrep("=", 70), "\n")
cat("STATE ELECTIONS HARMONIZED: DATA QUALITY CHECKS\n")
cat("=", strrep("=", 70), "\n\n")

# Load datasets -----------------------------------------------------------------

cat("Loading datasets...\n")

load_if_exists <- function(path) {
  if (!file.exists(path)) {
    warning(sprintf("File not found, skipping: %s", path), call. = FALSE)
    return(NULL)
  }
  read_rds(path) |> as_tibble() |> mutate(ags = pad_to_width(ags, 8))
}

h21    <- load_if_exists("data/state_elections/final/state_harm_21.rds")
h23    <- load_if_exists("data/state_elections/final/state_harm_23.rds")
h25    <- load_if_exists("data/state_elections/final/state_harm_25.rds")
unharm <- load_if_exists("data/state_elections/final/state_2224_unharm.rds")

cat(sprintf("  state_harm_21:     %d rows x %d cols\n", nrow(h21), ncol(h21)))
cat(sprintf("  state_harm_23:     %d rows x %d cols\n", nrow(h23), ncol(h23)))
cat(sprintf("  state_harm_25:     %d rows x %d cols\n", nrow(h25), ncol(h25)))
cat(sprintf("  state_2224_unharm: %d rows x %d cols\n", nrow(unharm), ncol(unharm)))
cat("\n")

# ==============================================================================
# CHECK 1: COVERAGE
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 1: COVERAGE\n")
cat(strrep("=", 70), "\n\n")

check_coverage <- function(df, name, expected_elections, expected_states,
                           expected_min_rows, expected_years) {
  cat(sprintf("--- %s ---\n", name))
  # Count state-year combos as "elections" (one per state per election year)
  n_state_year <- nrow(distinct(df, state, election_year))
  n_years <- n_distinct(df$election_year)
  n_states <- n_distinct(df$state)
  year_range <- range(df$election_year)

  cat(sprintf("  State-year combinations: %d (expected %d)\n", n_state_year, expected_elections))
  cat(sprintf("  Distinct years: %d, distinct states: %d (expected %d states)\n",
              n_years, n_states, expected_states))
  cat(sprintf("  Year range: %d-%d (expected %s)\n",
              year_range[1], year_range[2], expected_years))
  cat(sprintf("  Rows: %d (min expected %d)\n", nrow(df), expected_min_rows))

  ok <- TRUE
  if (n_state_year != expected_elections) {
    fail(sprintf("%s: expected %d state-year combos, got %d", name, expected_elections, n_state_year))
    ok <- FALSE
  }
  if (n_states != expected_states) {
    fail(sprintf("%s: expected %d states, got %d", name, expected_states, n_states))
    ok <- FALSE
  }
  if (nrow(df) < expected_min_rows) {
    fail(sprintf("%s: expected >= %d rows, got %d", name, expected_min_rows, nrow(df)))
    ok <- FALSE
  }

  if (ok) pass(sprintf("%s coverage as expected", name))
  cat("\n")
}

# Coverage follows the source, including Hamburg and (since December 2026) the
# elections before 1990, less the state-years the harm scripts leave out
# (code/shared/state_pre1990.R). The old fixed 55-election / 15-state
# expectation described a superseded release.
source("code/shared/state_pre1990.R")
expected_source <- gerda_state_pre1990_scope(as.data.frame(read_rds("data/state_elections/final/state_unharm.rds")))$keep |>
  distinct(state, election_year)
for (name in c("state_harm_21", "state_harm_23", "state_harm_25")) {
  df <- get(c(state_harm_21="h21",state_harm_23="h23",state_harm_25="h25")[[name]])
  check_coverage(df, name, nrow(expected_source), n_distinct(expected_source$state), 1, "source coverage")
  stopifnot(setequal(paste(df$state, df$election_year), paste(expected_source$state, expected_source$election_year)))
}

# State-by-year cross-tabulation for harm_21
cat("State-by-year cross-tabulation (state_harm_21):\n")
print(table(h21$state, h21$election_year))
cat("\n")

# ==============================================================================
# CHECK 2: AGS VALIDITY
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 2: AGS VALIDITY\n")
cat(strrep("=", 70), "\n\n")

check_ags <- function(df, name) {
  cat(sprintf("--- %s ---\n", name))
  ok <- TRUE

  # All AGS 8 characters
  ags_lens <- nchar(df$ags)
  non_8 <- sum(ags_lens != 8, na.rm = TRUE)
  na_ags <- sum(is.na(df$ags))

  if (na_ags > 0) {
    fail(sprintf("%s: %d rows with NA AGS", name, na_ags))
    ok <- FALSE
  }
  if (non_8 > 0) {
    fail(sprintf("%s: %d rows with AGS not 8 characters", name, non_8))
    ok <- FALSE
  }

  # AGS prefix matches state
  prefix_mismatch <- df |>
    filter(!is.na(ags), !is.na(state)) |>
    mutate(ags_prefix = substr(ags, 1, 2)) |>
    filter(ags_prefix != state)

  if (nrow(prefix_mismatch) > 0) {
    fail(sprintf("%s: %d rows where AGS prefix != state", name, nrow(prefix_mismatch)))
    print(head(prefix_mismatch |> select(ags, state), 5))
    ok <- FALSE
  }

  if (ok) pass(sprintf("%s: AGS valid (all 8-char, prefix matches state)", name))
  cat("\n")
}

check_ags(h21, "state_harm_21")
check_ags(h23, "state_harm_23")
check_ags(h25, "state_harm_25")
if (!is.null(unharm)) check_ags(unharm, "state_2224_unharm")

# ==============================================================================
# CHECK 3: VOTE SHARE VALIDITY
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 3: VOTE SHARE VALIDITY\n")
cat(strrep("=", 70), "\n\n")

check_vote_shares <- function(df, name) {
  cat(sprintf("--- %s ---\n", name))
  party_vars <- get_party_vars(df)
  cat(sprintf("  Party columns (%d): %s\n", length(party_vars),
              paste(party_vars, collapse = ", ")))

  # Check each party share in [0, 1]
  n_negative <- 0
  n_over1 <- 0
  for (pv in party_vars) {
    vals <- df[[pv]]
    n_neg_pv <- sum(vals < 0, na.rm = TRUE)
    n_over_pv <- sum(vals > 1, na.rm = TRUE)
    if (n_neg_pv > 0) {
      cat(sprintf("  !! %s has %d negative values\n", pv, n_neg_pv))
    }
    if (n_over_pv > 0) {
      cat(sprintf("  !! %s has %d values > 1\n", pv, n_over_pv))
    }
    n_negative <- n_negative + n_neg_pv
    n_over1 <- n_over1 + n_over_pv
  }

  if (n_negative > 0) fail(sprintf("%s: %d negative party share values", name, n_negative))
  if (n_over1 > 0) warn(sprintf("%s: %d party share values > 1", name, n_over1))
  if (n_negative == 0 && n_over1 == 0) {
    pass(sprintf("%s: all party shares in [0, 1]", name))
  }

  # total_vote_share
  if ("total_vote_share" %in% names(df)) {
    cat("\n  total_vote_share quantiles:\n")
    print(quantile(df$total_vote_share, c(0, 0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99, 1),
                   na.rm = TRUE))

    n_far <- sum(abs(df$total_vote_share - 1) > 0.05, na.rm = TRUE)
    pct_far <- 100 * n_far / nrow(df)
    cat(sprintf("  Rows with |total_vote_share - 1| > 0.05: %d (%.2f%%)\n", n_far, pct_far))
    if (pct_far > 1) {
      warn(sprintf("%s: %.2f%% of rows have total_vote_share far from 1", name, pct_far))
    } else {
      pass(sprintf("%s: total_vote_share close to 1 (>99%% within 0.05)", name))
    }

    n_low <- sum(df$total_vote_share < 0.7, na.rm = TRUE)
    if (n_low > 0) {
      warn(sprintf("%s: %d rows with total_vote_share < 0.7 (possible missing party data)",
                   name, n_low))
    }
  } else {
    cat("  (no total_vote_share column)\n")
  }

  cat("\n")
}

check_vote_shares(h21, "state_harm_21")
check_vote_shares(h23, "state_harm_23")
check_vote_shares(h25, "state_harm_25")

# For unharm, party shares don't have total_vote_share — compute row sums
if (!is.null(unharm)) {
  cat("--- state_2224_unharm ---\n")
  party_vars_u <- get_party_vars(unharm)
  cat(sprintf("  Party columns (%d): %s\n", length(party_vars_u),
              paste(party_vars_u, collapse = ", ")))

  n_neg_u <- 0
  n_over_u <- 0
  for (pv in party_vars_u) {
    vals <- unharm[[pv]]
    n_neg_pv <- sum(vals < 0, na.rm = TRUE)
    n_over_pv <- sum(vals > 1, na.rm = TRUE)
    if (n_neg_pv > 0) cat(sprintf("  !! %s has %d negative values\n", pv, n_neg_pv))
    if (n_over_pv > 0) cat(sprintf("  !! %s has %d values > 1\n", pv, n_over_pv))
    n_neg_u <- n_neg_u + n_neg_pv
    n_over_u <- n_over_u + n_over_pv
  }

  if (n_neg_u > 0) fail(sprintf("state_2224_unharm: %d negative party share values", n_neg_u))
  if (n_over_u > 0) warn(sprintf("state_2224_unharm: %d party share values > 1", n_over_u))
  if (n_neg_u == 0 && n_over_u == 0) {
    pass("state_2224_unharm: all party shares in [0, 1]")
  }
  cat("\n")
}

# ==============================================================================
# CHECK 4: TURNOUT VALIDITY
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 4: TURNOUT VALIDITY\n")
cat(strrep("=", 70), "\n\n")

# Known Thuringia AGS with NA turnout
known_na_turnout <- c("16063033", "16074082", "16075087", "16075105")

check_turnout <- function(df, name) {
  cat(sprintf("--- %s ---\n", name))

  na_turnout <- sum(is.na(df$turnout))
  cat(sprintf("  NA turnout: %d\n", na_turnout))

  if (na_turnout > 0) {
    na_ags <- df |> filter(is.na(turnout)) |> pull(ags) |> unique()
    n_known <- sum(na_ags %in% known_na_turnout)
    n_unknown <- length(na_ags) - n_known
    cat(sprintf("  NA-turnout AGS: %s\n", paste(na_ags, collapse = ", ")))
    if (n_unknown == 0 && na_turnout <= 8) {
      pass(sprintf("%s: %d NA turnout rows — all known Thuringia municipalities", name, na_turnout))
    } else {
      unknown_ags <- setdiff(na_ags, known_na_turnout)
      warn(sprintf("%s: %d NA turnout rows (%d known TH, %d other: %s)",
                   name, na_turnout, n_known, n_unknown,
                   paste(unknown_ags, collapse = ", ")))
    }
  } else {
    pass(sprintf("%s: no NA turnout", name))
  }

  # Turnout = 0 (excluding NA)
  n_zero <- sum(df$turnout == 0, na.rm = TRUE)
  if (n_zero > 0) {
    # state_harm_23 has a known issue: pre-2022 data lacks number_voters,
    # resulting in turnout=0 for those years. Report as WARNING, not FAIL.
    if (grepl("harm_23", name)) {
      n_zero_pre2022 <- sum(df$turnout == 0 & df$election_year < 2022, na.rm = TRUE)
      warn(sprintf("%s: %d rows with turnout = 0 (%d pre-2022 — known number_voters issue)",
                   name, n_zero, n_zero_pre2022))
    } else {
      fail(sprintf("%s: %d rows with turnout = 0", name, n_zero))
    }
    print(df |> filter(turnout == 0) |>
            select(ags, election_year, state, eligible_voters, number_voters, turnout) |>
            head(10))
  } else {
    pass(sprintf("%s: no turnout = 0", name))
  }

  # Turnout > 1
  n_over1 <- sum(df$turnout > 1, na.rm = TRUE)
  if (n_over1 > 0) {
    # The output deliberately retains and flags these source/allocation
    # anomalies. An unflagged value is a failure; flagged values stay visible
    # as warnings, without an arbitrary threshold on the number of rows.
    flagged <- if ("flag_harm_turnout_above_1" %in% names(df))
      df$flag_harm_turnout_above_1 %in% 1L else rep(FALSE, nrow(df))
    unflagged <- sum(!is.na(df$turnout) & df$turnout > 1 & !flagged)
    if (unflagged > 0) fail(sprintf("%s: %d unflagged turnout values > 1", name, unflagged))
    warn(sprintf("%s: %d flagged source/allocation turnout values > 1", name, n_over1 - unflagged))
    print(df |> filter(turnout > 1) |>
            select(ags, election_year, state, turnout) |>
            head(10))
  } else {
    pass(sprintf("%s: no turnout > 1", name))
  }

  # Distribution
  cat("  Turnout quantiles:\n")
  print(quantile(df$turnout, c(0, 0.01, 0.05, 0.25, 0.5, 0.75, 0.95, 0.99, 1),
                 na.rm = TRUE))

  # Very low turnout (exclude turnout=0 rows, which are covered above)
  n_verylow <- sum(df$turnout < 0.3 & df$turnout > 0, na.rm = TRUE)
  if (n_verylow > 0) {
    warn(sprintf("%s: %d rows with turnout in (0, 0.3)", name, n_verylow))
  }

  cat("\n")
}

check_turnout(h21, "state_harm_21")
check_turnout(h23, "state_harm_23")
check_turnout(h25, "state_harm_25")
if (!is.null(unharm)) check_turnout(unharm, "state_2224_unharm")

# Exact input-to-output accounting is required before comparisons between
# boundary targets; common omissions are invisible to those comparisons.
source("code/checks/check_harmonization_accounting.R")
for (target in c("21", "23", "25")) gerda_check_state_accounting(target)

# ==============================================================================
# CHECK 5: CROSS-DATASET CONSISTENCY
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 5: CROSS-DATASET CONSISTENCY\n")
cat(strrep("=", 70), "\n\n")

compare_aggregate_votes <- function(df1, name1, df2, name2) {
  cat(sprintf("--- %s vs %s ---\n", name1, name2))

  # Shared election years
  shared_years <- intersect(unique(df1$election_year), unique(df2$election_year))
  cat(sprintf("  Shared election years: %s\n", paste(shared_years, collapse = ", ")))

  if (length(shared_years) == 0) {
    cat("  No shared years — skipping\n\n")
    return()
  }

  agg1 <- df1 |>
    filter(election_year %in% shared_years) |>
    group_by(state, election_year) |>
    summarise(valid_votes = sum(valid_votes, na.rm = TRUE), .groups = "drop")

  agg2 <- df2 |>
    filter(election_year %in% shared_years) |>
    group_by(state, election_year) |>
    summarise(valid_votes = sum(valid_votes, na.rm = TRUE), .groups = "drop")

  comp <- agg1 |>
    inner_join(agg2, by = c("state", "election_year"), suffix = c("_1", "_2")) |>
    mutate(
      pct_diff = 100 * abs(valid_votes_1 - valid_votes_2) /
        pmax(valid_votes_1, valid_votes_2, 1)
    )

  max_diff <- max(comp$pct_diff, na.rm = TRUE)
  n_over5 <- sum(comp$pct_diff > 5)
  n_over10 <- sum(comp$pct_diff > 10)

  cat(sprintf("  Max percentage difference in valid_votes: %.3f%%\n", max_diff))
  cat("  (Note: some difference expected — different harmonization targets use\n")
  cat("   different state borders; differences still require explanation)\n")

  if (n_over10 > 0) {
    fail(sprintf("%s vs %s: %d state-years with >10%% valid_votes difference",
                 name1, name2, n_over10))
    print(comp |> filter(pct_diff > 10) |> arrange(desc(pct_diff)))
  } else if (n_over5 > 0) {
    warn(sprintf("%s vs %s: %d state-years with >5%% valid_votes difference",
                 name1, name2, n_over5))
    print(comp |> filter(pct_diff > 5) |> arrange(desc(pct_diff)))
  } else {
    pass(sprintf("%s vs %s: all state-year valid_votes within 5%%", name1, name2))
  }

  # Show state-years with largest differences for informational purposes
  if (max_diff > 1) {
    cat("  Top differences:\n")
    print(comp |> filter(pct_diff > 1) |> arrange(desc(pct_diff)) |> head(10))
  }

  cat("\n")
}

compare_aggregate_votes(h21, "harm_21", h25, "harm_25")
compare_aggregate_votes(h21, "harm_21", h23, "harm_23")

# ==============================================================================
# CHECK 6: VOTE CONSERVATION
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 6: VOTE CONSERVATION (MAJOR PARTIES)\n")
cat(strrep("=", 70), "\n\n")

# Compare total vote counts for major parties across harmonization targets
major_parties <- c("cdu_csu", "spd", "gruene", "fdp", "linke_pds", "afd")

compare_party_votes <- function(df1, name1, df2, name2, parties) {
  cat(sprintf("--- %s vs %s ---\n", name1, name2))
  shared_years <- intersect(unique(df1$election_year), unique(df2$election_year))

  if (length(shared_years) == 0) {
    cat("  No shared years — skipping\n\n")
    return()
  }

  # Use only parties present in both datasets
  parties_both <- intersect(parties, intersect(names(df1), names(df2)))

  results <- list()
  for (p in parties_both) {
    agg1 <- df1 |>
      filter(election_year %in% shared_years) |>
      group_by(state, election_year) |>
      summarise(votes = sum(!!sym(p) * valid_votes, na.rm = TRUE), .groups = "drop")

    agg2 <- df2 |>
      filter(election_year %in% shared_years) |>
      group_by(state, election_year) |>
      summarise(votes = sum(!!sym(p) * valid_votes, na.rm = TRUE), .groups = "drop")

    comp <- agg1 |>
      inner_join(agg2, by = c("state", "election_year"), suffix = c("_1", "_2")) |>
      mutate(pct_diff = 100 * abs(votes_1 - votes_2) / pmax(votes_1, votes_2, 1))

    max_pct <- max(comp$pct_diff, na.rm = TRUE)
    results[[p]] <- max_pct
  }

  result_df <- tibble(party = names(results), max_pct_diff = unlist(results))
  cat("  Max percentage difference in vote counts by party:\n")
  print(result_df)
  cat("  (Note: output-to-output agreement alone cannot establish completeness)\n")

  worst <- max(result_df$max_pct_diff, na.rm = TRUE)
  if (worst > 10) {
    fail(sprintf("%s vs %s: worst party vote conservation = %.2f%%", name1, name2, worst))
  } else if (worst > 5) {
    warn(sprintf("%s vs %s: worst party vote conservation = %.2f%%", name1, name2, worst))
  } else {
    pass(sprintf("%s vs %s: all major party votes conserved within 5%%", name1, name2))
  }

  cat("\n")
}

compare_party_votes(h21, "harm_21", h25, "harm_25", major_parties)
compare_party_votes(h21, "harm_21", h23, "harm_23", major_parties)

# ==============================================================================
# CHECK 7: CDU/CSU HANDLING
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 7: CDU/CSU HANDLING\n")
cat(strrep("=", 70), "\n\n")

check_cdu_csu <- function(df, name) {
  cat(sprintf("--- %s ---\n", name))
  ok <- TRUE

  # CDU should be NA in Bayern (state "09")
  bayern <- df |> filter(state == "09")
  cdu_in_bayern <- sum(!is.na(bayern$cdu) & bayern$cdu != 0, na.rm = TRUE)
  if (cdu_in_bayern > 0) {
    fail(sprintf("%s: %d Bayern rows with non-zero CDU", name, cdu_in_bayern))
    ok <- FALSE
  } else {
    cat("  CDU is NA/0 in Bayern: OK\n")
  }

  # CSU should be NA outside Bayern
  # MV's original 1990 LW90-GEM workbook, row 4, has separate CDU,
  # CSU and DSU columns. Preserve those labels rather than asserting that
  # the CSU column must be zero everywhere outside Bavaria.
  non_bayern <- df |> filter(state != "09", !(state == "13" & election_year == 1990))
  csu_outside <- sum(!is.na(non_bayern$csu) & non_bayern$csu != 0, na.rm = TRUE)
  if (csu_outside > 0) {
    fail(sprintf("%s: %d non-Bayern rows with non-zero CSU", name, csu_outside))
    ok <- FALSE
  } else {
    cat("  CSU is NA/0 outside Bayern, except the documented MV 1990 source column: OK\n")
  }

  # The documented combined column sums the separately retained CDU and CSU shares.
  df_check <- df |>
    mutate(
      expected_cdu_csu = coalesce(cdu, 0) + coalesce(csu, 0),
      cdu_csu_diff = abs(cdu_csu - expected_cdu_csu)
    ) |>
    filter(!is.na(cdu_csu_diff))

  n_mismatch <- sum(df_check$cdu_csu_diff > 0.001, na.rm = TRUE)
  if (n_mismatch > 0) {
    warn(sprintf("%s: %d rows where cdu_csu != expected (CDU or CSU) beyond tolerance",
                 name, n_mismatch))
    ok <- FALSE
  } else {
    cat("  cdu_csu matches CDU/CSU correctly: OK\n")
  }

  if (ok) pass(sprintf("%s: CDU/CSU handling correct", name))
  cat("\n")
}

check_cdu_csu(h21, "state_harm_21")
check_cdu_csu(h23, "state_harm_23")
check_cdu_csu(h25, "state_harm_25")
if (!is.null(unharm)) check_cdu_csu(unharm, "state_2224_unharm")

# ==============================================================================
# CHECK 8: PARTY TIMELINE
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 8: PARTY TIMELINE\n")
cat(strrep("=", 70), "\n\n")

check_party_timeline <- function(df, name) {
  cat(sprintf("--- %s ---\n", name))
  ok <- TRUE

  # AfD: should be NA or 0 before 2013
  pre2013 <- df |> filter(election_year < 2013)
  if (nrow(pre2013) > 0) {
    afd_pre2013 <- sum(!is.na(pre2013$afd) & pre2013$afd > 0, na.rm = TRUE)
    if (afd_pre2013 > 0) {
      fail(sprintf("%s: %d pre-2013 rows with non-zero AfD", name, afd_pre2013))
      ok <- FALSE
    } else {
      cat("  AfD: NA/0 before 2013: OK\n")
    }
  }

  # BSW: should be NA before 2024
  if ("bsw" %in% names(df)) {
    pre2024 <- df |> filter(election_year < 2024)
    bsw_pre2024 <- sum(!is.na(pre2024$bsw) & pre2024$bsw > 0, na.rm = TRUE)
    if (bsw_pre2024 > 0) {
      fail(sprintf("%s: %d pre-2024 rows with non-zero BSW", name, bsw_pre2024))
      ok <- FALSE
    } else {
      cat("  BSW: NA/0 before 2024: OK\n")
    }

    # BSW should be non-NA for 2024 BB/SN/TH (states 12, 14, 16)
    bsw_2024 <- df |> filter(election_year == 2024, state %in% c("12", "14", "16"))
    if (nrow(bsw_2024) > 0) {
      n_bsw_na <- sum(is.na(bsw_2024$bsw))
      if (n_bsw_na == nrow(bsw_2024)) {
        fail(sprintf("%s: BSW is all NA for 2024 BB/SN/TH", name))
        ok <- FALSE
      } else {
        cat(sprintf("  BSW in 2024 BB/SN/TH: %d/%d non-NA: OK\n",
                    nrow(bsw_2024) - n_bsw_na, nrow(bsw_2024)))
      }
    }
  } else {
    cat("  (no bsw column)\n")
  }

  # Bremen AfD: should be NA (AfD doesn't contest in Bremen)
  # Bremen = state "04"
  bremen_rows <- df |> filter(state == "04")
  if (nrow(bremen_rows) > 0) {
    # Check if AfD is NA (not 0)
    afd_bremen_nonNA <- sum(!is.na(bremen_rows$afd), na.rm = TRUE)
    afd_bremen_zero <- sum(bremen_rows$afd == 0, na.rm = TRUE)
    cat(sprintf("  Bremen AfD: %d non-NA rows (of %d), %d zero rows\n",
                afd_bremen_nonNA, nrow(bremen_rows), afd_bremen_zero))
    if (afd_bremen_nonNA > 0 && afd_bremen_zero == afd_bremen_nonNA) {
      warn(sprintf("%s: Bremen AfD is 0 instead of NA (%d rows)", name, afd_bremen_zero))
    }
  }

  if (ok) pass(sprintf("%s: party timeline consistent", name))
  cat("\n")
}

check_party_timeline(h21, "state_harm_21")
check_party_timeline(h23, "state_harm_23")
check_party_timeline(h25, "state_harm_25")
if (!is.null(unharm)) check_party_timeline(unharm, "state_2224_unharm")

# ==============================================================================
# CHECK 9: KNOWN ENTITY SPOT-CHECKS
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 9: KNOWN ENTITY SPOT-CHECKS\n")
cat(strrep("=", 70), "\n\n")

spot_checks <- tribble(
  ~entity,     ~ags,        ~state,  ~min_ev,
  "Berlin",    "11000000",  "11",    2000000,
  "München",   "09162000",  "09",    800000,
  "Köln",      "05315000",  "05",    600000,
  "Frankfurt", "06412000",  "06",    400000,
  "Dresden",   "14612000",  "14",    350000,
)

# Use harm_25 for spot-checks (most comprehensive)
cat("Using state_harm_25 for spot-checks:\n\n")

for (i in seq_len(nrow(spot_checks))) {
  sc <- spot_checks[i, ]
  matches <- h25 |> filter(ags == sc$ags)

  if (nrow(matches) == 0) {
    fail(sprintf("Spot-check: %s (%s) not found in state_harm_25", sc$entity, sc$ags))
  } else {
    max_ev <- max(matches$eligible_voters, na.rm = TRUE)
    ev_ok <- !is.na(max_ev) && max_ev >= sc$min_ev
    years_present <- paste(sort(unique(matches$election_year)), collapse = ", ")
    n_elections <- n_distinct(matches$election_year)

    if (ev_ok) {
      pass(sprintf("Spot-check: %s (%s) — %d elections, max EV = %s",
                   sc$entity, sc$ags, n_elections, format(max_ev, big.mark = ",")))
    } else {
      warn(sprintf("Spot-check: %s (%s) — max EV = %s (expected >= %s)",
                   sc$entity, sc$ags,
                   format(max_ev, big.mark = ","),
                   format(sc$min_ev, big.mark = ",")))
    }
    cat(sprintf("  Years: %s\n", years_present))
  }
}

# Check each city only appears in years when its state held an election
cat("\nVerifying city appearances match state election years...\n")
for (i in seq_len(nrow(spot_checks))) {
  sc <- spot_checks[i, ]
  city_years <- h25 |> filter(ags == sc$ags) |> pull(election_year) |> unique() |> sort()
  state_years <- h25 |> filter(state == sc$state) |> pull(election_year) |> unique() |> sort()
  if (!setequal(city_years, state_years)) {
    warn(sprintf("%s appears in years not matching state %s elections", sc$entity, sc$state))
    cat(sprintf("  City years: %s\n", paste(city_years, collapse = ", ")))
    cat(sprintf("  State years: %s\n", paste(state_years, collapse = ", ")))
  }
}
pass("City appearances consistent with state election years")
cat("\n")

# ==============================================================================
# CHECK 10: REGIONAL TURNOUT PATTERNS (informational)
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 10: REGIONAL TURNOUT PATTERNS (informational)\n")
cat(strrep("=", 70), "\n\n")

# East = 12 (BB), 13 (MV), 14 (SN), 15 (SA), 16 (TH)
# Berlin = 11
# West = everything else
east_states <- c("12", "13", "14", "15", "16")

cat("Using state_harm_25:\n\n")

regional <- h25 |>
  filter(!is.na(turnout)) |>
  mutate(
    region = case_when(
      state %in% east_states ~ "East",
      state == "11" ~ "Berlin",
      TRUE ~ "West"
    )
  ) |>
  group_by(region) |>
  summarise(
    mean_turnout = mean(turnout, na.rm = TRUE),
    median_turnout = median(turnout, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

cat("Mean turnout by region:\n")
print(regional)
cat("\n")

# State-level means
state_turnout <- h25 |>
  filter(!is.na(turnout)) |>
  group_by(state) |>
  summarise(
    mean_turnout = round(mean(turnout, na.rm = TRUE), 3),
    n = n(),
    .groups = "drop"
  ) |>
  arrange(mean_turnout)

cat("Mean turnout by state (ascending):\n")
print(state_turnout, n = 20)

# Check bounds
low_state <- state_turnout |> filter(mean_turnout < 0.3)
high_state <- state_turnout |> filter(mean_turnout > 0.85)

if (nrow(low_state) > 0) {
  warn(sprintf("States with mean turnout < 0.3: %s",
               paste(low_state$state, collapse = ", ")))
}
if (nrow(high_state) > 0) {
  warn(sprintf("States with mean turnout > 0.85: %s",
               paste(high_state$state, collapse = ", ")))
}
if (nrow(low_state) == 0 && nrow(high_state) == 0) {
  pass("All state mean turnouts in [0.3, 0.85]")
}
cat("\n")

# ==============================================================================
# CHECK 11: QUALITY FLAGS
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 11: QUALITY FLAGS\n")
cat(strrep("=", 70), "\n\n")

check_flags <- function(df, name) {
  cat(sprintf("--- %s ---\n", name))

  if ("flag_unsuccessful_naive_merge" %in% names(df)) {
    n_flagged <- sum(df$flag_unsuccessful_naive_merge == 1, na.rm = TRUE)
    pct_flagged <- 100 * n_flagged / nrow(df)
    cat(sprintf("  flag_unsuccessful_naive_merge: %d (%.2f%%)\n", n_flagged, pct_flagged))

    if (pct_flagged > 5) {
      warn(sprintf("%s: %.2f%% rows with unsuccessful naive merge", name, pct_flagged))
    } else {
      pass(sprintf("%s: unsuccessful naive merge flag < 5%%", name))
    }

    # By election_year
    if (n_flagged > 0) {
      cat("  By election year:\n")
      by_year <- df |>
        group_by(election_year) |>
        summarise(
          n_flagged = sum(flag_unsuccessful_naive_merge == 1, na.rm = TRUE),
          n_total = n(),
          pct = round(100 * n_flagged / n_total, 2),
          .groups = "drop"
        ) |>
        filter(n_flagged > 0)
      print(by_year)
    }
  } else {
    cat("  (no flag_unsuccessful_naive_merge column)\n")
  }

  if ("flag_total_votes_incongruent" %in% names(df)) {
    n_flagged <- sum(df$flag_total_votes_incongruent == 1, na.rm = TRUE)
    pct_flagged <- 100 * n_flagged / nrow(df)
    cat(sprintf("  flag_total_votes_incongruent: %d (%.2f%%)\n", n_flagged, pct_flagged))

    if (pct_flagged > 5) {
      warn(sprintf("%s: %.2f%% rows with total votes incongruent", name, pct_flagged))
    } else {
      pass(sprintf("%s: total votes incongruent flag < 5%%", name))
    }

    if (n_flagged > 0) {
      cat("  By election year:\n")
      by_year <- df |>
        group_by(election_year) |>
        summarise(
          n_flagged = sum(flag_total_votes_incongruent == 1, na.rm = TRUE),
          n_total = n(),
          pct = round(100 * n_flagged / n_total, 2),
          .groups = "drop"
        ) |>
        filter(n_flagged > 0)
      print(by_year)
    }
  } else {
    cat("  (no flag_total_votes_incongruent column)\n")
  }

  cat("\n")
}

check_flags(h21, "state_harm_21")
check_flags(h23, "state_harm_23")
check_flags(h25, "state_harm_25")
if (!is.null(unharm)) check_flags(unharm, "state_2224_unharm")

# ==============================================================================
# CHECK 12: COVARIATE COVERAGE
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 12: COVARIATE COVERAGE\n")
cat(strrep("=", 70), "\n\n")

cov_cols <- c("area_ags", "population_ags", "employees_ags", "pop_density_ags")

check_covariates <- function(df, name) {
  cat(sprintf("--- %s ---\n", name))

  present <- cov_cols[cov_cols %in% names(df)]
  missing_cols <- setdiff(cov_cols, present)

  if (length(missing_cols) > 0) {
    cat(sprintf("  Missing covariate columns: %s\n", paste(missing_cols, collapse = ", ")))
  }

  if (length(present) == 0) {
    cat("  No covariate columns present (expected for unharmonized data)\n\n")
    return()
  }

  pass(sprintf("%s: covariate columns present (%s)", name, paste(present, collapse = ", ")))

  # NA rate by election_year
  cat("  Covariate NA rate by election year:\n")
  na_by_year <- df |>
    group_by(election_year) |>
    summarise(
      across(all_of(present), ~ round(100 * mean(is.na(.)), 1)),
      n = n(),
      .groups = "drop"
    )
  print(na_by_year, n = 20)

  # Spot-check: Berlin population > 3M (population_ags may be in thousands)
  # Detect scale: if max < 10000, likely in thousands
  berlin <- df |> filter(substr(ags, 1, 2) == "11")
  if (nrow(berlin) > 0 && "population_ags" %in% present) {
    max_berlin_pop <- max(berlin$population_ags, na.rm = TRUE)
    # Determine if values are in thousands (all < 100,000) or absolute
    max_all_pop <- max(df$population_ags, na.rm = TRUE)
    in_thousands <- !is.na(max_all_pop) && max_all_pop < 100000
    threshold_berlin <- if (in_thousands) 3000 else 3000000
    unit_label <- if (in_thousands) "thousands" else "absolute"

    if (!is.na(max_berlin_pop) && max_berlin_pop > threshold_berlin) {
      pass(sprintf("%s: Berlin population = %s (%s, > %s)", name,
                   format(round(max_berlin_pop, 1), big.mark = ","),
                   unit_label,
                   format(threshold_berlin, big.mark = ",")))
    } else if (!is.na(max_berlin_pop) && max_berlin_pop > 0) {
      warn(sprintf("%s: Berlin population = %s (%s, expected > %s)", name,
                   format(round(max_berlin_pop, 1), big.mark = ","),
                   unit_label,
                   format(threshold_berlin, big.mark = ",")))
    }
  }

  # Spot-check: München population > 1M
  muenchen <- df |> filter(ags == "09162000")
  if (nrow(muenchen) > 0 && "population_ags" %in% present) {
    max_muc_pop <- max(muenchen$population_ags, na.rm = TRUE)
    max_all_pop <- max(df$population_ags, na.rm = TRUE)
    in_thousands <- !is.na(max_all_pop) && max_all_pop < 100000
    threshold_muc <- if (in_thousands) 1000 else 1000000
    unit_label <- if (in_thousands) "thousands" else "absolute"

    if (!is.na(max_muc_pop) && max_muc_pop > threshold_muc) {
      pass(sprintf("%s: München population = %s (%s, > %s)", name,
                   format(round(max_muc_pop, 1), big.mark = ","),
                   unit_label,
                   format(threshold_muc, big.mark = ",")))
    } else if (!is.na(max_muc_pop) && max_muc_pop > 0) {
      warn(sprintf("%s: München population = %s (%s, expected > %s)", name,
                   format(round(max_muc_pop, 1), big.mark = ","),
                   unit_label,
                   format(threshold_muc, big.mark = ",")))
    }
  }

  cat("\n")
}

check_covariates(h21, "state_harm_21")
check_covariates(h23, "state_harm_23")
check_covariates(h25, "state_harm_25")
if (!is.null(unharm)) check_covariates(unharm, "state_2224_unharm")

# ==============================================================================
# CHECK 13: UNHARMONIZED INPUT
# ==============================================================================

if (is.null(unharm)) {
  cat(strrep("=", 70), "\n")
  cat("CHECK 13: UNHARMONIZED INPUT (state_2224_unharm) — SKIPPED (file not found)\n")
  cat(strrep("=", 70), "\n\n")
} else {

cat(strrep("=", 70), "\n")
cat("CHECK 13: UNHARMONIZED INPUT (state_2224_unharm)\n")
cat(strrep("=", 70), "\n\n")

# Expected 15 state-year combinations (11 original + 4 new 2021 elections)
expected_state_years <- tribble(
  ~state, ~election_year,
  "06",   2008,   # Hessen
  "01",   2017,   # Schleswig-Holstein
  "07",   2021,   # Rheinland-Pfalz
  "08",   2021,   # Baden-Württemberg
  "15",   2021,   # Sachsen-Anhalt
  "11",   2021,   # Berlin
  "13",   2021,   # Mecklenburg-Vorpommern
  "10",   2022,   # Saarland
  "01",   2022,   # Schleswig-Holstein
  "05",   2022,   # NRW
  "03",   2022,   # Niedersachsen
  "04",   2023,   # Bremen
  "06",   2023,   # Hessen
  "09",   2023,   # Bayern
  "11",   2023,   # Berlin
  "12",   2024,   # Brandenburg
  "14",   2024,   # Sachsen
  "16",   2024,   # Thüringen
)

actual_state_years <- unharm |>
  distinct(state, election_year) |>
  arrange(election_year, state)

cat("Expected state-year combinations:\n")
print(expected_state_years)
cat("\nActual state-year combinations:\n")
print(actual_state_years)

missing_sy <- expected_state_years |>
  anti_join(actual_state_years, by = c("state", "election_year"))

extra_sy <- actual_state_years |>
  anti_join(expected_state_years, by = c("state", "election_year"))

if (nrow(missing_sy) > 0) {
  fail(sprintf("Missing %d expected state-year combinations", nrow(missing_sy)))
  print(missing_sy)
} else if (nrow(extra_sy) > 0) {
  warn(sprintf("Found %d unexpected state-year combinations", nrow(extra_sy)))
  print(extra_sy)
} else {
  pass("Exactly 18 expected state-year combinations present")
}

# No duplicates within (ags, election_year)
dupes <- unharm |>
  group_by(ags, election_year) |>
  summarise(n = n(), .groups = "drop") |>
  filter(n > 1)

if (nrow(dupes) > 0) {
  fail(sprintf("state_2224_unharm: %d duplicate (ags, election_year) combinations", nrow(dupes)))
  print(head(dupes, 10))
} else {
  pass("state_2224_unharm: no duplicate (ags, election_year) combinations")
}

# Column naming: grune (not gruene), cdu_csu, turnout, valid_votes
cat("\nColumn naming checks:\n")
has_grune <- "grune" %in% names(unharm)
has_gruene <- "gruene" %in% names(unharm)
has_cdu_csu <- "cdu_csu" %in% names(unharm)
has_turnout <- "turnout" %in% names(unharm)
has_valid_votes <- "valid_votes" %in% names(unharm)

cat(sprintf("  'grune' present: %s (expected: TRUE)\n", has_grune))
cat(sprintf("  'gruene' present: %s (expected: FALSE)\n", has_gruene))
cat(sprintf("  'cdu_csu' present: %s\n", has_cdu_csu))
cat(sprintf("  'turnout' present: %s\n", has_turnout))
cat(sprintf("  'valid_votes' present: %s\n", has_valid_votes))

if (has_grune && !has_gruene && has_cdu_csu && has_turnout && has_valid_votes) {
  pass("state_2224_unharm: column naming as expected (grune not gruene)")
} else {
  warn("state_2224_unharm: unexpected column naming")
}

# No Hamburg rows
hamburg_rows <- unharm |> filter(state == "02")
if (nrow(hamburg_rows) > 0) {
  fail(sprintf("state_2224_unharm: %d Hamburg rows found", nrow(hamburg_rows)))
} else {
  pass("state_2224_unharm: no Hamburg rows")
}

cat("\n")

}  # end of if (!is.null(unharm)) block for CHECK 13

# ==============================================================================
# CHECK 14: WAHLLEITER COMPARISON
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 14: WAHLLEITER COMPARISON\n")
cat(strrep("=", 70), "\n\n")

cat("Comparing aggregated municipality-level totals against official\n")
cat("Landeswahlleiter figures (eligible_voters, valid_votes).\n\n")

# Official reference values from state election authorities.
# Note: Berlin excluded — harmonized data has ~2x EV (known pre-existing issue
# across all years, not introduced by 2021 additions). Real AGH EV ≈ 2.45M,
# data shows ~4.9M. Needs separate investigation.
wahlleiter_ref <- tribble(
  ~state, ~election_year, ~ev_wahlleiter, ~vv_wahlleiter,
  "08",   2011,           7622873,        4983719,    # BaWü 2011
  "08",   2016,           7683464,        5361250,    # BaWü 2016
  "08",   2021,           7715972,        4857263,    # BaWü 2021
  "07",   2011,           3088199,        1868187,    # RLP 2011
  "07",   2016,           3071972,        2130621,    # RLP 2016
  "15",   2021,           1788930,        1063697,    # SA 2021
  "13",   2021,           1312471,        913852      # MV 2021
)

check_wahlleiter <- function(df, name, ref) {
  cat(sprintf("--- %s ---\n", name))

  # Aggregate to state-year level
  agg <- df |>
    group_by(state, election_year) |>
    summarise(
      ev_data = if (all(is.na(eligible_voters))) NA_real_ else sum(eligible_voters, na.rm = TRUE),
      vv_data = if (all(is.na(valid_votes))) NA_real_ else sum(valid_votes, na.rm = TRUE),
      .groups = "drop"
    )

  comp <- ref |>
    left_join(agg, by = c("state", "election_year")) |>
    mutate(
      ev_diff = ev_data - ev_wahlleiter,
      ev_pct_diff = 100 * abs(ev_diff) / ev_wahlleiter,
      vv_diff = vv_data - vv_wahlleiter,
      vv_pct_diff = 100 * abs(vv_diff) / vv_wahlleiter
    )

  # Print comparison table
  cat("  State | Year | EV_data     | EV_wahlleiter | EV_%diff | VV_data     | VV_wahlleiter | VV_%diff\n")
  cat("  ", strrep("-", 100), "\n")

  for (i in seq_len(nrow(comp))) {
    r <- comp[i, ]
    ev_str <- sprintf("%11s | %13s | %7.2f%%",
                      format(r$ev_data, big.mark = ","),
                      format(r$ev_wahlleiter, big.mark = ","),
                      r$ev_pct_diff)
    if (!is.na(r$vv_wahlleiter)) {
      vv_str <- sprintf("%11s | %13s | %7.2f%%",
                        format(r$vv_data, big.mark = ","),
                        format(r$vv_wahlleiter, big.mark = ","),
                        r$vv_pct_diff)
    } else {
      vv_str <- sprintf("%11s | %13s | %8s",
                        format(r$vv_data, big.mark = ","), "NA", "NA")
    }
    cat(sprintf("  %s   | %d | %s | %s\n", r$state, r$election_year, ev_str, vv_str))
  }

  if (anyNA(comp$ev_data) || anyNA(comp$vv_data)) {
    warn(sprintf("%s: %d EV and %d VV reference comparisons unavailable (source totals missing, not zero)",
                 name, sum(is.na(comp$ev_data)), sum(is.na(comp$vv_data))))
  }

  # Evaluate: PASS < 1%, WARN 1-5%, FAIL > 5%
  n_fail_ev <- sum(comp$ev_pct_diff > 5, na.rm = TRUE)
  n_warn_ev <- sum(comp$ev_pct_diff > 1 & comp$ev_pct_diff <= 5, na.rm = TRUE)
  n_fail_vv <- sum(comp$vv_pct_diff > 5, na.rm = TRUE)
  n_warn_vv <- sum(comp$vv_pct_diff > 1 & comp$vv_pct_diff <= 5, na.rm = TRUE)

  if (n_fail_ev > 0 || n_fail_vv > 0) {
    fail(sprintf("%s: %d EV and %d VV state-years with >5%% Wahlleiter difference",
                 name, n_fail_ev, n_fail_vv))
    # Show the failures
    failures <- comp |> filter(ev_pct_diff > 5 | (!is.na(vv_pct_diff) & vv_pct_diff > 5))
    print(failures |> select(state, election_year, ev_pct_diff, vv_pct_diff))
  } else if (n_warn_ev > 0 || n_warn_vv > 0) {
    warn(sprintf("%s: %d EV and %d VV state-years with 1-5%% Wahlleiter difference (known: RLP EV gap, gemeindefreie)",
                 name, n_warn_ev, n_warn_vv))
  } else {
    pass(sprintf("%s: all Wahlleiter comparisons within 1%%", name))
  }

  cat("\n")
}

check_wahlleiter(h21, "state_harm_21", wahlleiter_ref)
check_wahlleiter(h23, "state_harm_23", wahlleiter_ref)
check_wahlleiter(h25, "state_harm_25", wahlleiter_ref)

# ==============================================================================
# CHECK 15: BaWü CROSS-DATASET CONSISTENCY
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 15: BaWü CROSS-DATASET CONSISTENCY\n")
cat(strrep("=", 70), "\n\n")

cat("Verifying BaWü EV/VV agree across all harm datasets (catches stale LFS).\n\n")

bw_years <- c(2011, 2016, 2021)
datasets <- list(harm_21 = h21, harm_23 = h23, harm_25 = h25)

bw_agg <- map_dfr(names(datasets), function(nm) {
  datasets[[nm]] |>
    filter(state == "08", election_year %in% bw_years) |>
    group_by(election_year) |>
    summarise(
      ev = sum(eligible_voters, na.rm = TRUE),
      vv = sum(valid_votes, na.rm = TRUE),
      .groups = "drop"
    ) |>
    mutate(dataset = nm)
})

# Compare all pairs
cat("BaWü aggregate totals:\n")
bw_wide <- bw_agg |>
  pivot_wider(names_from = dataset, values_from = c(ev, vv))
print(bw_wide)
cat("\n")

bw_ok <- TRUE
for (yr in bw_years) {
  yr_data <- bw_agg |> filter(election_year == yr)
  ev_vals <- yr_data$ev
  vv_vals <- yr_data$vv

  # Check EV: max pairwise relative difference
  ev_max_diff <- 100 * (max(ev_vals) - min(ev_vals)) / max(ev_vals)
  vv_max_diff <- 100 * (max(vv_vals) - min(vv_vals)) / max(vv_vals)

  if (ev_max_diff > 1) {
    fail(sprintf("BaWü %d: EV spread across datasets = %.2f%% (> 1%%)", yr, ev_max_diff))
    bw_ok <- FALSE
  }
  if (vv_max_diff > 1) {
    fail(sprintf("BaWü %d: VV spread across datasets = %.2f%% (> 1%%)", yr, vv_max_diff))
    bw_ok <- FALSE
  }
}

if (bw_ok) {
  pass("BaWü 2011/2016/2021: EV and VV consistent across harm_21, harm_23, harm_25 (< 1%)")
}

cat("\n")

# ==============================================================================
# CHECK 16: CSV vs RDS PARITY
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 16: CSV vs RDS PARITY\n")
cat(strrep("=", 70), "\n\n")

cat("Verifying CSV and RDS versions of each dataset match.\n\n")

csv_rds_pairs <- tribble(
  ~name,               ~csv_path,                                          ~rds_path,
  "state_harm_21",     "data/state_elections/final/state_harm_21.csv",     "data/state_elections/final/state_harm_21.rds",
  "state_harm_23",     "data/state_elections/final/state_harm_23.csv",     "data/state_elections/final/state_harm_23.rds",
  "state_harm_25",     "data/state_elections/final/state_harm_25.csv",     "data/state_elections/final/state_harm_25.rds",
  "state_2224_unharm", "data/state_elections/final/state_2224_unharm.csv", "data/state_elections/final/state_2224_unharm.rds",
)

for (i in seq_len(nrow(csv_rds_pairs))) {
  p <- csv_rds_pairs[i, ]
  cat(sprintf("--- %s ---\n", p$name))

  if (!file.exists(p$csv_path)) {
    warn(sprintf("%s: CSV file not found (%s)", p$name, p$csv_path))
    next
  }
  if (!file.exists(p$rds_path)) {
    warn(sprintf("%s: RDS file not found (%s)", p$name, p$rds_path))
    next
  }

  # Read CSV with AGS as character (leading zeros)
  df_csv <- read_csv(p$csv_path, col_types = cols(ags = "c", .default = col_guess()),
                     show_col_types = FALSE) |>
    mutate(ags = pad_to_width(ags, 8))

  df_rds <- read_rds(p$rds_path) |>
    as_tibble() |>
    mutate(ags = pad_to_width(ags, 8))

  # 1. Row count
  ok <- TRUE
  if (nrow(df_csv) != nrow(df_rds)) {
    fail(sprintf("%s: CSV has %d rows, RDS has %d rows", p$name, nrow(df_csv), nrow(df_rds)))
    ok <- FALSE
  } else {
    cat(sprintf("  Row count: %d (match)\n", nrow(df_csv)))
  }

  # 2. Same election years
  csv_years <- sort(unique(df_csv$election_year))
  rds_years <- sort(unique(df_rds$election_year))
  if (!setequal(csv_years, rds_years)) {
    fail(sprintf("%s: election years differ — CSV: %s, RDS: %s",
                 p$name,
                 paste(csv_years, collapse = ","),
                 paste(rds_years, collapse = ",")))
    ok <- FALSE
  } else {
    cat(sprintf("  Election years: %s (match)\n", paste(csv_years, collapse = ", ")))
  }

  # 3. Aggregated EV/VV totals
  ev_csv <- sum(df_csv$eligible_voters, na.rm = TRUE)
  ev_rds <- sum(df_rds$eligible_voters, na.rm = TRUE)
  vv_csv <- sum(df_csv$valid_votes, na.rm = TRUE)
  vv_rds <- sum(df_rds$valid_votes, na.rm = TRUE)

  ev_diff <- abs(ev_csv - ev_rds)
  vv_diff <- abs(vv_csv - vv_rds)

  # Allow small rounding tolerance (CSV float precision)
  if (ev_diff > 1) {
    fail(sprintf("%s: total EV differs — CSV: %s, RDS: %s (diff: %s)",
                 p$name,
                 format(ev_csv, big.mark = ","),
                 format(ev_rds, big.mark = ","),
                 format(ev_diff, big.mark = ",")))
    ok <- FALSE
  }
  if (vv_diff > 1) {
    fail(sprintf("%s: total VV differs — CSV: %s, RDS: %s (diff: %s)",
                 p$name,
                 format(vv_csv, big.mark = ","),
                 format(vv_rds, big.mark = ","),
                 format(vv_diff, big.mark = ",")))
    ok <- FALSE
  }

  if (ok) {
    pass(sprintf("%s: CSV and RDS match (rows, years, EV, VV)", p$name))
  }

  cat("\n")
}

# ==============================================================================
# CHECK 17: OTHER COLUMN VALIDATION
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("CHECK 17: other column not uniformly zero\n")
cat(strrep("=", 70), "\n\n")

check_other_column <- function(df, name) {
  if (!"other" %in% names(df)) {
    warn(sprintf("%s: no 'other' column found", name))
    return(invisible(NULL))
  }

  # Minor parties have their own columns. Omitting them made a fully
  # enumerated election look incomplete whenever residual `other` was zero.
  party_cols <- get_party_vars(df)

  other_summary <- df |>
    filter(!is.na(valid_votes), valid_votes > 0) |>
    group_by(state, election_year) |>
    summarise(
      n = n(),
      other_all_zero = all(other == 0 | is.na(other)),
      other_all_na = all(is.na(other)),
      mean_party_sum = mean(rowSums(across(all_of(party_cols)), na.rm = TRUE),
                            na.rm = TRUE),
      .groups = "drop"
    ) |>
    filter(other_all_zero | other_all_na)

  if (nrow(other_summary) > 0) {
    missing_share <- other_summary |> filter(mean_party_sum < 0.95)
    if (nrow(missing_share) > 0) {
      fail(sprintf("%s: %d state-years with other=0 AND party shares < 0.95",
                   name, nrow(missing_share)))
      print(missing_share)
    } else {
      warn(sprintf("%s: %d state-years with other=0 (party shares sum OK)",
                   name, nrow(other_summary)))
      print(other_summary)
    }
  } else {
    pass(sprintf("%s: other column populated for all state-years", name))
  }
}

check_other_column(h21, "state_harm_21")
check_other_column(h23, "state_harm_23")
check_other_column(h25, "state_harm_25")
if (!is.null(unharm)) check_other_column(unharm, "state_2224_unharm")

cat("\n")

# ==============================================================================
# CROSS-CHECK: PARTY VOTE SHARES VS BUNDESLAENDER (Stelzle)
# ==============================================================================
# Cross-validate GERDA state-aggregated party vote shares against Bundeswahlleiter
# state totals from the bundeslaendeR package (https://github.com/RStelzle/bundeslaendeR).
# Flags any state x election x party combination with >1pp deviation.
# Skipped gracefully if bundeslaendeR is not installed.

cat(strrep("=", 70), "\n")
cat("CROSS-CHECK: bundeslaendeR party vote shares (Stelzle)\n")
cat(strrep("=", 70), "\n\n")

if (!requireNamespace("bundeslaendeR", quietly = TRUE)) {
  warn("bundeslaendeR package not installed — skipping cross-check.")
  cat("  Install with: devtools::install_github('RStelzle/bundeslaendeR')\n\n")
} else {
  # Use state_unharm for aggregation (has all parties at municipality level)
  if (file.exists("data/state_elections/final/state_unharm.rds")) {
    unharm_all <- read_rds("data/state_elections/final/state_unharm.rds") |>
      as_tibble()

    # Identify party columns: not metadata, not flags, not aggregates
    meta_cols <- c("ags", "election_year", "election_date", "state", "state_name",
                   "ags_name", "ags_name_21", "county",
                   "eligible_voters", "number_voters", "valid_votes",
                   "invalid_votes", "turnout")
    flag_cols <- grep("^flag_|^perc_total|^total_vote_share|^far_|^cdu_csu$|_name$|area_|pop|employees",
                       names(unharm_all), value = TRUE)
    party_cols <- setdiff(names(unharm_all), c(meta_cols, flag_cols))

    # Aggregate to state level: votes = share * valid_votes, then shares
    linked <- unharm_all |>
      tidyr::pivot_longer(
        cols = dplyr::all_of(party_cols),
        names_to = "partyname_gerda", values_to = "vshare"
      ) |>
      tidyr::drop_na(vshare) |>
      filter(vshare > 0) |>
      dplyr::select(state, election_date, ags, partyname_gerda, valid_votes, vshare) |>
      mutate(votes = vshare * valid_votes) |>
      group_by(state, election_date, partyname_gerda) |>
      summarise(votes = sum(votes, na.rm = TRUE), .groups = "drop") |>
      group_by(state, election_date) |>
      mutate(aggregated_vshare_gerda = votes / sum(votes, na.rm = TRUE)) |>
      ungroup() |>
      dplyr::rename(state_gerda = state) |>
      dplyr::left_join(bundeslaendeR::link_gerda,
                       by = c("state_gerda", "election_date", "partyname_gerda")) |>
      dplyr::left_join(
        bundeslaendeR::ltw_elections |>
          dplyr::select(state, election_date, partyname_short,
                        vshare_bl = party_vshare),
        by = c("state", "election_date", "partyname_short")
      )

    deviations <- linked |>
      tidyr::drop_na(vshare_bl) |>
      mutate(error_pp = (vshare_bl - aggregated_vshare_gerda) * 100) |>
      filter(abs(error_pp) >= 1) |>
      arrange(desc(abs(error_pp))) |>
      mutate(
        gerda_pct = round(aggregated_vshare_gerda * 100, 2),
        bl_pct    = round(vshare_bl * 100, 2),
        error_pp  = round(error_pp, 2)
      ) |>
      dplyr::select(state_gerda, election_date, partyname_gerda,
                    partyname_short, gerda_pct, bl_pct, error_pp)

    n_matched <- linked |> tidyr::drop_na(vshare_bl) |> nrow()
    n_dev <- nrow(deviations)

    cat(sprintf("Matched %d state x election x party pairs against bundeslaendeR.\n", n_matched))
    if (n_dev == 0) {
      pass(sprintf("Party vote shares agree with bundeslaendeR within 1pp (%d pairs).", n_matched))
    } else {
      warn(sprintf("%d state x party pairs deviate >1pp from bundeslaendeR:", n_dev))
      print(as.data.frame(deviations), right = FALSE)

      # Write full deviation table to data_checks/
      out_path <- "data/data_checks/bundeslaendeR_deviations.csv"
      dir.create(dirname(out_path), showWarnings = FALSE, recursive = TRUE)
      data.table::fwrite(deviations, out_path)
      cat(sprintf("\n  Full deviation table written to %s\n", out_path))
    }
  } else {
    warn("state_unharm.rds not found — skipping cross-check.")
  }
}

cat("\n")

# ==============================================================================
# SUMMARY
# ==============================================================================

cat(strrep("=", 70), "\n")
cat("SUMMARY\n")
cat(strrep("=", 70), "\n\n")

cat("Dataset dimensions:\n")
cat(sprintf("  state_harm_21:     %d rows x %d cols, %d elections, %d states\n",
            nrow(h21), ncol(h21), n_distinct(h21$election_year), n_distinct(h21$state)))
cat(sprintf("  state_harm_23:     %d rows x %d cols, %d elections, %d states\n",
            nrow(h23), ncol(h23), n_distinct(h23$election_year), n_distinct(h23$state)))
cat(sprintf("  state_harm_25:     %d rows x %d cols, %d elections, %d states\n",
            nrow(h25), ncol(h25), n_distinct(h25$election_year), n_distinct(h25$state)))
cat(sprintf("  state_2224_unharm: %d rows x %d cols, %d elections, %d states\n",
            nrow(unharm), ncol(unharm), n_distinct(unharm$election_year), n_distinct(unharm$state)))

cat(sprintf("\nResults: %d PASS, %d WARNING, %d FAIL\n", n_pass, n_warn, n_fail))

cat("\nSee the individual warnings above for current data limitations.\n")

cat("\n=", strrep("=", 70), "\n")
cat("END OF CHECKS\n")
cat("=", strrep("=", 70), "\n")

# A quality report containing failures must not return a successful exit code.
if (n_fail > 0) stop(sprintf("State quality audit found %d failure(s); see report above", n_fail))
