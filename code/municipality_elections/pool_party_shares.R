### Party shares of a harmonised municipality: pooled over its voters
#
# Sourced by 02_municipal_harm.R and 03_municipal_harm_25.R.
#
# A target municipality's share for a party is the mean of its predecessors'
# shares for that party, weighted by their voters:
#
#   share_T = sum_i(share_i * w_i * voters_i) / sum_i(w_i * voters_i)
#
# where w_i is the crosswalk weight (pop_cw: the part of predecessor i that lies
# in T) and voters_i is predecessor i's number_voters (ballots cast). The voter
# counts of the harmonised row are sum_i(w_i * voters_i), so each predecessor
# weighs exactly as many voters as the row counts for it. share_i is a share of
# votes; under Panaschieren a voter can split their votes between parties, so
# share_T is not the share of voters who voted for the party: each ballot
# counts once, spread over the parties as its votes were.
#
# Why ballots and not valid_votes: under Kumulieren/Panaschieren a voter has as
# many votes as the council has seats, so valid_votes per voter grows with the
# size of the council (municipal_unharm: median 13 in Baden-Wuerttemberg, up to
# 88 in Hessen; about 1 in Bayern, NRW and Rheinland-Pfalz, whose sources
# report ballots or gewichtete Stimmen). Pooling valid_votes would give a town's
# voters many times the weight of a village's. Ballots weight every voter
# equally; the gewichtete Stimmen of the Rheinland-Pfalz source rescale votes to
# ballots for the same reason. Ballots rather than population (the GERDA paper
# describes a population-weighted mean): the ballots are observed for the
# election itself, population is the crosswalk year's estimate and includes
# people who cannot vote.
#
# Until December 2026 the weight was w_i alone. w_i is 1 for every whole
# municipality that merged, so a village of 200 voters counted as much as the
# town it joined (Raguhn-Jessnitz 2009: CDU 17.7 % instead of 29.9 %; Land-level
# "other" up to 21 points too high in East German states before 2010).
#
# Fallback. If a contributing predecessor (w_i > 0) has no voter count (BB 1993,
# MV 1994, NI 1981/1986 without counts; a few withheld counts, see
# voter_count_corrections.csv), the whole target uses the first base that ALL
# its contributing predecessors have: eligible_voters, then population, then
# w_i alone. One base per target keeps the weights on one scale.
#
# NA shares: a party with no list in a predecessor has no votes there, so its NA
# counts as 0 in the pool; a pooled 0 (no predecessor had a list) becomes NA
# again, as before. Majority-vote predecessors (flag_majority_vote = 1) carry
# other = 1 and pool with their voters like any other row.
#
# Returns one row per (target, election_year) with the pooled shares and
# share_weight_base (the base used; NA where no predecessor has a positive
# weight, whose shares are NA as before).

pool_party_shares <- function(d, target, weight, share_cols) {
  pos <- function(x) !is.na(x) & x > 0
  d <- tibble::as_tibble(d)
  # Every source row's shares must add up to 1 (other is the residual). A
  # contributing row without any share would enter the pool as all zeros and
  # dilute every party.
  s <- rowSums(as.matrix(d[share_cols]), na.rm = TRUE)
  bad <- pos(d[[weight]]) & abs(s - 1) > 1e-6
  if (any(bad)) {
    print(as.data.frame(d[bad, intersect(c("id", "ags", "election_year", target), names(d))]))
    stop(sum(bad), " source row(s) whose party shares do not add up to 1")
  }
  out <- d |>
    mutate(across(all_of(share_cols), ~ coalesce(.x, 0))) |>
    group_by(.data[[target]], election_year) |>
    mutate(
      pool_in = pos(.data[[weight]]),
      share_weight_base = case_when(
        !any(pool_in)                      ~ NA_character_,
        all(pos(number_voters[pool_in]))   ~ "number_voters",
        all(pos(eligible_voters[pool_in])) ~ "eligible_voters",
        all(pos(population[pool_in]))      ~ "population",
        TRUE                               ~ "crosswalk"
      ),
      pool_base = case_when(
        share_weight_base == "number_voters"   ~ as.numeric(number_voters),
        share_weight_base == "eligible_voters" ~ as.numeric(eligible_voters),
        share_weight_base == "population"      ~ as.numeric(population),
        TRUE                                   ~ 1
      ),
      pool_w = if_else(pool_in, .data[[weight]] * pool_base, 0)
    ) |>
    summarise(
      share_weight_base = first(share_weight_base),
      # One contributor: the base cancels, so keep the earlier arithmetic
      # (x * w / w, as weighted.mean did); those rows stay bit-identical.
      across(all_of(share_cols), ~ if (sum(pool_in) == 1) sum(.x[pool_in] * .data[[weight]][pool_in]) / sum(.data[[weight]][pool_in])
                                   else if (sum(pool_w) > 0) sum(.x * pool_w) / sum(pool_w)
                                   else NA_real_),
      .groups = "drop"
    ) |>
    mutate(across(all_of(share_cols), ~ if_else(.x == 0, NA_real_, .x)))
  # pooled shares of rows that add up to 1 add up to 1 as well
  s_out <- rowSums(as.matrix(out[share_cols]), na.rm = TRUE)
  stopifnot(all(is.na(out$share_weight_base) | abs(s_out - 1) < 1e-9))
  cat("[pool_party_shares] weight base of the", nrow(out), "target rows:\n")
  print(table(out$share_weight_base, useNA = "ifany"))
  out
}
