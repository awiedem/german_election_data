# Allocation of joint mail-in district votes to member municipalities.
#
# Municipalities without their own mail-in district share a joint district
# (ags ending in 9xx). Each member gets a share of the district's mail-in votes
# equal to its share of the district's polling-card holders (A2 + A3). Two
# rules then split these votes across parties.
#
# The "raked" rule (the default since the December 2026 release) splits each
# member's mail-in votes across parties by iterative proportional fitting: rows
# sum to each member's mail-in votes, columns sum to the district's mail-in
# votes per party. Starting values are the member's in-person party shares,
# shrunk toward the district's in-person shares with weight `kappa` (in votes).
# Integer votes come from round_two_margins(): party votes add up to each
# member's mail-in votes, and district party totals are kept up to a few votes
# of rounding.
#
# The "proportional" rule (the default until December 2026, and the rule the
# GERDA paper describes) gives every member the district's mail-in party
# shares. This compresses members' total vote shares toward the district
# average (GitHub issue #10).
#
# The method is chosen with the environment variable GERDA_MAILIN_METHOD
# ("raked", the default, or "proportional"). Output files of the proportional
# run carry the suffix "_proportional".

gerda_mailin_method <- function() {
  m <- Sys.getenv("GERDA_MAILIN_METHOD", "raked")
  if (!m %in% c("raked", "proportional")) {
    stop("GERDA_MAILIN_METHOD must be 'raked' or 'proportional', not '", m, "'")
  }
  m
}

gerda_mailin_suffix <- function() {
  if (gerda_mailin_method() == "proportional") "_proportional" else ""
}

# The `_raked` file names of PR #14 (listed by gerda 0.8.3 and gerda-py 0.2.2)
# stay for the December 2026 release only, as byte copies of the raked default
# files, so that installed package versions keep working. Remove this helper
# and its calls in 01-03 in the next release (Vincent, 2026-12-07).
gerda_copy_legacy_raked <- function(stem) {
  if (gerda_mailin_method() != "raked") return(invisible(character()))
  to <- character()
  for (ext in c(".rds", ".csv")) {
    src <- paste0(stem, ext)
    dst <- paste0(stem, "_raked", ext)
    if (!file.copy(src, dst, overwrite = TRUE)) stop("Could not copy ", src, " to ", dst)
    if (unname(tools::md5sum(src)) != unname(tools::md5sum(dst))) stop(dst, " differs from ", src)
    to <- c(to, dst)
  }
  invisible(to)
}

# X: members x parties in-person votes; rows: target mail-in votes per member
# (sums to sum(M)); M: district mail-in votes per party.
rake_mailin <- function(X, rows, M, kappa = 300, max_iter = 1000, tol = 1e-8) {
  s_d <- colSums(X) / sum(X)
  if (!is.finite(sum(s_d))) s_d <- M / sum(M)
  est <- (X + kappa * matrix(s_d, nrow(X), ncol(X), byrow = TRUE)) / (rowSums(X) + kappa)
  # A party with district mail-in votes but no in-person votes anywhere in
  # the district gets a small uniform start so that its column can be fitted.
  empty <- colSums(est) <= 0 & M > 0
  if (any(empty)) est[, empty] <- 1e-6
  est[, M <= 0] <- 0
  est[rows <= 0, ] <- 0
  for (i in seq_len(max_iter)) {
    rs <- rowSums(est)
    est <- est * ifelse(rs > 0, rows / rs, 0)
    cs <- colSums(est)
    est <- sweep(est, 2, ifelse(cs > 0, M / cs, 0), `*`)
    if (max(abs(rowSums(est) - rows)) < tol * max(1, sum(M))) break
  }
  est
}

# Round a non-negative matrix to integers whose row sums equal `row_totals`
# and whose column sums stay as close as possible to `col_totals`. Cells are
# rounded down; the missing units go to the cells with the largest remainders
# whose row and column are both still short, then to the largest remainders
# of rows that are still short. Rounding each row on its own would preserve the
# rows but push every small party's remainders into the large parties.
round_two_margins <- function(est, row_totals, col_totals) {
  est <- est * ifelse(rowSums(est) > 0, row_totals / rowSums(est), 0)
  out <- floor(est)
  fr <- est - out
  rdef <- row_totals - rowSums(out)
  cdef <- col_totals - colSums(out)
  cells <- order(fr, decreasing = TRUE)
  cells <- cells[fr[cells] > 0]
  ri <- (cells - 1) %% nrow(est) + 1
  ci <- (cells - 1) %/% nrow(est) + 1
  used <- logical(length(cells))
  for (k in seq_along(cells)) {
    if (rdef[ri[k]] > 0 && cdef[ci[k]] > 0) {
      out[cells[k]] <- out[cells[k]] + 1
      rdef[ri[k]] <- rdef[ri[k]] - 1
      cdef[ci[k]] <- cdef[ci[k]] - 1
      used[k] <- TRUE
    }
  }
  for (k in which(!used)) {
    if (rdef[ri[k]] > 0) {
      out[cells[k]] <- out[cells[k]] + 1
      rdef[ri[k]] <- rdef[ri[k]] - 1
    }
  }
  if (any(rdef != 0)) stop("round_two_margins: row totals not met")
  out
}

# Split an integer `total` over members with weights `wt` (summing to 1) by
# largest remainder: the parts are integers and add up to `total` exactly.
largest_remainder <- function(total, wt) {
  raw <- total * wt
  out <- floor(raw)
  k <- round(total - sum(out))
  if (k > 0) {
    o <- order(raw - out, decreasing = TRUE)[seq_len(k)]
    out[o] <- out[o] + 1
  }
  out
}

# Apply the raked rule to a long data frame from the per-year blocks of
# 01_federal_muni_unharm.R. Expects columns ags, var, ags_value, mailin_value,
# blocked_weight, unique_mailin, weighted_value, ags_value_v2 and the pool
# keys. Party variables are those after the valid-vote variable in `var`
# order. Under both rules votes are rounded with round_two_margins(), so each
# member's party votes add up to its mail-in votes and the pool's party totals
# are kept. Until December 2026 the proportional rule rounded each party on its
# own, which cost small parties votes in pools of many small municipalities
# (PR #15).
#
# If `long` also holds the invalid votes and the voters (01_federal_muni_unharm
# passes every count; 01b passes only the valid votes and the parties), each
# member gets: invalid votes by largest remainder of the district's invalid
# votes, so their total is kept exactly; valid votes = its allocated party
# votes; voters = invalid + valid. Every row then keeps voters = invalid +
# valid and valid = sum of the parties, as the source rows do. Until December
# 2026 these three were rounded on their own for each member (the `round()` in
# each year's block of 01): a district's invalid votes, spread over many small
# members, mostly rounded to 0, so 119 to 810 invalid votes were lost each year
# and 670-1,900 rows had voters != valid + invalid.
apply_mailin_raking <- function(long, pool, kappa = 300) {
  proportional <- gerda_mailin_method() == "proportional"
  long <- dplyr::ungroup(long)
  vars <- unique(long$var)
  valid <- vars[tolower(vars) %in% c("gültig", "gültige")]
  if (length(valid) != 1) stop("Expected one valid-vote variable, found: ", paste(valid, collapse = ", "))
  parties <- vars[seq(match(valid, vars) + 1, length(vars))]
  invalid <- vars[tolower(vars) %in% c("ungültig", "ungültige")]
  voters <- vars[tolower(vars) %in% c("b", "wähler (b)", "wählende (b)")]
  if (length(invalid) > 1 || length(voters) > 1 || length(invalid) != length(voters)) {
    stop("Expected one invalid-vote and one voter variable or neither, found: ",
         paste(c(invalid, voters), collapse = ", "))
  }
  keep_counts <- length(invalid) == 1

  is_member <- long$unique_mailin == 0 & !is.na(long$mailin_value) & long$var %in% parties
  is_count <- keep_counts & long$unique_mailin == 0 & !is.na(long$mailin_value) &
    long$var %in% c(invalid, valid, voters)
  pool_id <- do.call(paste, c(long[pool], sep = "|"))
  member_id <- paste(long$ags, pool_id)
  n_fallback <- 0
  n_pools <- 0
  dev_raked <- 0
  dev_prop <- 0
  max_dev_raked <- 0
  dev_valid <- 0

  for (p in unique(pool_id[is_member])) {
    idx <- which(is_member & pool_id == p)
    sub <- long[idx, c("var", "ags_value", "mailin_value", "blocked_weight")]
    sub$member <- member_id[idx]
    members <- unique(sub$member)
    X <- matrix(0, length(members), length(parties))
    X[cbind(match(sub$member, members), match(sub$var, parties))] <- dplyr::coalesce(sub$ags_value, 0)
    M <- tapply(sub$mailin_value, factor(sub$var, levels = parties), `[`, 1)
    M[is.na(M)] <- 0
    w <- tapply(sub$blocked_weight, factor(sub$member, levels = members), `[`, 1)
    n_pools <- n_pools + 1
    if (any(!is.finite(w)) || sum(w) <= 0 || sum(M) <= 0) {
      n_fallback <- n_fallback + 1
      next
    }
    rows <- w / sum(w) * sum(M)
    est <- if (proportional) {
      outer(as.numeric(w) / sum(w), as.numeric(M))
    } else {
      rake_mailin(X, rows, M, kappa = kappa)
    }
    totals <- round(as.numeric(w) * sum(M))
    alloc <- round_two_margins(est, totals, as.numeric(M))
    dev_raked <- dev_raked + sum(abs(colSums(alloc) - M))
    max_dev_raked <- max(max_dev_raked, abs(colSums(alloc) - M))
    dev_prop <- dev_prop + sum(abs(colSums(round(outer(as.numeric(w), as.numeric(M)))) - M))
    long$weighted_value[idx] <- alloc[cbind(match(sub$member, members), match(sub$var, parties))]

    if (keep_counts) {
      # members' weights are their shares of the district's A2 + A3, so they
      # sum to 1; party votes (`totals`) and invalid votes are then split alike
      if (abs(sum(w) - 1) > 1e-6) {
        stop("Joint mail-in district ", p, ": member weights sum to ", sum(w), ", not 1")
      }
      ci <- which(is_count & pool_id == p)
      cm <- match(member_id[ci], members)
      if (anyNA(cm) || !setequal(cm, seq_along(members))) {
        stop("Joint mail-in district ", p, ": members differ between the vote counts and the parties")
      }
      dist <- tapply(long$mailin_value[ci], long$var[ci], `[`, 1)
      # the district's own counts must add up, as every joint district of the
      # source does: valid = sum of the parties, voters = invalid + valid
      if (dist[[valid]] != sum(M) || dist[[voters]] != dist[[invalid]] + dist[[valid]]) {
        stop("Joint mail-in district ", p, ": voters, invalid, valid and party votes do not add up")
      }
      inv_add <- largest_remainder(dist[[invalid]], as.numeric(w) / sum(w))
      val_add <- rowSums(alloc)
      v <- long$var[ci]
      long$weighted_value[ci] <- ifelse(v == invalid, inv_add[cm],
                                        ifelse(v == valid, val_add[cm], inv_add[cm] + val_add[cm]))
      long$ags_value_v2[ci] <- dplyr::coalesce(long$ags_value[ci], 0) + long$weighted_value[ci]
      dev_valid <- dev_valid + sum(val_add) - sum(M)
    }
  }

  long$ags_value_v2[is_member] <- dplyr::coalesce(long$ags_value[is_member], 0) + long$weighted_value[is_member]
  message(sprintf(paste("Joint mail-in allocation: %d pools, %d left proportional (no usable weights or votes);",
                        "district party totals off by %d votes in total (max %d in one district-party),",
                        "proportional rule off by %d"),
                  n_pools, n_fallback, as.integer(dev_raked), as.integer(max_dev_raked), as.integer(dev_prop)))
  if (keep_counts) {
    message(sprintf(paste("Joint mail-in counts: invalid votes kept exactly; valid votes and voters",
                          "off by %+d in total (rounding of each member's mail-in votes)"), as.integer(dev_valid)))
  }
  long
}
