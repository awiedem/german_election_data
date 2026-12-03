# Allocation of joint mail-in district votes to member municipalities.
#
# Municipalities without their own mail-in district share a joint district
# (ags ending in 9xx). The default ("proportional") rule gives each member a
# share of every party's joint mail-in votes equal to its share of the
# district's polling-card holders (A2 + A3). All members then receive the
# district's mail-in party shares, which compresses their total vote shares
# toward the district average (GitHub issue #10).
#
# The "raked" rule keeps each member's number of mail-in votes from the
# proportional rule, but splits them across parties by iterative proportional
# fitting: rows sum to each member's mail-in votes, columns sum to the
# district's mail-in votes per party. Starting values are the member's
# in-person party shares, shrunk toward the district's in-person shares with
# weight `kappa` (in votes). Integer votes come from round_two_margins(): party
# votes add up to each member's mail-in votes, and district party totals are
# kept up to a few votes of rounding.
#
# The method is chosen with the environment variable GERDA_MAILIN_METHOD
# ("proportional", the default, or "raked"). Output files of the raked run
# carry the suffix "_raked".

gerda_mailin_method <- function() {
  m <- Sys.getenv("GERDA_MAILIN_METHOD", "proportional")
  if (!m %in% c("proportional", "raked")) {
    stop("GERDA_MAILIN_METHOD must be 'proportional' or 'raked', not '", m, "'")
  }
  m
}

gerda_mailin_suffix <- function() {
  if (gerda_mailin_method() == "raked") "_raked" else ""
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

# Apply the raked rule to a long data frame from the per-year blocks of
# 01_federal_muni_unharm.R. Expects columns ags, var, ags_value, mailin_value,
# blocked_weight, unique_mailin, weighted_value, ags_value_v2 and the pool
# keys. Party variables are those after the valid-vote variable in `var`
# order. Under the proportional rule the input is returned unchanged, unless
# `exact_default`: then each member still gets the pool's party shares, but
# votes are rounded with round_two_margins(), so small parties do not lose the
# votes that rounding each party on its own drops in pools of many small
# municipalities (PR #15; used for 1994, 1998 and 2002).
apply_mailin_raking <- function(long, pool, kappa = 300, exact_default = FALSE) {
  proportional <- gerda_mailin_method() == "proportional"
  if (proportional && !exact_default) return(long)
  long <- dplyr::ungroup(long)
  vars <- unique(long$var)
  valid <- vars[tolower(vars) %in% c("gültig", "gültige")]
  if (length(valid) != 1) stop("Expected one valid-vote variable, found: ", paste(valid, collapse = ", "))
  parties <- vars[seq(match(valid, vars) + 1, length(vars))]

  is_member <- long$unique_mailin == 0 & !is.na(long$mailin_value) & long$var %in% parties
  pool_id <- do.call(paste, c(long[pool], sep = "|"))
  member_id <- paste(long$ags, pool_id)
  n_fallback <- 0
  n_pools <- 0
  dev_raked <- 0
  dev_prop <- 0
  max_dev_raked <- 0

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
  }

  long$ags_value_v2[is_member] <- dplyr::coalesce(long$ags_value[is_member], 0) + long$weighted_value[is_member]
  message(sprintf(paste("Joint mail-in allocation: %d pools, %d left proportional (no usable weights or votes);",
                        "district party totals off by %d votes in total (max %d in one district-party),",
                        "proportional rule off by %d"),
                  n_pools, n_fallback, as.integer(dev_raked), as.integer(max_dev_raked), as.integer(dev_prop)))
  long
}
