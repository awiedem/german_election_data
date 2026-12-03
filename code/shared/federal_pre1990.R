# Federal elections of 1980, 1983 and 1987 on 2021 and 2025 boundaries
#
# The BBSR crosswalks start in 1990. West German Gemeinde codes barely changed
# between 1980 and 1990, so these three elections use the 1990 crosswalk rows of
# their codes (GitHub issue #13). The exceptions are pinned, with evidence, in
# data/federal_elections/municipality_level/metadata/pre1990_code_changes.csv:
#   merge  the code was absorbed by another Gemeinde before 1990 and takes that
#          Gemeinde's 1990 rows;
#   split  the Gemeinde was divided before 1990 (Gemeinden re-established in the
#          1980s, the dissolution of Wieslautern). Its result is divided among
#          the listed 1990 codes in proportion to their 1990 population (area
#          weights by 1990 area);
#   drop   a Kreis row that carries eligible voters but no voters and belongs
#          to no Gemeinde.
# Covariates (area, population) are not available before 1990 and are left NA
# for these elections.

gerda_pre1990_years <- c(1980L, 1983L, 1987L)

gerda_pre1990_changes <- function(
    path = "data/federal_elections/municipality_level/metadata/pre1990_code_changes.csv") {
  ch <- data.table::fread(path, colClasses = "character", encoding = "UTF-8")
  stopifnot(
    all(ch$type %in% c("merge", "split", "drop")),
    all(nchar(ch$ags) == 8),
    all(ch$type == "drop" | nzchar(ch$targets)),
    all(nzchar(ch$evidence))
  )
  # one row per (election_year, ags)
  out <- ch[, .(election_year = as.integer(strsplit(election_years, ";", fixed = TRUE)[[1]])),
            by = .(ags, type, targets)]
  stopifnot(all(out$election_year %in% gerda_pre1990_years), !anyDuplicated(out[, .(election_year, ags)]))
  out[]
}

# Remove the `drop` rows from the unharmonized data. Stops unless every pinned
# (ags, election_year) is in the data exactly once with voters and valid votes
# recorded as zero (not missing).
gerda_pre1990_drop <- function(df, changes = gerda_pre1990_changes()) {
  drops <- changes[changes$type == "drop", ]
  drop_keys <- paste(drops$ags, drops$election_year)
  key <- paste(df$ags, df$election_year)
  hit <- key %in% drop_keys
  stopifnot(identical(sort(key[hit]), sort(drop_keys)))
  stopifnot(all(!is.na(df$number_voters[hit]) & df$number_voters[hit] == 0),
            all(!is.na(df$valid_votes[hit]) & df$valid_votes[hit] == 0))
  df[!hit, ]
}

# ids (ags_year) of the rows whose code is changed by a merge or split.
gerda_pre1990_changed_ids <- function(changes = gerda_pre1990_changes()) {
  x <- changes[changes$type != "drop", ]
  paste0(x$ags, "_", x$election_year)
}

# Crosswalk rows for the 1980s elections, built from the 1990 rows of `cw`.
# `cw` is the crosswalk the calling script uses (year, ags, pop_cw, area_cw and
# its target column). Split shares come from the 1990 population and area of
# data/crosswalks/final/ags_crosswalks.csv, so both harmonized files use the
# same shares.
gerda_pre1990_crosswalk <- function(cw, changes = gerda_pre1990_changes(),
                                    years = gerda_pre1990_years) {
  cw90 <- cw[cw$year == 1990, ]
  stopifnot(nrow(cw90) > 0)

  ref <- data.table::fread("data/crosswalks/final/ags_crosswalks.csv",
                           colClasses = list(character = "ags"))
  ref <- ref[ref$year == 1990, ]
  ref$ags <- sprintf("%08d", as.integer(ref$ags))
  pop90  <- tapply(ref$population, ref$ags, sum)
  area90 <- tapply(ref$area, ref$ags, sum)

  moves <- changes[changes$type != "drop", ]
  out <- vector("list", length(years))
  for (k in seq_along(years)) {
    y <- years[k]
    rows <- cw90
    for (i in which(moves$election_year == y)) {
      code <- moves$ags[i]
      tg <- strsplit(moves$targets[i], ";", fixed = TRUE)[[1]]
      stopifnot(all(tg %in% cw90$ags), all(tg %in% names(pop90)),
                all(pop90[tg] > 0), all(area90[tg] > 0))
      w_pop  <- pop90[tg] / sum(pop90[tg])
      w_area <- area90[tg] / sum(area90[tg])
      new <- lapply(seq_along(tg), function(j) {
        r <- cw90[cw90$ags == tg[j], ]
        r$pop_cw  <- r$pop_cw * w_pop[[j]]
        r$area_cw <- r$area_cw * w_area[[j]]
        if ("emp_cw" %in% names(r)) r$emp_cw <- r$emp_cw * w_pop[[j]]
        r$ags <- code
        r
      })
      rows <- dplyr::bind_rows(rows[rows$ags != code, ], new)
    }
    rows$year <- y
    out[[k]] <- rows
  }
  out <- dplyr::bind_rows(out)
  # no covariates before 1990
  for (v in intersect(c("area", "population", "employees"), names(out))) out[[v]] <- NA_real_

  # A changed code hands out exactly what its targets' 1990 rows hand out. (The
  # calling script checks every source row that carries votes.)
  moved <- paste(out$ags, out$year) %in% paste(moves$ags, moves$election_year)
  chk <- stats::aggregate(pop_cw ~ ags + year, data = out[moved, ], FUN = sum)
  stopifnot(nrow(chk) == nrow(moves), all(abs(chk$pop_cw - 1) < 0.01))
  out
}
