# Landtagswahlen before 1990 in the harmonized state files (December 2026)
#
# BBSR's crosswalks start in 1990. The West German Landtagswahlen before 1990
# in state_unharm come from series that the statistical offices report on
# later municipal boundaries: the number of units stays constant across the
# years of each series (Bayern 2,099 from 1946, Hessen 426 from 1946,
# Baden-Württemberg 1,111 from 1952 on the Gebietsstand of 1.1.1979,
# Niedersachsen 1,029 from 1974, NRW 396 from 1975, Rheinland-Pfalz 2,294
# from 1979 on the 2025 boundaries), and every code of those series is a code
# of the 1990 crosswalk, apart from the few that the same series also carries
# after 1990 (five Bavarian Gemeinden re-established in 1994, twelve
# Rheinland-Pfalz codes, Amt Neuhaus). So these elections use the 1990 rows of
# their codes, and the few other codes take the same fallback route as in the
# elections after 1990 (nearest crosswalk year, identity, the Obergeckler
# back-map). Covariates (area, population, employees) are NA before 1990.
#
# Not harmonized, each written to the out_of_scope audit with its reason:
#   - NRW 1947-1970: Kreis-level units with synthetic codes, not Gemeinden;
#   - Hamburg, 6 June 1982: the harmonized files hold one election per state
#     and year, and the Bürgerschaft elected then was dissolved; the election
#     of 19 December 1982 is kept;
#   - Saarland 1970 and 1975: OCR rows that fail internal checks (1975: three
#     Gemeinden with more valid votes than voters, Illingen missing; 1970: four
#     Gemeinden missing). The script stops once a repaired source passes, so
#     the exclusion can be reviewed.

gerda_state_pre1990_scope <- function(df) {
  y <- df$election_year
  date <- as.character(df$election_date)

  nrw_kreis <- df$state == "05" & y < 1975
  hh_1982 <- df$state == "02" & y == 1982
  hh_june <- hh_1982 & date == "1982-06-06"
  sl_ocr <- df$state == "10" & y %in% c(1970, 1975)

  # Pins: each rule must still describe the data it was written for.
  stopifnot(
    sum(hh_1982) == 2, sum(hh_june) == 1,
    setequal(date[hh_1982], c("1982-06-06", "1982-12-19")),
    setequal(y[nrw_kreis], c(1947, 1950, 1954, 1958, 1962, 1966, 1970)),
    !any(df$ags[nrw_kreis] %in% df$ags[df$state == "05" & y >= 1975])
  )
  sl70 <- df[df$state == "10" & y == 1970, ]
  sl75 <- df[df$state == "10" & y == 1975, ]
  if (nrow(sl70) == 52 ||
      (nrow(sl75) == 52 && !any(sl75$valid_votes > sl75$number_voters, na.rm = TRUE))) {
    stop("Saarland 1970/1975 now look repaired: review their exclusion in code/shared/state_pre1990.R")
  }
  stopifnot(nrow(sl70) == 48, nrow(sl75) == 51,
            sum(sl75$valid_votes > sl75$number_voters, na.rm = TRUE) == 3)

  reason <- rep(NA_character_, nrow(df))
  reason[nrw_kreis] <- "NRW before 1975: Kreis-level units with synthetic codes, not Gemeinden"
  reason[hh_june] <- "Hamburg 6 June 1982: second election in 1982; the 19 December 1982 election is kept"
  reason[sl_ocr] <- "Saarland 1970/1975: OCR rows fail internal checks (Gemeinden missing; 1975 valid votes above voters)"

  out <- df[!is.na(reason), intersect(c("ags", "election_year", "election_date", "state",
                                        "eligible_voters", "number_voters", "valid_votes"),
                                      names(df))]
  out$reason <- reason[!is.na(reason)]
  out$source <- rep("code/shared/state_pre1990.R", nrow(out))
  list(keep = df[is.na(reason), , drop = FALSE], out = out)
}

# Crosswalk rows for the elections before 1990: copies of the 1990 rows of
# `cw` (which has an `election_year` column) for each year in `years`, with
# area, population and employees NA.
gerda_state_pre1990_crosswalk <- function(cw, years) {
  years <- sort(unique(as.integer(years[years < 1990])))
  if (!length(years)) return(cw)
  stopifnot(!any(cw$election_year < 1990))
  cw90 <- cw[cw$election_year == 1990, ]
  stopifnot(nrow(cw90) > 0)
  for (v in intersect(c("area", "population", "employees"), names(cw90))) cw90[[v]] <- NA_real_
  rows <- dplyr::bind_rows(lapply(years, function(yr) {
    r <- cw90
    r$election_year <- rep(yr, nrow(r))
    r
  }))
  dplyr::bind_rows(cw, rows)
}

# Stadt Lahn (Hessen, Landtagswahl 1978, code 06117000). Formed on 1 January
# 1977 from Gießen, Wetzlar and 14 Gemeinden, dissolved on 31 July 1979 into
# Gießen, Wetzlar, Heuchelheim, Lahnau and Wettenberg. The source reports the
# 1978 election for the Stadt Lahn as one unit, so its votes go to the five
# successors in proportion to their eligible voters: the mean of each one's
# share of the five's electorate in 1974 and 1982, the elections before and
# after. All five thus carry the Stadt Lahn's party shares in 1978.
gerda_state_lahn_successors <- c(
  "06531005", # Gießen
  "06531007", # Heuchelheim
  "06531018", # Wettenberg
  "06532015", # Lahnau
  "06532023"  # Wetzlar
)

gerda_state_lahn_weights <- function(df) {
  he <- df[df$state == "06" & df$ags %in% gerda_state_lahn_successors &
             df$election_year %in% c(1974, 1982), ]
  stopifnot(nrow(he) == 10, !anyNA(he$eligible_voters),
            setequal(he$ags, gerda_state_lahn_successors))
  share <- function(yr) {
    x <- he[he$election_year == yr, ]
    setNames(x$eligible_voters / sum(x$eligible_voters), x$ags)[gerda_state_lahn_successors]
  }
  w <- (share(1974) + share(1982)) / 2
  stopifnot(abs(sum(w) - 1) < 1e-12)
  w
}

# Adds crosswalk rows for 06117000 in 1978: the successors' own 1978 rows
# (copies of their 1990 rows), with pop_cw scaled by the weights above and
# area_cw by each successor's share of the five's 1990 area.
gerda_state_lahn_split <- function(cw, df) {
  if (!any(df$ags == "06117000")) return(cw)
  stopifnot(identical(sort(unique(as.integer(df$election_year[df$ags == "06117000"]))), 1978L),
            !any(cw$ags == "06117000"))
  w <- gerda_state_lahn_weights(df)
  a90 <- cw[cw$election_year == 1990 & cw$ags %in% gerda_state_lahn_successors, ]
  stopifnot(setequal(a90$ags, gerda_state_lahn_successors), !anyDuplicated(a90$ags),
            !anyNA(a90$area))
  a <- setNames(a90$area / sum(a90$area), a90$ags)
  rows <- cw[cw$election_year == 1978 & cw$ags %in% gerda_state_lahn_successors, ]
  stopifnot(setequal(rows$ags, gerda_state_lahn_successors))
  rows$pop_cw <- rows$pop_cw * unname(w[rows$ags])
  rows$area_cw <- rows$area_cw * unname(a[rows$ags])
  rows$ags <- rep("06117000", nrow(rows))
  dplyr::bind_rows(cw, rows)
}

# Party shares withheld because the source prints an impossible figure and no
# official count is at hand (decided by Vincent, 2026-12-08). 01b checks that
# the source still prints `source_share`, then sets the share and the residual
# `other` to NA; the harmonized files set `other` and the bloc holding the party
# to NA in the rows where the share is NA. Empty since 2026-12-09: its one row,
# Stadt Bremen 1967, moved to gerda_state_share_corrections() once the office
# sent the count.
gerda_state_withheld_shares <- function() {
  data.frame(state = character(0), election_year = integer(0), ags = character(0),
             party = character(0), source_share = numeric(0), stringsAsFactors = FALSE)
}

# Party shares the source prints wrongly, replaced by an official count. The
# reader checks that the source still prints `source_share` (so a corrected
# source stops the run) and sets the share to votes / valid_votes before it
# computes the residual `other`. Stadt Bremen 1967: the source (Statistische
# Berichte aus Bremen B III 2 - 1/67, Tabelle 20) gives the NPD 6.0 %, the
# figure of the postal-vote row below it, against 7.9 % in Bremerhaven and
# 8.8 % in the Land. The Statistisches Landesamt Bremen sent the official count
# on 2026-12-09 (Bremen Infosystem table 14311-01-02; copy in
# raw/Landtagswahlen/Bremen/StaLA_2026-12-09/): 30,227 of 333,701 valid votes,
# which with Bremerhaven's 5,667 gives the Land's 35,894.
gerda_state_share_corrections <- function() {
  data.frame(state = "04", election_year = 1967L, ags = "04011000",
             party = "npd", source_share = 0.06,
             votes = 30227, valid_votes = 333701,
             source = "Statistisches Landesamt Bremen, Bremen Infosystem 14311-01-02 (2026-12-09)",
             stringsAsFactors = FALSE)
}
