## pool_named_independents: independents whose ballot label is their own name --
##
## Some sources label an independent Wahlkreis candidate with the candidate's
## own name: Brandenburg "EB <surname>", Niedersachsen 2003 "Einzelbewerber:
## <name>", Mecklenburg-Vorpommern 2011 "<name> (Einzelbewerber)", and the bare
## surname or full name in Hessen 2009, Hamburg, Rheinland-Pfalz and Sachsen.
## GERDA does not publish private persons' names as party columns. These labels
## are pooled into "EB" (normalised to the column `eb`), as Berlin's sources do
## themselves: one row per Wahlkreis and ballot, holding the sum where a named
## independent stood and the source's own notation (NA or 0) elsewhere. Where
## two of them stood in one Wahlkreis (Niedersachsen 2003, Sachsen 2019), `eb`
## is their sum; the individual results stay in the raw source files only.
## Decided by Vincent Heddesheimer on 2026-12-18.
##
## The labels are pinned in data/state_elections/metadata/
## ltw_wkr_named_independents.csv by the first 16 hex digits of the SHA-1 of the
## label as the source prints it (trimmed, UTF-8), so that no tracked file holds
## a name. Each parser applies the pins whose `parser` column names it, and
## stops if a pin no longer matches exactly the pinned number of Wahlkreise with
## votes (a re-issued or re-parsed source must be checked again by hand).
## 00_he09_pdf_parse.py applies its pins in Python with the same hash;
## 00_sn_pdf_parse.py writes "EB" directly, by column position.

NAMED_INDEP_PINS <- here::here("data", "state_elections", "metadata",
                               "ltw_wkr_named_independents.csv")

label_sha1 <- function(x) {
  if (!requireNamespace("digest", quietly = TRUE)) {
    stop("package 'digest' is needed to match the pinned label hashes")
  }
  u <- unique(x)
  h <- vapply(enc2utf8(trimws(u)), function(s) {
    substr(digest::digest(s, algo = "sha1", serialize = FALSE), 1L, 16L)
  }, character(1), USE.NAMES = FALSE)
  h[match(x, u)]
}

read_named_indep_pins <- function(parser = NULL) {
  pins <- data.table::fread(NAMED_INDEP_PINS, encoding = "UTF-8",
                            colClasses = list(character = c("state_abbr", "parser",
                                                            "label_sha1", "column_sha1")))
  if (!is.null(parser)) {
    sel <- pins$parser == parser   # evaluated outside [.data.table: `parser` is also a column
    pins <- pins[sel]
  }
  pins
}

pool_named_independents <- function(dt, parser) {
  pins <- read_named_indep_pins(parser)
  if (nrow(pins) == 0L) stop("no named-independent pins for ", parser)
  dt <- data.table::as.data.table(dt)
  dt[, pool_row_ := .I]
  key_dt  <- paste(dt$state_abbr, dt$election_year, label_sha1(dt$party_raw))
  key_pin <- paste(pins$state_abbr, pins$election_year, pins$label_sha1)
  hit <- key_dt %in% key_pin

  # every pin must match the pinned number of Wahlkreis-ballots with votes
  got <- vapply(key_pin, function(k) {
    sum(key_dt == k & !is.na(dt$votes) & dt$votes > 0)
  }, numeric(1), USE.NAMES = FALSE)
  off <- which(got != pins$n_wkr)
  if (length(off) > 0L) {
    print(cbind(pins[, .(state_abbr, election_year, label_sha1, n_wkr)], found = got)[off])
    stop(parser, ": named-independent pins do not match the source (see above)")
  }
  # "EB" must not already exist in a pinned state-year (it would be merged)
  sy_pin <- unique(paste(pins$state_abbr, pins$election_year))
  pre <- dt[!hit & party_raw == "EB" & paste(state_abbr, election_year) %in% sy_pin]
  if (nrow(pre) > 0L) stop(parser, ": a pinned state-year already holds EB rows")

  dt[hit, party_raw := "EB"]
  grp <- setdiff(names(dt), c("votes", "pool_row_"))
  pooled <- dt[hit, .(votes = if (all(is.na(votes))) votes[1L] else sum(votes, na.rm = TRUE),
                      pool_row_ = min(pool_row_)), by = grp]
  out <- rbind(dt[!hit], pooled, use.names = TRUE)
  data.table::setorder(out, pool_row_)
  out[, pool_row_ := NULL]
  data.table::setcolorder(out, setdiff(names(dt), "pool_row_"))
  dup <- out[party_raw == "EB", .N, by = .(state_abbr, election_year, wkr_nr, stimme)][N > 1L]
  if (nrow(dup) > 0L) {
    print(dup)
    stop(parser, ": more than one EB row per Wahlkreis and ballot after pooling")
  }
  cat(sprintf("%s: %d named-independent labels in %d state-years pooled as EB (%d -> %d rows)\n",
              parser, nrow(pins), length(sy_pin), nrow(dt), nrow(out)))
  out[]
}
