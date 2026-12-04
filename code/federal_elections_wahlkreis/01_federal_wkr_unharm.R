#### Bundestagswahlen at WAHLKREIS level — Stage 1: unharmonized ####
## Parses the official Bundeswahlleiterin constituency result files grabbed by
## 00_download_raw.R and builds the unharmonized dataset, mirroring the
## conventions of the state Wahlkreis pipeline (code/state_elections_wahlkreis/)
## and the GERDA municipality-level federal data:
##   - party columns stored as VOTE SHARES (of valid_votes); counts kept in the
##     long file
##   - other = residual (independents/Übrige/tiny lists); cdu_csu = Union alias
##   - column order: flags, meta, sorted party shares, other, cdu_csu
##   - unharmonized: each election on its OWN Wahlkreis definition (242 in 1949,
##     248 in 1965-1987, 328 in 1990-1998, 299 since 2002)
##
## Three source layouts are handled:
##   - kerg2 (flat/long):  2017, 2021, 2025
##   - kerg  (classic wide, auto-detecting the 2002 "old" 2-col layout vs the
##            2005-2013 "modern" 4-col layout with Vorperiode):  2002-2013
##   - kerg  (classic wide, 1949-1998 layout: CP1252, Land as a code, one vote
##            in 1949): parse_kerg_hist()
## Every file is checked before use: in every column, the Wahlkreise of a Land add
## up to the file's Land row and the Land rows to its Bund row; in every Wahlkreis
## and Stimme, the valid votes equal the sum of the party and pooled columns.
##
## Inputs : data/federal_elections/wahlkreis_level/raw/BTW{49..25}/
## Outputs: data/federal_elections/wahlkreis_level/final/federal_wkr_unharm_long.{csv,rds}
##          data/federal_elections/wahlkreis_level/final/federal_wkr_unharm.{csv,rds}
##
## Authors: Hanno Hilbig (with Claude Code assistance), July 2026

#### Setup ####
rm(list = ls())
for (pkg in c("here", "data.table")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  suppressMessages(library(pkg, character.only = TRUE))
}
here::i_am("code/federal_elections_wahlkreis/01_federal_wkr_unharm.R")
source(here("code", "federal_elections_wahlkreis", "_normalise_party.R"))
normalise_party_v <- function(x) vapply(x, normalise_party, character(1), USE.NAMES = FALSE)

raw_root <- here("data", "federal_elections", "wahlkreis_level", "raw")
out_dir  <- here("data", "federal_elections", "wahlkreis_level", "final")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

## Land numbers (AGS order) and names; also used to read the 1949-1998 Land rows.
state_names <- c(
  "01" = "Schleswig-Holstein", "02" = "Hamburg", "03" = "Niedersachsen",
  "04" = "Bremen", "05" = "Nordrhein-Westfalen", "06" = "Hessen",
  "07" = "Rheinland-Pfalz", "08" = "Baden-Württemberg", "09" = "Bayern",
  "10" = "Saarland", "11" = "Berlin", "12" = "Brandenburg",
  "13" = "Mecklenburg-Vorpommern", "14" = "Sachsen", "15" = "Sachsen-Anhalt",
  "16" = "Thüringen"
)

#### Generic helpers ####
de_num <- function(x) { x <- gsub("[.[:space:]]", "", x); x[x == ""] <- NA; as.numeric(x) }

to_matrix <- function(lines) {
  sp <- strsplit(lines, ";", fixed = TRUE)
  nc <- max(lengths(sp))
  t(vapply(sp, function(x) {
    x <- c(x, rep("", nc - length(x)))
    enc2utf8(trimws(gsub('^"|"$', "", x)))
  }, character(nc)))
}

## Reconcile a file against its own summary rows. V: numeric matrix, one row per
## Gebiet and one column per count (empty cells = 0); nr: Gebiet number of each row
## (Wahlkreis 1-899, Land 901-916, Bund 999; NA for separator rows); wk_land: the
## Land row number (901-916) of each Wahlkreis row. Stops unless, in every column,
## the Wahlkreise of each Land sum to its Land row and the Land rows sum to Bund.
check_wk_land_bund <- function(V, nr, wk_land, yr) {
  V[is.na(V)] <- 0
  is_wk   <- !is.na(nr) & nr >= 1 & nr <= 899
  is_land <- !is.na(nr) & nr >= 901 & nr <= 916
  is_bund <- !is.na(nr) & nr == 999
  if (sum(is_bund) != 1L || anyDuplicated(nr[is_land]) || anyDuplicated(nr[is_wk]))
    stop(sprintf("Year %d: expected one Bund row and unique Land/Wahlkreis rows.", yr))
  if (anyNA(wk_land[is_wk]) || !setequal(wk_land[is_wk], nr[is_land]))
    stop(sprintf("Year %d: Wahlkreise and Land rows do not match one to one.", yr))
  wk_sum <- rowsum(V[is_wk, , drop = FALSE], wk_land[is_wk])
  land   <- V[is_land, , drop = FALSE]
  d_land <- wk_sum[as.character(nr[is_land]), , drop = FALSE] - land
  d_bund <- colSums(land) - V[is_bund, ]
  if (any(d_land != 0))
    stop(sprintf("Year %d: Wahlkreise do not add up to their Land row (%d cells).", yr, sum(d_land != 0)))
  if (any(d_bund != 0))
    stop(sprintf("Year %d: Land rows do not add up to the Bund row (%d columns).", yr, sum(d_bund != 0)))
  invisible(c(wahlkreise = sum(is_wk), laender = sum(is_land), columns = ncol(V)))
}

## Valid votes = party columns + pooled columns (Übrige, independents) in every
## Wahlkreis and Stimme. The reconciliation above cannot see a column that is empty
## at every level, and the driver computes `other` as valid - parties, so such a
## column's votes would land in `other` unnoticed. valid, counted: one value per
## Wahlkreis row (counted = the row's sum over those columns, empty cells = 0).
check_valid_sum <- function(valid, counted, yr, stimme) {
  if (!length(valid) || anyNA(valid) || anyNA(counted) || any(valid != counted))
    stop(sprintf("Year %d %s: valid votes differ from the sum of the party and pooled columns in %d Wahlkreise.",
                 yr, stimme, sum(is.na(valid) | is.na(counted) | valid != counted)))
  invisible(TRUE)
}

#### Parser: classic kerg (2002 "old" + 2005-2013 "modern") ####
## Returns list(parties, meta): one row per (wkr_nr, stimme, party_raw) and per
## (wkr_nr, stimme). Only Wahlkreis rows (Nr 1-299) are kept; summary rows
## (Länder 901-916, Bundesgebiet 999) are used solely for the reconciliation
## check below.
## Column identity is read from the header rows, NOT assumed from fixed block
## widths: the 2002 file mixes 2-column (Erst+Zweit) parties with tail parties
## that have a single Erststimmen-only column, so a fixed stride mis-aligns them.
parse_classic <- function(path, year) {
  L <- readLines(path, warn = FALSE, encoding = "latin1")
  L <- L[!grepl("^#", L)]
  L <- L[nchar(trimws(L)) > 0]
  modern <- any(grepl("Vorperiode|Endg.ltig", L[1:3]))
  m  <- to_matrix(L)
  hdr_n <- if (modern) 3L else 2L
  H1 <- m[1, ]; H2 <- m[2, ]; H3 <- if (modern) m[3, ] else rep("Endgültig", ncol(m))
  D  <- m[-(1:hdr_n), , drop = FALSE]
  nc <- ncol(m)
  nr <- suppressWarnings(as.integer(D[, 1]))
  name <- D[, 2]
  land_raw <- suppressWarnings(as.integer(D[, 3]))
  land_nr <- if (modern) land_raw else land_raw - 900L        # modern: 1-16; old: 901-916

  locf <- function(x) { x[x == ""] <- NA; for (i in seq_along(x)) if (is.na(x[i]) && i > 1) x[i] <- x[i - 1]; x }
  grp <- locf(H1)                       # group (meta name or party) per column
  s   <- if (modern) locf(H2) else H2   # stimme label per column
  st  <- ifelse(grepl("^Erst", s), "erststimme",
                ifelse(grepl("^Zweit", s), "zweitstimme", NA_character_))
  endg <- if (modern) grepl("Endg", H3) else rep(TRUE, nc)
  data_cols <- (4:nc)[endg[4:nc]]       # skip id cols 1-3; keep Endgültig only
  # Wahlkreis -> Land -> Bund in every Endgültig column (meta and parties). Land
  # rows are 901-916 in AGS order; Wahlkreis rows give 901-916 (2002) or 1-16.
  check_wk_land_bund(vapply(data_cols, function(c) de_num(D[, c]), numeric(nrow(D))),
                     nr, if (modern) 900L + land_raw else land_raw, year)

  meta_groups <- c("Wahlberechtigte", "Wähler", "Wählende", "Ungültige", "Gültige")
  # Meta single value (eligible/voters): first non-NA across that group's Endgültig cols.
  get_meta1 <- function(group) {
    cols <- data_cols[grp[data_cols] == group]
    if (!length(cols)) return(rep(NA_real_, nrow(D)))
    vals <- vapply(cols, function(c) de_num(D[, c]), numeric(nrow(D)))
    if (is.null(dim(vals))) vals <- matrix(vals, ncol = length(cols))
    apply(vals, 1, function(r) { r <- r[!is.na(r)]; if (length(r)) r[1] else NA_real_ })
  }
  get_meta_st <- function(group, stimme) {
    cols <- data_cols[grp[data_cols] == group & st[data_cols] == stimme & !is.na(st[data_cols])]
    if (!length(cols)) return(rep(NA_real_, nrow(D)))
    de_num(D[, cols[1]])
  }
  elig   <- get_meta1("Wahlberechtigte")
  voters <- if (any(grp == "Wähler", na.rm = TRUE)) get_meta1("Wähler") else get_meta1("Wählende")
  inv_e  <- get_meta_st("Ungültige", "erststimme"); inv_z <- get_meta_st("Ungültige", "zweitstimme")
  val_e  <- get_meta_st("Gültige",   "erststimme"); val_z <- get_meta_st("Gültige",   "zweitstimme")

  party_cols <- data_cols[!(grp[data_cols] %in% meta_groups) &
                          !grepl("^Übrige|^Sonstige", grp[data_cols]) &
                          !is.na(st[data_cols]) & !is.na(grp[data_cols]) & grp[data_cols] != ""]
  pool_cols <- data_cols[grepl("^Übrige|^Sonstige", grp[data_cols]) & !is.na(st[data_cols])]
  is_wk <- !is.na(nr) & nr >= 1 & nr <= 899
  for (s_ in c("erststimme", "zweitstimme")) {
    cs <- c(party_cols, pool_cols)
    cs <- cs[st[cs] == s_]
    counted <- Reduce(`+`, lapply(cs, function(c) { v <- de_num(D[, c]); v[is.na(v)] <- 0; v }))
    check_valid_sum((if (s_ == "erststimme") val_e else val_z)[is_wk], counted[is_wk], year, s_)
  }
  plist <- lapply(party_cols, function(c) data.table(
    gebiet_nr = nr, name = name, land_nr = land_nr,
    party_raw = grp[c], stimme = st[c], votes = de_num(D[, c])
  ))
  parties <- rbindlist(plist)
  meta <- rbind(
    data.table(gebiet_nr = nr, name, land_nr, stimme = "erststimme",
               eligible_voters = elig, number_voters = voters, valid_votes = val_e, invalid_votes = inv_e),
    data.table(gebiet_nr = nr, name, land_nr, stimme = "zweitstimme",
               eligible_voters = elig, number_voters = voters, valid_votes = val_z, invalid_votes = inv_z)
  )
  win <- parties[gebiet_nr >= 1 & gebiet_nr <= 299 & stimme == "erststimme",
                 .(elected_raw = party_raw[which.max(votes)]), by = gebiet_nr]
  list(parties = parties, meta = meta, win = win, year = year)
}

#### Parser: kerg2 (flat) ####
parse_kerg2 <- function(path, year) {
  d <- fread(path, skip = "Wahlart", sep = ";", encoding = "UTF-8", colClasses = "character", fill = TRUE)
  setnames(d, 1, "Wahlart")
  d[, Anzahl := de_num(Anzahl)]
  d[, stimme := fifelse(Stimme == "1", "erststimme", fifelse(Stimme == "2", "zweitstimme", NA_character_))]
  d[, gnr := suppressWarnings(as.integer(Gebietsnummer))]
  wk <- d[Gebietsart == "Wahlkreis"]

  # Wahlkreis -> Land -> Bund for every group and Stimme (Einzelbewerber are named
  # per Wahlkreis but summed per Land and Bund, so they are pooled into one group).
  rc <- d[Gebietsart %in% c("Wahlkreis", "Land", "Bund")]
  rc[, nr := fifelse(Gebietsart == "Wahlkreis", gnr, fifelse(Gebietsart == "Land", 900L + gnr, 999L))]
  rc[, wk_land := fifelse(Gebietsart == "Wahlkreis", 900L + suppressWarnings(as.integer(UegGebietsnummer)), NA_integer_)]
  rc[, grp := paste(Gruppenart, fifelse(Gruppenart == "Einzelbewerber/Wählergruppe", "", Gruppenname), Stimme, sep = "|")]
  rcw <- dcast(rc, nr + wk_land ~ grp, value.var = "Anzahl", fun.aggregate = function(x) sum(x, na.rm = TRUE), fill = 0)
  check_wk_land_bund(as.matrix(rcw[, !c("nr", "wk_land")]), rcw$nr, rcw$wk_land, year)
  # Valid votes = every non-meta group (parties, Einzelbewerber, the "Übrige" system
  # group) per Wahlkreis and Stimme.
  meta_names <- c("Wahlberechtigte", "Wähler", "Wählende", "Ungültige", "Gültige")
  vs <- wk[!is.na(stimme), .(
    n_valid = sum(Gruppenart == "System-Gruppe" & Gruppenname == "Gültige"),
    valid   = sum(Anzahl[Gruppenart == "System-Gruppe" & Gruppenname == "Gültige"]),
    counted = sum(Anzahl[!(Gruppenart == "System-Gruppe" & Gruppenname %in% meta_names)], na.rm = TRUE)),
    by = .(gnr, stimme)]
  if (any(vs$n_valid != 1L) || !setequal(vs$gnr, unique(wk$gnr)) || nrow(vs) != 2L * uniqueN(wk$gnr))
    stop(sprintf("Year %d: expected one Gültige row per Wahlkreis and Stimme.", year))
  for (s_ in c("erststimme", "zweitstimme")) check_valid_sum(vs[stimme == s_]$valid, vs[stimme == s_]$counted, year, s_)

  # Named parties only, excluding the "sonstige"/"Übrige" residual bucket (which
  # the classic parser also drops -> it goes to `other`). Keep the Wahlkreis rows
  # and the Bund total (remapped to nr 999, matching the classic parser) so the
  # driver's Wahlkreis->national reconciliation runs for kerg2 years too.
  is_party <- d$Gruppenart == "Partei" & !is.na(d$stimme) &
    !grepl("^sonstige|^übrige", d$Gruppenname, ignore.case = TRUE)
  wk_parties <- d[is_party & Gebietsart == "Wahlkreis",
                  .(gebiet_nr = gnr, name = Gebietsname,
                    land_nr = suppressWarnings(as.integer(UegGebietsnummer)),
                    stimme, party_raw = Gruppenname, votes = Anzahl)]
  bund_parties <- d[is_party & Gebietsart == "Bund",
                    .(gebiet_nr = 999L, name = "Bund", land_nr = NA_integer_,
                      stimme, party_raw = Gruppenname, votes = Anzahl)]
  parties <- rbind(wk_parties, bund_parties)
  mk <- function(nm) wk[Gruppenname == nm]
  elig <- mk("Wahlberechtigte")[, .(gebiet_nr = gnr, eligible_voters = Anzahl)]
  vot  <- wk[Gruppenname %in% c("Wählende", "Wähler"), .(gebiet_nr = gnr, number_voters = Anzahl)]
  val  <- mk("Gültige")[!is.na(stimme),  .(gebiet_nr = gnr, stimme, valid_votes = Anzahl)]
  inv  <- mk("Ungültige")[!is.na(stimme), .(gebiet_nr = gnr, stimme, invalid_votes = Anzahl)]
  nm   <- unique(wk[, .(gebiet_nr = gnr, name = Gebietsname, land_nr = suppressWarnings(as.integer(UegGebietsnummer)))])
  meta <- CJ(gebiet_nr = unique(wk$gnr), stimme = c("erststimme", "zweitstimme"))
  meta <- Reduce(function(a, b) merge(a, b, by = intersect(names(a), names(b)), all.x = TRUE),
                 list(meta, nm, elig, vot, val, inv))
  # Wahlkreis winner = party with most Erststimmen. The kerg2 "Gewählt" column
  # (2025 only) names the same party in 276 Wahlkreise; the other 23 winners got
  # no seat under the 2023 electoral law and are still recorded as winners here.
  win <- wk_parties[stimme == "erststimme",
                    .(elected_raw = party_raw[which.max(votes)]), by = gebiet_nr]
  list(parties = parties, meta = meta, win = win, year = year)
}

#### Parser: classic kerg 1949-1998 ####
## Same wide layout as 2002, but: Windows-1252 text (en dash 0x96 in names); the
## Land as a two-letter code (1949-1994) or as the number of the file's own Land
## row (1998, whose 912-916 run MV, BB, ST, TH, SN, not in AGS order); one vote
## in 1949 (no Erst/Zweit row, stimme = "einzelstimme"); parties that stood for
## one vote only have a single column; and pooled columns that are not parties
## (`resid_labels`) go to `other`. Every column is reconciled Wahlkreis -> Land ->
## Bund, valid votes must equal the sum of all party and pooled columns, and voters
## must equal invalid + valid votes except in the pinned source rows below.
resid_labels <- c("Übrige", "UEBRIGE", "Parteilose", "Einzelbewerber")
land_codes <- c(SH = "01", HH = "02", NI = "03", HB = "04", NW = "05", HE = "06",
                RP = "07", BW = "08", BY = "09", SL = "10", BE = "11", BB = "12",
                MV = "13", SN = "14", ST = "15", TH = "16")
## Wahlkreis 247 Sankt Wendel, Zweitstimmen: the source's voters exceed invalid +
## valid votes by 80 (1980) and 1 (1983); the gap carries into the Saarland and
## Bund rows of the file. Kept as published.
voter_identity_exceptions <- data.table(year = c(1980L, 1983L), gebiet_nr = 247L,
                                        stimme = "zweitstimme", gap = c(80, 1))

parse_kerg_hist <- function(path, year) {
  L <- iconv(readLines(path, warn = FALSE, encoding = "bytes"), from = "CP1252", to = "UTF-8")
  if (anyNA(L)) stop(sprintf("Year %d: file is not valid Windows-1252 text.", year))
  L <- L[!grepl("^#", L) & nchar(gsub("[;[:space:]]", "", L)) > 0]
  m  <- to_matrix(L)
  H1 <- m[1, ]; H2 <- m[2, ]
  if (H1[1] != "Wahlkreis" || H1[3] != "Land" || H2[1] != "Nr." || H2[2] != "Name")
    stop(sprintf("Year %d: unexpected header rows.", year))
  D  <- m[-(1:2), , drop = FALSE]
  nr <- suppressWarnings(as.integer(D[, 1]))
  # Separator rows carry no Gebiet number (one in 1972 holds two zeros); drop them
  # only if every cell is empty or zero.
  if (any(!D[is.na(nr), ] %in% c("", "0"))) stop(sprintf("Year %d: values in a row without a Gebiet number.", year))
  D <- D[!is.na(nr), , drop = FALSE]; nr <- nr[!is.na(nr)]
  is_wk <- !is.na(nr) & nr >= 1 & nr <= 899
  is_land <- !is.na(nr) & nr >= 901 & nr <= 916
  is_bund <- !is.na(nr) & nr == 999
  if (!all(is_wk | is_land | is_bund)) stop(sprintf("Year %d: row with an unknown Gebiet number.", year))

  cols <- which(seq_along(H1) >= 4 & H1 != "")
  if (any(D[, setdiff(4:ncol(m), cols)] != ""))
    stop(sprintf("Year %d: values in a column without a header.", year))
  grp <- H1[cols]
  single <- year == 1949L
  one_value <- grp %in% c("Wahlberechtigte", "Wähler")
  st <- if (single) rep("einzelstimme", length(cols)) else
    ifelse(H2[cols] == "Erststimmen", "erststimme", ifelse(H2[cols] == "Zweitstimmen", "zweitstimme", NA_character_))
  if (single && any(H2[cols] != "")) stop("1949: unexpected Erst/Zweit labels.")
  if (any(is.na(st[!one_value])) || any(H2[cols][one_value] != ""))
    stop(sprintf("Year %d: column without a valid Stimme label.", year))
  st[one_value] <- NA_character_
  if (anyDuplicated(paste(grp, st)) || sum(grp == "Wahlberechtigte") != 1L || sum(grp == "Wähler") != 1L)
    stop(sprintf("Year %d: duplicate or missing columns.", year))
  V <- vapply(cols, function(c) de_num(D[, c]), numeric(nrow(D)))
  if (anyNA(V)) stop(sprintf("Year %d: empty count cells.", year))

  # Land of each row: Land rows by their name (checked against the code where the
  # file gives one); Wahlkreis rows by code (1949-1994) or Land row number (1998).
  key <- function(x) { x <- toupper(x); for (u in list(c("Ä", "AE"), c("Ö", "OE"), c("Ü", "UE"), c("ß", "SS"))) x <- gsub(u[1], u[2], x, fixed = TRUE); x }
  land_state <- setNames(names(state_names), key(state_names))[key(D[is_land, 2])]
  code_state <- unname(land_codes[D[is_land, 3]])
  if (anyNA(land_state) || any(!is.na(code_state) & code_state != land_state) ||
      any(D[is_land, 3] != "" & is.na(code_state)))
    stop(sprintf("Year %d: Land rows do not match their codes.", year))
  landrow_of_code <- setNames(nr[is_land], land_state)
  wk_code <- D[, 3]
  wk_land <- ifelse(grepl("^9[0-9]{2}$", wk_code), suppressWarnings(as.integer(wk_code)),
                    unname(landrow_of_code[land_codes[wk_code]]))
  wk_land[!is_wk] <- NA_integer_
  check_wk_land_bund(V, nr, wk_land, year)
  land_nr <- as.integer(setNames(land_state, nr[is_land])[as.character(wk_land)])

  # Identities on every Wahlkreis row.
  meta_grp <- grp %in% c("Wahlberechtigte", "Wähler", "Ungültige", "Gültige")
  resid <- grp %in% resid_labels
  stimmen <- if (single) "einzelstimme" else c("erststimme", "zweitstimme")
  col_of <- function(g, s) { j <- which(grp == g & (is.na(s) | st == s)); if (length(j) != 1L) stop(sprintf("Year %d: no single '%s' column.", year, g)); j }
  gaps <- rbindlist(lapply(stimmen, function(s) {
    valid <- V[, col_of("Gültige", s)]
    if (any((rowSums(V[, !meta_grp & st == s, drop = FALSE]) - valid)[is_wk] != 0))
      stop(sprintf("Year %d %s: valid votes differ from the sum of the party columns.", year, s))
    gap <- V[, col_of("Wähler", NA)] - V[, col_of("Ungültige", s)] - valid
    data.table(gebiet_nr = nr, stimme = s, gap = gap)[is_wk & gap != 0]
  }))
  gap_key <- function(x) sort(paste(x$gebiet_nr, x$stimme, x$gap))
  y_file <- year   # `year` is also a column of voter_identity_exceptions
  if (!identical(gap_key(gaps), gap_key(voter_identity_exceptions[year == y_file])))
    stop(sprintf("Year %d: voters != invalid + valid votes outside the pinned exceptions.", year))

  name <- D[, 2]   # as published (dashes, capitals 1976-1987)
  keep <- is_wk | is_bund
  pcols <- which(!meta_grp & !resid)
  parties <- rbindlist(lapply(pcols, function(j) data.table(
    gebiet_nr = nr[keep], name = name[keep], land_nr = land_nr[keep],
    party_raw = grp[j], stimme = st[j], votes = V[keep, j])))
  meta <- rbindlist(lapply(stimmen, function(s) data.table(
    gebiet_nr = nr[is_wk], name = name[is_wk], land_nr = land_nr[is_wk], stimme = s,
    eligible_voters = V[is_wk, col_of("Wahlberechtigte", NA)],
    number_voters = V[is_wk, col_of("Wähler", NA)],
    valid_votes = V[is_wk, col_of("Gültige", s)], invalid_votes = V[is_wk, col_of("Ungültige", s)])))

  # Direktmandat: the named party with most first (1949: only) votes. A pooled
  # column (independents, Übrige) that beats every named party is reported as
  # `pooled_top`; the driver then needs a pinned winner for that Wahlkreis.
  wst <- stimmen[1]
  W_named <- V[is_wk, pcols[st[pcols] == wst], drop = FALSE]
  W_pool  <- V[is_wk, which(resid & st == wst), drop = FALSE]
  top <- apply(W_named, 1, max)
  if (any(rowSums(W_named == top) > 1L)) stop(sprintf("Year %d: tie for the most first votes.", year))
  pool_top <- if (ncol(W_pool)) apply(W_pool, 1, max) else rep(0, sum(is_wk))
  if (any(pool_top == top)) stop(sprintf("Year %d: pooled column ties with the top party.", year))
  win <- data.table(gebiet_nr = nr[is_wk],
                    elected_raw = grp[pcols[st[pcols] == wst]][max.col(W_named, ties.method = "first")],
                    pooled_top = pool_top > top)
  list(parties = parties, meta = meta, win = win, year = year)
}

#### Drive all elections ####
sources <- list(
  list(1949, "BTW49/btw49_kerg.csv",      parse_kerg_hist),
  list(1953, "BTW53/btw53_kerg.csv",      parse_kerg_hist),
  list(1957, "BTW57/btw57_kerg.csv",      parse_kerg_hist),
  list(1961, "BTW61/btw61_kerg.csv",      parse_kerg_hist),
  list(1965, "BTW65/btw65_kerg.csv",      parse_kerg_hist),
  list(1969, "BTW69/btw69_kerg.csv",      parse_kerg_hist),
  list(1972, "BTW72/btw72_kerg.csv",      parse_kerg_hist),
  list(1976, "BTW76/btw76_kerg.csv",      parse_kerg_hist),
  list(1980, "BTW80/btw80_kerg.csv",      parse_kerg_hist),
  list(1983, "BTW83/btw83_kerg.csv",      parse_kerg_hist),
  list(1987, "BTW87/btw87_kerg.csv",      parse_kerg_hist),
  list(1990, "BTW90/btw90_kerg.csv",      parse_kerg_hist),
  list(1994, "BTW94/btw94_kerg.csv",      parse_kerg_hist),
  list(1998, "BTW98/btw98_kerg.csv",      parse_kerg_hist),
  list(2002, "BTW02/btw02_kerg.csv",      parse_classic),
  list(2005, "BTW05/btw05_kerg.csv",      parse_classic),
  list(2009, "BTW09/btw09_kerg.csv",      parse_classic),
  list(2013, "BTW13/btw13_kerg.csv",      parse_classic),
  list(2017, "BTW17/btw17_kerg2.csv",     parse_kerg2),
  list(2021, "BTW21/w-btw21_kerg2.csv",   parse_kerg2),
  list(2025, "BTW25/btw25_kerg2.csv",     parse_kerg2)
)

all_parties <- list(); all_meta <- list()
for (src in sources) {
  yr <- src[[1]]; path <- file.path(raw_root, src[[2]]); fn <- src[[3]]
  r <- fn(path, yr)
  P <- r$parties[gebiet_nr >= 1 & gebiet_nr <= 899]
  M <- r$meta[gebiet_nr >= 1 & gebiet_nr <= 899]
  # --- per-year national reconciliation against the parser's own summary rows ---
  natl_nr <- if (any(r$parties$gebiet_nr == 999, na.rm = TRUE)) 999L else NA_integer_
  if (!is.na(natl_nr)) {
    b <- r$parties[gebiet_nr == natl_nr, .(bund = sum(votes, na.rm = TRUE)), by = .(party_raw, stimme)]
    s <- P[, .(wk = sum(votes, na.rm = TRUE)), by = .(party_raw, stimme)]
    cc <- merge(b, s, by = c("party_raw", "stimme"), all = TRUE)
    cc[is.na(bund), bund := 0][is.na(wk), wk := 0]
    if (max(abs(cc$bund - cc$wk)) != 0)
      stop(sprintf("Year %d: Wahlkreis sums do not reconcile to national totals.", yr))
  }
  P[, year := yr]; M[, year := yr]
  M <- merge(M, r$win, by = "gebiet_nr", all.x = TRUE)
  all_parties[[as.character(yr)]] <- P
  all_meta[[as.character(yr)]]    <- M
  cat(sprintf("  %d: %d Wahlkreise, %d party rows%s\n", yr, uniqueN(P$gebiet_nr), nrow(P),
              if (!is.na(natl_nr)) " (reconciles to national totals)" else ""))
}
parties <- rbindlist(all_parties, use.names = TRUE)
meta    <- rbindlist(all_meta, use.names = TRUE, fill = TRUE)

#### Normalise party names + aggregate ####
parties[, party := normalise_party_v(party_raw)]
parties <- parties[, .(votes = sum(votes, na.rm = TRUE)),
                   by = .(year, gebiet_nr, name, land_nr, stimme, party)]
meta[, elected_party := ifelse(is.na(elected_raw), NA_character_, normalise_party_v(elected_raw))]

## Direktmandate the vote columns cannot settle. In 1949 the `Parteilose` column
## pools all independent candidates of a Wahlkreis, and in four Wahlkreise it
## beats every party. Three of them elected an independent (Flensburg, Esslingen,
## Mannheim-Land: the three non-party seats of 1949); in Göppingen the column
## pooled several independents and the CDU candidate won. The Bundeswahlleiterin's
## "Ergebnisse früherer Bundestagswahlen" (June 2025, table 10) gives the three
## Parteilose Wahlkreissitze as one in Schleswig-Holstein and two in
## Baden-Württemberg, and the Bundestag's member data (MdB-Stammdaten, April 2026)
## record non-party members for 002, 168 and 180 and a CDU member for 169. A pinned value other
## than "independent" must equal the largest party, and every Wahlkreis where a
## pooled column is largest must be pinned.
winner_pins <- data.table(year = 1949, gebiet_nr = c(2L, 168L, 169L, 180L),
                          pinned = c("independent", "independent", "cdu", "independent"))
if (!"pooled_top" %in% names(meta)) meta[, pooled_top := NA]
pin_chk <- merge(unique(meta[, .(year, gebiet_nr, elected_party, pooled_top)]),
                 winner_pins, by = c("year", "gebiet_nr"), all.x = TRUE)
if (pin_chk[(pooled_top %in% TRUE) != !is.na(pinned), .N] > 0 ||
    pin_chk[!is.na(pinned) & pinned != "independent" & pinned != elected_party, .N] > 0)
  stop("Direktmandat pins do not match the Wahlkreise where a pooled column is largest.")
meta <- merge(meta, winner_pins, by = c("year", "gebiet_nr"), all.x = TRUE)
meta[!is.na(pinned), elected_party := pinned][, c("pinned", "pooled_top") := NULL]

setnames(parties, c("gebiet_nr", "name"), c("wkr_nr", "wkr_name"))
setnames(meta,    c("gebiet_nr", "name"), c("wkr_nr", "wkr_name"))
key_cols <- c("year", "wkr_nr", "stimme")

## State identifier (zero-padded, matching federal_cty_unharm / ltw_wkr_unharm)
## + state name (state_names, defined at the top) + the official election date.
election_dates <- c(
  "1949" = "1949-08-14", "1953" = "1953-09-06", "1957" = "1957-09-15",
  "1961" = "1961-09-17", "1965" = "1965-09-19", "1969" = "1969-09-28",
  "1972" = "1972-11-19", "1976" = "1976-10-03", "1980" = "1980-10-05",
  "1983" = "1983-03-06", "1987" = "1987-01-25", "1990" = "1990-12-02",
  "1994" = "1994-10-16", "1998" = "1998-09-27", "2002" = "2002-09-22", "2005" = "2005-09-18", "2009" = "2009-09-27",
  "2013" = "2013-09-22", "2017" = "2017-09-24", "2021" = "2021-09-26",
  "2025" = "2025-02-23"
)
add_geo <- function(dt) {
  dt[, state := sprintf("%02d", land_nr)]
  dt[, state_name := unname(state_names[state])]
  dt[, election_date := as.Date(unname(election_dates[as.character(year)]))]
  dt[, land_nr := NULL]
  dt[]
}

#### LONG output (counts + shares) ####
long <- merge(parties, meta[, .(year, wkr_nr, stimme, eligible_voters, number_voters,
                                valid_votes, invalid_votes)],
              by = key_cols, all.x = TRUE)
# Add an explicit residual "other" row per (year, Wahlkreis, stimme) so the long
# file (the count-level source of truth) also carries independents / Übrige /
# tiny lists, which otherwise survive only as the `other` share in the wide file.
other_long <- long[, .(votes = unique(valid_votes) - sum(votes, na.rm = TRUE)),
                   by = .(year, wkr_nr, wkr_name, land_nr, stimme, eligible_voters,
                          number_voters, valid_votes, invalid_votes)]
other_long[, party := "other"][votes < 0, votes := 0]
long <- rbind(long, other_long, use.names = TRUE)
long[, vote_share := ifelse(valid_votes > 0, votes / valid_votes, NA_real_)]
long[, turnout := ifelse(eligible_voters > 0, number_voters / eligible_voters, NA_real_)]
long <- add_geo(long)
long[, election_year := as.integer(year)][, year := NULL]
long[, wkr_nr := sprintf("%03d", as.integer(wkr_nr))]
setcolorder(long, c("election_year", "election_date", "wkr_nr", "wkr_name",
                    "state", "state_name", "stimme", "party",
                    "votes", "vote_share", "eligible_voters", "number_voters",
                    "valid_votes", "invalid_votes", "turnout"))
setorder(long, election_year, wkr_nr, stimme, -votes)

#### WIDE output (shares, GERDA-style) ####
named_votes <- parties[, .(named = sum(votes, na.rm = TRUE)), by = key_cols]
base <- merge(meta, named_votes, by = key_cols, all.x = TRUE)
base[is.na(named), named := 0]
base[, other_votes := pmax(valid_votes - named, 0)]

shares <- dcast(parties, year + wkr_nr + stimme ~ party, value.var = "votes",
                fun.aggregate = sum, fill = 0)
party_cols <- setdiff(names(shares), key_cols)
wide <- merge(base, shares, by = key_cols, all.x = TRUE)
for (p in party_cols) wide[is.na(get(p)), (p) := 0]
# convert counts -> shares of valid_votes
for (p in party_cols) wide[, (p) := ifelse(valid_votes > 0, get(p) / valid_votes, NA_real_)]
wide[, other := ifelse(valid_votes > 0, other_votes / valid_votes, NA_real_)]
wide[, cdu_csu := rowSums(cbind(if ("cdu" %in% party_cols) cdu else 0,
                                if ("csu" %in% party_cols) csu else 0), na.rm = TRUE)]
wide[, turnout := ifelse(eligible_voters > 0, number_voters / eligible_voters, NA_real_)]
wide[, flag_no_valid_votes := as.integer(is.na(valid_votes) | valid_votes == 0)]
wide[, flag_naive_turnout_above_1 := as.integer(!is.na(turnout) & turnout > 1)]

# Structural absence -> NA (matching federal_cty_unharm / ltw_wkr_unharm): a
# party that did not contest a given election reads NA that year, not a real 0%
# (which would corrupt panel / first-difference designs). A party that ran but
# scored 0 in a specific Wahlkreis keeps a real 0. Shares still sum to 1 (na.rm).
for (p in party_cols) {
  zero_years <- wide[, .(z = all(is.na(get(p)) | get(p) == 0)), by = year][z == TRUE]$year
  if (length(zero_years)) wide[year %in% zero_years, (p) := NA_real_]
}

wide <- add_geo(wide)
wide[, election_year := as.integer(year)][, year := NULL]
wide[, wkr_nr := sprintf("%03d", as.integer(wkr_nr))]
meta_front <- c("flag_no_valid_votes", "flag_naive_turnout_above_1",
                "election_year", "election_date", "wkr_nr", "wkr_name",
                "state", "state_name", "stimme",
                "eligible_voters", "number_voters", "valid_votes", "invalid_votes",
                "turnout", "elected_party")
ordered_party_cols <- sort(party_cols)
setcolorder(wide, c(meta_front, ordered_party_cols, "other", "cdu_csu"))
wide[, c("named", "other_votes", "elected_raw") := NULL]
setorder(wide, election_year, wkr_nr, stimme)

#### Validation ####
n_wkr <- c("1949" = 242, "1953" = 242, "1957" = 247, "1961" = 247, "1965" = 248,
           "1969" = 248, "1972" = 248, "1976" = 248, "1980" = 248, "1983" = 248,
           "1987" = 248, "1990" = 328, "1994" = 328, "1998" = 328, "2002" = 299,
           "2005" = 299, "2009" = 299, "2013" = 299, "2017" = 299, "2021" = 299,
           "2025" = 299)
wkr_count <- wide[, .(n = uniqueN(wkr_nr), rows = .N,
                      st = paste(sort(unique(stimme)), collapse = ",")), by = election_year]
stopifnot(
  "every election present" = setequal(wkr_count$election_year, as.integer(names(n_wkr))),
  "expected Wahlkreise per election" =
    all(wkr_count$n == n_wkr[as.character(wkr_count$election_year)]),
  "one vote in 1949, two from 1953" =
    all(wkr_count[election_year == 1949]$st == "einzelstimme") &&
    all(wkr_count[election_year > 1949]$st == "erststimme,zweitstimme"),
  "one row per Wahlkreis and Stimme" =
    all(wkr_count$rows == wkr_count$n * ifelse(wkr_count$election_year == 1949, 1, 2))
)
share_sum <- wide[valid_votes > 0, rowSums(.SD, na.rm = TRUE),
                  .SDcols = c(ordered_party_cols, "other")]
cat(sprintf("\nShare rows summing to 1.0 (tol 1e-6): %d / %d\n",
            sum(abs(share_sum - 1) < 1e-6), length(share_sum)))
cat(sprintf("Turnout range: [%.3f, %.3f]; rows turnout>1: %d\n",
            min(wide$turnout, na.rm = TRUE), max(wide$turnout, na.rm = TRUE),
            sum(wide$flag_naive_turnout_above_1)))
cat(sprintf("Direktmandate with a winner: %d / %d wkr-years\n",
            sum(!is.na(wide[stimme != "zweitstimme"]$elected_party)),
            nrow(wide[stimme != "zweitstimme"])))
cat(sprintf("Rows: long=%d, wide=%d; party columns=%d; years=%s\n",
            nrow(long), nrow(wide), length(ordered_party_cols),
            paste(sort(unique(wide$election_year)), collapse = ",")))

#### Write ####
fwrite(long, file.path(out_dir, "federal_wkr_unharm_long.csv"))
saveRDS(as.data.frame(long), file.path(out_dir, "federal_wkr_unharm_long.rds"))
fwrite(wide, file.path(out_dir, "federal_wkr_unharm.csv"))
saveRDS(as.data.frame(wide), file.path(out_dir, "federal_wkr_unharm.rds"))
cat("\nWrote federal_wkr_unharm(.long).{csv,rds} to", out_dir, "\n")
