#### State Elections: Clean raw data (1946-2026) ####
## Builds state_unharm from raw files, replacing the DESTATIS API source.
##
## This script reads municipality-level raw election data for all 16 German
## states (where machine-readable data is available) and produces a unified
## unharmonized dataset. It replaces 01_state_unharm.R (API-based, 2006-2019)
## and 03_state_2022-24.R (manual, 2022-2024) with a single source of truth.
##
## Output: data/state_elections/final/state_unharm.rds / .csv
##
## Authors: Vincent Heddesheimer (with Claude Code assistance)
## Date: February 2026

#### Setup ####
rm(list = ls())
set.seed(20260928)

packages <- c("readxl", "xml2", "here", "janitor", "tidyverse", "data.table", "digest")
for (pkg in packages) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}

setwd(here())

raw_path <- "data/state_elections/raw/Landtagswahlen"
source("code/shared/state_mapping.R")
source("code/shared/state_missingness.R")
source("code/state_elections/bb_verified.R")
source("code/shared/harmonization_audit.R")
source("code/shared/state_pre1990.R")   # gerda_state_withheld_shares()

## Meta columns (non-party) present in every row ----------------------------
meta_cols <- c(
  "ags", "election_year", "state", "election_date",
  "eligible_voters", "number_voters", "valid_votes", "invalid_votes",
  "turnout"
)

## "<year> <ags>" of every row that is given pooled / centrally counted postal
## votes by the pipeline (allocate_pooled_counts(), the Thüringen Wahlkreis
## residual, the Sachsen Briefwahl pools); becomes flag_postal_allocated.
postal_alloc_log <- character(0)

## Every pool and every receiver's share are also recorded, for the companion
## tables metadata/state_postal_pools.csv and state_postal_receivers.csv and
## for postal_allocation_rules.csv (written at the end of this script).
postal_pool_log <- list()
postal_recv_log <- list()
log_postal <- function(label, pool_code, ags, voters_added, valid_added,
                       pool_voters, pool_valid, pool_invalid, weight,
                       n_capped = 0L) {
  st <- sub("^(\\S+) (\\d{4}).*$", "\\1", label)
  yr <- as.integer(sub("^\\S+ (\\d{4}).*$", "\\1", label))
  id <- paste(st, yr, pool_code)
  ## Hessen 1970-1978 hands pools to the Gemeinden of the time, several of
  ## which share today's code: record one receiver per code.
  if (anyDuplicated(ags)) {
    f <- factor(ags, levels = unique(ags))
    voters_added <- as.numeric(tapply(voters_added, f, sum))
    if (length(valid_added) == length(ags))
      valid_added <- as.numeric(tapply(valid_added, f, sum))
    ags <- levels(f)
  }
  postal_pool_log[[length(postal_pool_log) + 1]] <<- data.frame(
    state_abbr = st, election_year = yr, pool_id = id, allocation = label,
    weight = weight, n_receivers = length(ags), receivers = paste(ags, collapse = ";"),
    pool_voters = pool_voters, pool_valid_votes = pool_valid,
    pool_invalid_votes = pool_invalid, n_capped = n_capped)
  postal_recv_log[[length(postal_recv_log) + 1]] <<- data.frame(
    election_year = yr, ags = ags, pool_id = id,
    voters_allocated = voters_added, valid_votes_allocated = valid_added)
}


## normalise_party: map raw party name → snake_case column name ------------
## Aligned with federal elections pipeline naming where possible.
normalise_party <- function(pname, fallback = TRUE) {
  p <- trimws(pname)
  p_up <- toupper(p)
  # Major parties
  if (p_up == "CDU")                                    return("cdu")
  if (grepl("CHRISTLICH.DEMOKRATISCHE UNION", p_up))    return("cdu")
  if (p_up == "CSU")                                    return("csu")
  if (grepl("CHRISTLICH.SOZIALE UNION", p_up))          return("csu")
  if (p_up == "SPD")                                    return("spd")
  if (grepl("SOZIALDEMOKRATISCHE PARTEI", p_up))        return("spd")
  # "^DIE GR(U|Ü|UE)NE", not "^DIE GR": the latter also matched "DIE GRAUEN"
  # and merged their votes into gruene (e.g. Berlin 2021/2023)
  if (grepl("^GR(U|Ü|UE)NE|^B[UÜ]NDNIS\\s*90.*GR|^DIE GR(U|Ü|UE)NE", p_up)) return("gruene")
  if (grepl("^FDP|^F[.]D[.]P", p_up))                  return("fdp")
  if (grepl("^FDP/DVP", p_up))                          return("fdp")
  if (grepl("FREIE DEMOKRATISCHE PARTEI", p_up))        return("fdp")
  if (grepl("LINKE|^PDS|^LL.PDS|^DIE LINKE", p_up))    return("linke_pds")
  if (grepl("^AFD$|^AFD[[:space:]]", p_up))             return("afd")
  if (grepl("^BSW$|^BSW[[:space:]]|WAGENKNECHT", p_up)) return("bsw")
  # Far right
  if (grepl("^NPD", p_up))                              return("npd")
  if (grepl("^REP$|^REPUBLIKANER", p_up))                return("rep")
  if (grepl("^DVU$", p_up))                              return("dvu")
  if (grepl("^III[.]|^DER III", p_up))                   return("iii_weg")
  if (grepl("^DIE.?RECHTE", p_up))                        return("die_rechte")
  if (grepl("HEIMAT$", p_up))                            return("npd")
  # Far left
  if (grepl("^DKP$", p_up))                              return("dkp")
  if (grepl("DEUTSCHE KOMMUNISTISCHE PARTEI", p_up))     return("dkp")
  if (grepl("^MLPD$", p_up))                             return("mlpd")
  if (grepl("^SGP$", p_up))                              return("sgp")
  # Smaller parties (aligned with federal pipeline)
  if (grepl("^PIRATEN", p_up))                           return("piraten")
  if (grepl("^FREIE W[AÄ]HLER|^FW$|^FWG", p_up))       return("freie_wahler")
  if (grepl("^BVB.*FREIE", p_up))                        return("freie_wahler")
  if (grepl("[OÖ]DP$|^[OÖ]DP[[:space:]]", p_up))        return("odp")
  if (grepl("[OÖ]KOLOGISCH.DEMOKRATISCHE PARTEI", p_up)) return("odp")
  if (grepl("^DIE.?PARTEI$|^PARTEI$", p_up))              return("die_partei")
  if (grepl("TIER.?SCHUTZ.*ALLIANZ", p_up))              return("tierschutzallianz")
  if (grepl("TIERSCHUTZ.*HIER", p_up))                   return("tierschutz_hier")
  if (grepl("TIERSCHUTZ", p_up))                          return("tierschutz")
  if (grepl("^V.PARTEI", p_up))                          return("v_partei3")
  if (grepl("^SSW$", p_up))                              return("ssw")
  if (grepl("^VOLT$", p_up))                             return("volt")
  if (grepl("^DIEBASIS|^DIE BASIS", p_up))               return("diebasis")
  if (grepl("B[UÜ]NDNIS\\s*C$|^B[UÜ]NDNIS C[[:space:]]", p_up)) return("bundnis_c")
  if (grepl("B[UÜ]NDNIS.*DEUTSCHLAND", p_up))            return("bundnis_deutschland")
  if (grepl("^FAMILIE$|^FAMILIEN", p_up))                 return("familie")
  if (grepl("^BAYERNPARTEI$|^BP$", p_up))                 return("bp")
  if (grepl("^SCHILL|^PRO$|^RECHTSSTAATLICHE", p_up))     return("schill")
  if (grepl("^STATT", p_up))                              return("statt_partei")
  if (grepl("^GRAUE|^DIE GRAUEN", p_up))                  return("graue")
  if (grepl("^ZENTRUM$", p_up))                            return("zentrum")
  if (grepl("^FREIE SACHSEN", p_up))                       return("freie_sachsen")
  if (grepl("WERTEUNION|^WU$", p_up))                     return("werteunion")
  if (grepl("^TEAM TODENH|TODENH[OÖ]FER|GERECHTIGKEITSPARTEI", p_up)) return("team_todenhofer")
  if (grepl("^HUMANISTEN|^DIE HUMANISTEN", p_up))          return("die_humanisten")
  if (grepl("^VIOLETTEN|^DIE VIOLETTEN", p_up))            return("violetten")
  if (grepl("^VOLKSAB.?STIMMUNG", p_up))                   return("volksabstimmung")
  if (grepl("^LKR$|^LIBERAL.KONSERVATIV", p_up))           return("lkr")
  if (grepl("^PRO DEUTSCHLAND|^PRO NRW|^PRO CHEMNITZ", p_up)) return("pro_deutschland")
  if (grepl("^RENTNER|^RRP", p_up))                        return("rentner")
  if (grepl("^BIG$", p_up))                                return("big")
  if (grepl("^UNABH[AÄ]NGIGE", p_up))                     return("unabhangige")
  if (grepl("^AUFBRUCH", p_up))                            return("aufbruch")
  if (grepl("^BFB$|^B[UÜ]RGER F[UÜ]R", p_up))            return("bfb")
  if (grepl("^BGE$", p_up))                                return("bge")
  if (grepl("^B[UÜ]SO$|B[UÜ]RGERRECHTSBEWEGUNG.SOLIDARIT", p_up)) return("bueso")
  if (grepl("GESUNDHEITS.*FORSCHUNG", p_up))                return("gesundheitsforschung")
  if (grepl("^MERA25", p_up))                              return("mera25")
  if (grepl("^PATRIOTEN", p_up))                            return("patrioten")
  if (grepl("^PBC$", p_up))                                return("pbc")
  if (grepl("PARTEI BIBELTREUER CHRISTEN", p_up))          return("pbc")
  if (grepl("^PDV$|^PARTEI DER VERNUNFT", p_up))           return("partei_der_vernunft")
  if (grepl("^DSU$", p_up))                                return("dsu")
  if (grepl("^AB JETZT", p_up))                             return("ab_jetzt")
  if (grepl("^AD.?DEMOKRATEN", p_up))                        return("ad_demokraten")
  if (grepl("^DIB$|^DEMOKRATIE IN BEWEGUNG", p_up))         return("dib")
  if (grepl("^DM$|^DEUTSCHE MITTE", p_up))                   return("dm")
  if (grepl("^MENSCHLICHE WELT", p_up))                      return("menschliche_welt")
  if (grepl("GARTENPARTEI", p_up))                            return("gartenpartei")
  if (grepl("^NATURGESETZ", p_up))                            return("naturgesetz")
  if (grepl("^DA$|^DEMOKRATIEALTERNATIVE", p_up))              return("da")
  if (grepl("^50.?PLUS", p_up))                                return("50plus")
  if (grepl("^GB.?BHE", p_up))                                 return("gb_bhe")
  if (grepl("^B[UÜ]NDNIS.?DKP.?KPD", p_up))                   return("buendnis_dkp_kpd")
  if (grepl("^OFFEN.*SIVE.*D", p_up))                          return("offensive_d")
  if (grepl("^CHR.?L$", p_up))                                 return("chr_l")
  if (grepl("^PARTEI F[UÜ]R FRANKEN|^(DIE )?FRANKEN$", p_up))     return("franken")
  # "Full name (ABBR)", as the Bayern 1994-2013 Landesamt files print every
  # list ("DIE REPUBLIKANER (REP)", "Die Heimat (HEIMAT)", "Bayernpartei (BP)"):
  # when the full name matches nothing above, map by the bracketed short name if
  # that is a known party. Before October 2026 these fell through to the
  # fallback, so REP and NPD sat in die_republikaner_rep / die_heimat_heimat and
  # far_right was 0 in Bayern 1994-2013.
  abbr <- sub("^.*\\(([^()]+)\\)$", "\\1", p)
  if (abbr != p) {
    mapped <- normalise_party(abbr, fallback = FALSE)
    if (!is.na(mapped)) {
      if (fallback) message(sprintf("  normalise_party: '%s' -> '%s' by its bracketed short name", p, mapped))
      return(mapped)
    }
  }
  if (!fallback) return(NA_character_)
  # Fallback: clean to snake_case (warn about potential collisions)
  cleaned <- tolower(p)
  cleaned <- gsub("[^a-z0-9äöüß]+", "_", cleaned)
  cleaned <- gsub("ä", "ae", cleaned)
  cleaned <- gsub("ö", "oe", cleaned)
  cleaned <- gsub("ü", "ue", cleaned)
  cleaned <- gsub("ß", "ss", cleaned)
  cleaned <- gsub("^_|_$", "", cleaned)
  cleaned <- gsub("_+", "_", cleaned)
  message(sprintf("  normalise_party fallback: '%s' -> '%s' (add explicit mapping to avoid collisions)", p, cleaned))
  return(cleaned)
}

## Helper: standardise a cleaned state data frame --------------------------
## Ensures meta columns exist and coerces types. Party columns are kept as-is.
standardise <- function(df) {
  # Ensure meta columns exist
  for (col in meta_cols) {
    if (!col %in% names(df)) df[[col]] <- NA_real_
  }
  # Identify party columns (everything not in meta_cols, other, cdu_csu)
  all_names <- names(df)
  pcols <- setdiff(all_names, c(meta_cols, "other", "cdu_csu"))

  df <- df |>
    mutate(
      ags = as.character(ags),
      election_year = as.integer(election_year),
      state = as.character(state),
      election_date = as.Date(election_date),
      across(c(eligible_voters, number_voters, valid_votes, invalid_votes),
             ~ as.numeric(.x)),
      across(any_of(c(pcols, "other", "cdu_csu")), ~ as.numeric(.x))
    )

  # Reorder: meta_cols, sorted party cols, other, cdu_csu
  pcols_sorted <- sort(pcols)
  final_order <- c(meta_cols, pcols_sorted)
  if ("other" %in% all_names) final_order <- c(final_order, "other")
  if ("cdu_csu" %in% all_names) final_order <- c(final_order, "cdu_csu")
  df <- df |> select(all_of(final_order))
  return(df)
}

## Collector list: each state section appends its result here
all_states <- list()

###############################################################################
####                         THÜRINGEN (16)                                ####
###############################################################################
## 8 elections: 1990, 1994, 1999, 2004, 2009, 2014, 2019, 2024
## Format: XLSX, one file per year, Satzart "G" = Gemeinde rows
## AGS = "16" + kreisnr(3) + gemeindenr(3)
## Kreisfreie Städte may appear in multiple Wahlkreise → aggregate
## 1990 uses DDR-era Kreis codes (3-digit) → skip for now (needs crosswalk)
##
## Column layout groups (anchored on Landesstimmen header position):
## 1994-2009: eligible=col10, wahler=col11, LS_header=col15
## 2014-2019: eligible=col10, wahler=col14, LS_header=col19
## 2024:      eligible=col13, wahler=col17, LS_header=col22

th_dates <- c(
  "1990" = "1990-10-14", "1994" = "1994-10-16", "1999" = "1999-09-12",
  "2004" = "2004-06-13", "2009" = "2009-08-30", "2014" = "2014-09-14",
  "2019" = "2019-10-27", "2024" = "2024-09-01"
)

th_results <- list()

for (yr in names(th_dates)) {
  cat("Processing Thüringen", yr, "...\n")

  if (yr == "1990") {
    cat("  Skipping 1990 (DDR-era codes, needs crosswalk).\n")
    next
  }

  fpath <- here(raw_path, "Thüringen",
                paste0("Thüringen_", yr, "_Landtag.xlsx"))
  raw <- read_excel(fpath, sheet = 1, col_names = FALSE, col_types = "text")
  cnames <- names(raw)

  ## Helper: extract numeric column by index from a filtered data frame
  get_num <- function(df, col_idx) {
    as.numeric(na_if(df[[cnames[col_idx]]], "-"))
  }

  ## --- Locate Landesstimmen header (anchor point) ---
  ## Row 4 always contains the main section headers.
  ## Find the column where "Landesstimmen" appears.
  r4 <- as.character(raw[4, ])
  ls_header_col <- which(grepl("Landesstimmen", r4))[1]
  # Row 5 has "ungültige" / "gültige" directly under Landesstimmen
  r5 <- as.character(raw[5, ])
  ls_ungueltig_col <- ls_header_col      # "ungültige" under Landesstimmen
  ls_gueltig_col   <- ls_header_col + 1  # "gültige" next to it

  ## --- Locate Wahlberechtigte and Wähler ---
  ## These are always a few columns before the Landesstimmen block.
  ## Search row 5 for "berechtigte" (part of "Wahl-berechtigte insgesamt")
  wb_col <- which(grepl("berechtigte", r5))[1]
  # If not found in row 5, check row 4
  if (is.na(wb_col)) wb_col <- which(grepl("berechtigte", r4))[1]

  ## Wähler: search row 4 for "Wähler"
  wahler_col <- which(r4 == "Wähler")[1]
  # 2014+ have "Wähler" in row 4 at a different position; 1994-2009 have it at col 11
  if (is.na(wahler_col)) {
    # Fall back: Wähler is 1 column after Wahlberechtigte in 1994-2009
    wahler_col <- wb_col + 1
  }

  ## 2014+: Wahlberechtigte "mit Wahlschein" (A2) follows "ohne Wahlschein",
  ## and "Wähler mit Wahlschein" (B1) follows "Wähler". 1994-2009 have neither.
  th_hdr <- function(j) paste(na.omit(as.character(unlist(raw[2:8, j]))), collapse = " ")
  a2_col <- if (grepl("ohne", th_hdr(wb_col + 1)) && grepl("Wahlschein", th_hdr(wb_col + 2))) wb_col + 2 else NA
  b1_col <- if (grepl("Wahlschein", th_hdr(wahler_col + 1))) wahler_col + 1 else NA
  stopifnot(is.na(a2_col) == is.na(b1_col), is.na(a2_col) == (as.integer(yr) < 2014))

  ## --- Locate party name row (row 6 = party_row_idx) ---
  r6 <- as.character(raw[6, ])

  ## --- Filter to Gemeinde-level rows ---
  df <- raw |> filter(.data[[cnames[2]]] == "G")

  ## --- Construct AGS: "16" + kreisnr(3-digit) + gemeindenr(3-digit) ---
  kreisnr  <- as.numeric(df[[cnames[4]]])
  gemeindenr <- as.numeric(df[[cnames[5]]])
  ags_vec <- paste0("16", sprintf("%03d", kreisnr), sprintf("%03d", gemeindenr))

  ## --- Extract admin columns ---
  eligible <- get_num(df, wb_col)
  voters   <- get_num(df, wahler_col)
  valid    <- get_num(df, ls_gueltig_col)
  invalid  <- get_num(df, ls_ungueltig_col)

  ## --- Extract ALL party vote counts (Landesstimmen absolute) ---
  ## Party names in row 6 appear in pairs (WKS, LS) or quads (WKS abs, WKS%, LS abs, LS%).
  ## Second occurrence of each name = Landesstimmen column.
  admin_labels <- c("nr.", "Nr.", "Name", "insgesamt", "Wahlschein",
                    "nach § 23(2) LWO", "Briefwahl-", "Gemeinde/",
                    "bezirk", "Wahlbezirk")
  all_party_names <- unique(r6[!is.na(r6) & !r6 %in% admin_labels])

  party_votes <- list()
  party_col_map <- list()   # std_name → vector of column indices (for K-row extraction)
  for (pname in all_party_names) {
    positions <- which(r6 == pname)
    col_idx <- NA
    if (length(positions) >= 2) {
      ## Default: 2nd occurrence is Landesstimmen.
      ## But verify it's actually LS, not WKS (e.g. Einzelbewerber with 3 WKS cols)
      col_idx <- positions[2]
      sec2 <- r5[col_idx]
      if (!is.na(sec2) && grepl("Wahlkreisstimmen", sec2)) {
        ## 2nd occurrence is WKS — search for a Landesstimmen occurrence
        ls_pos <- positions[!is.na(r5[positions]) & grepl("Landesstimmen", r5[positions])]
        col_idx <- if (length(ls_pos) > 0) ls_pos[1] else NA
      }
    } else if (length(positions) == 1 && positions[1] > ls_gueltig_col) {
      ## Verify column is in Landesstimmen section (not WKS-only, e.g. Einzelbewerber)
      sec <- r5[positions[1]]
      if (!is.na(sec) && grepl("Wahlkreisstimmen", sec)) {
        ## WKS-only column (e.g. Einzelbewerber) — skip
      } else {
        col_idx <- positions[1]
      }
    }
    if (!is.na(col_idx)) {
      std_name <- normalise_party(pname)
      party_col_map[[std_name]] <- c(party_col_map[[std_name]], col_idx)
      # If duplicate normalised name, aggregate
      if (std_name %in% names(party_votes)) {
        existing <- party_votes[[std_name]]
        new_v <- get_num(df, col_idx)
        new_v[is.na(new_v)] <- 0
        existing[is.na(existing)] <- 0
        party_votes[[std_name]] <- existing + new_v
      } else {
        party_votes[[std_name]] <- get_num(df, col_idx)
      }
    }
  }

  ## --- Build result (pre-aggregation, one row per G entry) ---
  wkr_vec <- as.character(df[[cnames[3]]])   # Wahlkreisnr for Briefwahl allocation
  result <- tibble(
    ags = ags_vec,
    wkr = wkr_vec,
    election_year = as.integer(yr),
    state = "16",
    election_date = as.Date(th_dates[yr]),
    eligible_voters = eligible,
    number_voters = voters,
    valid_votes = valid,
    invalid_votes = invalid,
    a2 = if (!is.na(a2_col)) get_num(df, a2_col) else NA_real_,
    b1 = if (!is.na(b1_col)) get_num(df, b1_col) else NA_real_
  )

  # Add ALL party vote counts with _n suffix
  for (std_name in names(party_votes)) {
    result[[paste0(std_name, "_n")]] <- party_votes[[std_name]]
  }

  # Other = valid - sum(all named party counts)
  mapped_sum <- rep(0, nrow(result))
  for (std_name in names(party_votes)) {
    v <- party_votes[[std_name]]
    v[is.na(v)] <- 0
    mapped_sum <- mapped_sum + v
  }
  result$other_n <- pmax(valid - mapped_sum, 0, na.rm = TRUE)

  ## --- Allocate Briefwahl from Wahlkreis (K) to Gemeinde (G) level ---
  ## Some municipalities lack their own Briefwahlbezirk, so G-level data
  ## excludes centrally-counted postal votes.  K (Wahlkreis) rows contain
  ## full totals.  Distribute the residual per Wahlkreis over the Gemeinden
  ## whose postal voters are missing from their own count: weight = Wahlschein
  ## holders not already voting there, max(A2 - B1, 0) -- the Wahlschein weight
  ## of the federal data and the GERDA paper. Until 2026-09 the weight was each
  ## Gemeinde's valid votes, which also handed postal votes to Gemeinden that
  ## count their own and pushed small ones above 100 % turnout. 1994-2009 have
  ## no A2/B1 and keep the valid-vote weight.
  count_cols <- c(paste0(names(party_votes), "_n"), "other_n")
  kdf <- raw |> filter(.data[[cnames[2]]] == "K")
  if (nrow(kdf) > 0) {
    k_wkr <- as.character(kdf[[cnames[3]]])

    ## Extract K-level party counts using same column mapping
    k_party <- list()
    for (std_name in names(party_col_map)) {
      k_vals <- rep(0, nrow(kdf))
      for (cidx in party_col_map[[std_name]]) {
        v <- as.numeric(na_if(kdf[[cnames[cidx]]], "-"))
        v[is.na(v)] <- 0
        k_vals <- k_vals + v
      }
      k_party[[std_name]] <- k_vals
    }
    k_valid   <- as.numeric(na_if(kdf[[cnames[ls_gueltig_col]]], "-"))
    k_invalid <- as.numeric(na_if(kdf[[cnames[ls_ungueltig_col]]], "-"))
    k_voters  <- as.numeric(na_if(kdf[[cnames[wahler_col]]], "-"))

    for (ki in seq_along(k_wkr)) {
      g_idx <- which(result$wkr == k_wkr[ki])
      if (length(g_idx) == 0) next
      g_vv <- sum(result$valid_votes[g_idx], na.rm = TRUE)
      if (g_vv == 0) next
      pw <- pmax(coalesce(result$a2[g_idx], 0) - coalesce(result$b1[g_idx], 0), 0)
      w <- if (!is.na(a2_col) && sum(pw) > 0) pw / sum(pw) else
        coalesce(result$valid_votes[g_idx], 0) / g_vv
      if (!is.na(k_voters[ki]) && k_voters[ki] > sum(result$number_voters[g_idx], na.rm = TRUE))
        postal_alloc_log <- c(postal_alloc_log, paste(yr, result$ags[g_idx][w > 0]))

      ## The source writes "-" for zero, read as NA; NA + share stays NA, so a
      ## receiving Gemeinde's "-" cell lost its share (TH 2024: 6.9 invalid
      ## votes). Receivers count "-" as 0; a Gemeinde with no weight keeps its
      ## NA (the no-data rows below must stay empty).
      add_share <- function(x, r) {
        recv <- w > 0
        x[g_idx[recv]] <- coalesce(x[g_idx[recv]], 0) + r * w[recv]
        x
      }
      ## valid_votes
      vv_r <- k_valid[ki] - g_vv
      if (!is.na(vv_r) && vv_r > 0)
        result$valid_votes <- add_share(result$valid_votes, vv_r)
      ## invalid_votes
      iv_r <- k_invalid[ki] - sum(result$invalid_votes[g_idx], na.rm = TRUE)
      if (!is.na(iv_r) && iv_r > 0)
        result$invalid_votes <- add_share(result$invalid_votes, iv_r)
      ## number_voters
      nv_r <- k_voters[ki] - sum(result$number_voters[g_idx], na.rm = TRUE)
      if (!is.na(nv_r) && nv_r > 0)
        result$number_voters <- add_share(result$number_voters, nv_r)
      ## party counts
      for (std_name in names(k_party)) {
        col_n <- paste0(std_name, "_n")
        p_r <- k_party[[std_name]][ki] - sum(result[[col_n]][g_idx], na.rm = TRUE)
        if (!is.na(p_r) && p_r > 0)
          result[[col_n]] <- add_share(result[[col_n]], p_r)
      }
      ## other_n
      k_mapped <- 0
      for (std_name in names(k_party)) k_mapped <- k_mapped + k_party[[std_name]][ki]
      k_other <- max(k_valid[ki] - k_mapped, 0)
      o_r <- k_other - sum(result$other_n[g_idx], na.rm = TRUE)
      if (!is.na(o_r) && o_r > 0)
        result$other_n <- add_share(result$other_n, o_r)
      pos <- function(x) if (!is.na(x) && x > 0) x else 0
      if (pos(nv_r) > 0 || pos(vv_r) > 0) {
        recv <- w > 0
        log_postal(paste("TH", yr, "Wahlkreis residual"), paste("WK", k_wkr[ki]),
                   result$ags[g_idx][recv], voters_added = pos(nv_r) * w[recv],
                   valid_added = pos(vv_r) * w[recv], pool_voters = pos(nv_r),
                   pool_valid = pos(vv_r), pool_invalid = pos(iv_r),
                   weight = if (!is.na(a2_col) && sum(pw) > 0)
                     "Wahlschein holders not voting at the urn (A2 - B1)" else "valid votes")
      }
    }
  }

  ## --- Gemeinden without any count of their own ---
  ## A few tiny Gemeinden have no Wahlbezirk of their own -- their voters vote in
  ## a neighbour's -- and the source leaves the whole row empty (TH 2024:
  ## Gerstengrund, Scheiditz, Quaschwitz, Solkwitz). sum(na.rm = TRUE) below
  ## would publish that as an electorate of 0, so these rows are set back to NA
  ## and flagged as pooled. Party cells are NOT switched to NA in general: the
  ## source writes "-" for zero, which get_num() reads as NA.
  th_no_data <- result |>
    group_by(ags) |>
    summarise(no_data = all(is.na(eligible_voters) & is.na(number_voters) &
                              is.na(valid_votes)), .groups = "drop") |>
    filter(no_data) |>
    pull(ags)

  ## --- Aggregate duplicate AGS (kreisfreie Städte split across Wahlkreise) ---
  result <- result |>
    select(-wkr, -a2, -b1) |>
    group_by(ags) |>
    summarise(
      election_year = first(election_year),
      state = first(state),
      election_date = first(election_date),
      eligible_voters = sum(eligible_voters, na.rm = TRUE),
      number_voters = sum(number_voters, na.rm = TRUE),
      valid_votes = sum(valid_votes, na.rm = TRUE),
      invalid_votes = sum(invalid_votes, na.rm = TRUE),
      across(all_of(count_cols), ~ sum(.x, na.rm = TRUE)),
      .groups = "drop"
    )
  if (length(th_no_data) > 0) {
    blank <- result$ags %in% th_no_data
    for (cl in c("eligible_voters", "number_voters", "valid_votes", "invalid_votes", count_cols))
      result[[cl]][blank] <- NA_real_
    cat("  TH", yr, ": no counts of their own (counted in a neighbour's Wahlbezirk):",
        paste(th_no_data, collapse = ", "), "\n")
  }
  result$flag_pooled <- as.integer(result$ags %in% th_no_data)

  ## --- Convert counts to shares ---
  result <- result |>
    mutate(turnout = number_voters / eligible_voters)
  for (std_name in c(names(party_votes), "other")) {
    result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
  }
  result$cdu_csu <- result$cdu
  result <- result |> select(-ends_with("_n"))

  ## --- Standardise and validate ---
  result <- standardise(result)
  n_muni <- nrow(result)
  total_eligible <- sum(result$eligible_voters, na.rm = TRUE)
  cat("  TH", yr, ":", n_muni, "municipalities,",
      format(total_eligible, big.mark = ","), "eligible voters\n")

  th_results[[yr]] <- result
}

all_states[["th"]] <- bind_rows(th_results)
cat("Thüringen total:", nrow(all_states[["th"]]), "rows\n\n")


###############################################################################
####          SHARED: allocate pooled (Briefwahl) counts to municipalities  ####
###############################################################################
## Several states count postal votes in Wahlbezirke that belong to no single
## municipality -- they are booked on the Kreis, the Amt, the Samtgemeinde or the
## Land. Those rows carry a SHORTER identifier than an 8-digit AGS, so a filter
## like `grepl("^15\\d{6}$", ags)` silently deletes every postal vote in them.
## That was live in Sachsen-Anhalt (all of 1990-2016, up to 9.2% of all voters)
## and, in a different guise, in Niedersachsen and Brandenburg 2009.
##
## The pipeline's established convention (see the Brandenburg 2014/2019/2024
## blocks) is to distribute such pooled counts over the municipalities they
## belong to and to round. The weight is the number of Wahlschein holders (A2)
## where the caller supplies it in a `pool_weight` column -- the weight the
## federal data and the GERDA paper use, since a postal voter needs a Wahlschein
## -- and eligible voters otherwise (most state sources report no A2).
## eligible_voters itself is NOT increased: a postal voter is already counted in
## the electorate of the municipality they are registered in.
##
## Every municipality that receives votes is logged in `postal_alloc_log`
## (election year from the label, which starts "<ST> <year>"); the published
## flag_postal_allocated is set from that log at the end of the script.
##
##   gem   data.frame of municipality rows: `ags` + the count columns
##   pool  data.frame of pooled rows: `pool_code` + the same count columns
##   cols  count columns to distribute (eligible_voters must NOT be among them)
## A pooled row is matched to every municipality whose AGS starts with its code,
## so "15" reaches the whole state and "15370" one Kreis. Anything that matches
## no municipality is reported and left undistributed rather than dropped
## silently. Where the pooled unit is not an AGS prefix of its members -- a
## Niedersachsen Samtgemeinde has its own code (suffix >= 400) and its member
## Gemeinden do not sit underneath it -- pass `members`, a named list mapping
## pool_code to the member AGS. An element may instead be a numeric vector of
## weights named by AGS, for pools that serve only part of a member (one
## Wahlkreis of a Gemeinde split between two): the weights then replace
## pool_weight and eligible_voters for that pool.
allocate_pooled_counts <- function(gem, pool, cols, label = "", members = NULL,
                                   weight_label = NULL) {
  if (is.null(pool) || nrow(pool) == 0) return(gem)
  stopifnot(!"eligible_voters" %in% cols)
  pool <- pool[!is.na(pool$pool_code) & nzchar(pool$pool_code), , drop = FALSE]
  if (nrow(pool) == 0) return(gem)
  ## Where the caller keys receivers by something other than the AGS (BB 2004:
  ## Gemeinde x Wahlkreis), `log_ags` holds the AGS to flag.
  log_ags <- if ("log_ags" %in% names(gem)) gem$log_ags else gem$ags

  agg <- stats::aggregate(pool[cols], by = list(pool_code = pool$pool_code),
                          FUN = function(x) sum(x, na.rm = TRUE))
  moved <- setNames(rep(0, length(cols)), cols)
  unmatched <- character(0)
  capped_total <- 0L
  for (i in seq_len(nrow(agg))) {
    code <- agg$pool_code[i]
    if (is.null(members)) {
      ## Allocate at the most specific level that actually has members: a
      ## 10-digit VG code falls back to its 8-digit Gemeinde, and a pooled row
      ## booked on a code with no municipalities under it (Sachsen-Anhalt 1994
      ## books one Briefwahl block on "15368", labelled "Sachsen-Anhalt")
      ## falls back to the state.
      idx <- integer(0)
      for (len in seq(nchar(code), 2)) {
        idx <- which(startsWith(gem$ags, substr(code, 1, len)))
        if (length(idx)) break
      }
      member_w <- NULL
    } else if (is.numeric(members[[code]])) {
      idx <- match(names(members[[code]]), gem$ags)
      stopifnot(!anyNA(idx), !anyDuplicated(idx))
      member_w <- unname(members[[code]])
    } else {
      idx <- which(gem$ags %in% members[[code]])
      member_w <- NULL
    }
    if (!length(idx)) { unmatched <- c(unmatched, code); next }
    if (!is.null(member_w) && sum(member_w, na.rm = TRUE) > 0) {
      w <- member_w
      wlab <- if (is.null(weight_label)) "caller's member weights" else weight_label
    } else if ("pool_weight" %in% names(gem) && sum(gem$pool_weight[idx], na.rm = TRUE) > 0) {
      w <- gem$pool_weight[idx]
      wlab <- if (is.null(weight_label)) "Wahlschein holders (A2)" else weight_label
    } else {
      w <- gem$eligible_voters[idx]
      wlab <- "eligible voters"
    }
    w[is.na(w)] <- 0
    if (sum(w) > 0) w <- w / sum(w) else { w <- rep(1 / length(idx), length(idx)); wlab <- "equal" }

    ## A Gemeinde cannot have more voters than eligible voters. Where a
    ## receiver's share of the pool's voters would exceed its room (eligible
    ## voters minus the voters it already has), its weight is cut to that room
    ## and the rest goes to the other members in proportion to their weights
    ## (suggested by Hanno Hilbig, 2026-10; MV Beseritz 2021 had 97 voters for
    ## 95 eligible). All columns use the capped weights, so the pool is still
    ## handed out exactly and the row identities below still hold.
    n_capped <- 0L
    if ("number_voters" %in% cols && all(c("eligible_voters", "number_voters") %in% names(gem))) {
      pv <- agg$number_voters[i]
      room <- gem$eligible_voters[idx] - gem$number_voters[idx]
      if (!is.na(pv) && pv > 0 && !anyNA(room) && sum(pmax(room, 0)) >= pv) {
        room <- pmax(room, 0)
        capped <- rep(FALSE, length(w))
        repeat {
          over <- !capped & pv * w > room + 1e-9
          if (!any(over)) break
          capped <- capped | over
          w[capped] <- room[capped] / pv
          free <- 1 - sum(w[capped])
          if (sum(w[!capped]) <= 0) break
          w[!capped] <- w[!capped] / sum(w[!capped]) * free
        }
        n_capped <- sum(capped)
        capped_total <- capped_total + n_capped
      }
    }

    ## Log only pools that move something: NI 1998/2003 Samtgemeinde rows
    ## equal the sum of their members, and flagging those 650 Gemeinden would
    ## claim an allocation that never happened.
    moves <- any(vapply(cols, function(cl) !is.na(agg[[cl]][i]) && agg[[cl]][i] != 0, logical(1)))
    if (moves)
      postal_alloc_log <<- c(postal_alloc_log,
                             paste(sub("^\\S+ (\\d{4}).*$", "\\1", label), log_ags[idx[w > 0]]))
    adds <- list()
    for (cl in cols) {
      amount <- agg[[cl]][i]
      if (is.na(amount) || amount == 0) next
      ## Largest-remainder rounding: floor every share, then hand the remaining
      ## units to the largest fractional parts, so the pool is distributed
      ## exactly. round(amount * w) per Gemeinde did not add up (BB 2019 lost
      ## 6 voters once its weights became Wahlschein holders).
      exact <- amount * w
      add <- floor(exact)
      rest <- round(amount - sum(add))
      if (rest > 0) {
        top <- order(exact - add, decreasing = TRUE)[seq_len(rest)]
        add[top] <- add[top] + 1
      }
      stopifnot(amount != round(amount) || sum(add) == amount)
      adds[[cl]] <- add
    }
    ## Rounded column by column, a receiver's valid votes drift away from the
    ## sum of its party votes, and its voters from valid + invalid. Where the
    ## pool itself adds up, derive them from the receiver's own shares instead:
    ## valid votes = the sum of its party shares (every column that is not a
    ## voter or vote total, `other_n` included where the caller passes it),
    ## voters = valid + invalid. Each pool is still handed out exactly.
    count_cols <- c("number_voters", "valid_votes", "invalid_votes")
    party_cols <- setdiff(cols, count_cols)
    zero <- numeric(length(idx))
    take <- function(cl) if (is.null(adds[[cl]])) zero else adds[[cl]]
    if ("valid_votes" %in% cols && length(party_cols)) {
      pva <- agg$valid_votes[i]
      if (!is.na(pva) && pva > 0 &&
          abs(pva - sum(unlist(agg[i, party_cols]), na.rm = TRUE)) < 1e-6)
        adds$valid_votes <- Reduce(`+`, lapply(party_cols, take), zero)
    }
    ## (A caller that passes no invalid votes, as Niedersachsen, has pools
    ## whose voters equal their valid votes; the same rule applies.)
    if (all(c("number_voters", "valid_votes") %in% cols)) {
      pv <- agg$number_voters[i]
      pinv <- if ("invalid_votes" %in% cols) agg$invalid_votes[i] else 0
      if (!is.na(pv) && pv > 0 &&
          abs(pv - sum(agg$valid_votes[i], pinv, na.rm = TRUE)) < 1e-6)
        adds$number_voters <- take("valid_votes") + take("invalid_votes")
    }
    for (cl in names(adds)) {
      ## A receiver's NA in a party column (the source's "-", no vote of its
      ## own) counts as 0 here: NA + share dropped that share of the pool (MV
      ## 2006-2021, NI). An NA voter or vote total is a data error, so stop.
      cur <- gem[[cl]][idx]
      miss <- is.na(cur) & adds[[cl]] > 0
      if (any(miss) && cl %in% count_cols)
        stop(sprintf("%s: pooled %s would go to receiver(s) with %s NA: %s",
                     label, cl, cl, paste(gem$ags[idx][miss], collapse = ", ")))
      cur[miss] <- 0
      gem[[cl]][idx] <- cur + adds[[cl]]
      moved[cl] <- moved[cl] + sum(adds[[cl]])
    }
    if (moves) {
      recv <- w > 0
      getamt <- function(cl) if (cl %in% cols) agg[[cl]][i] else NA_real_
      ## Without a voter column (BB 2004: voters = valid + invalid afterwards)
      ## the voters received are the valid plus invalid votes received.
      vadd <- if ("number_voters" %in% cols) take("number_voters") else
        if (all(c("valid_votes", "invalid_votes") %in% cols))
          take("valid_votes") + take("invalid_votes") else rep(NA_real_, length(idx))
      pvot <- if ("number_voters" %in% cols) agg$number_voters[i] else
        sum(getamt("valid_votes"), getamt("invalid_votes"))
      log_postal(label, code, log_ags[idx[recv]], voters_added = vadd[recv],
                 valid_added = if ("valid_votes" %in% cols) take("valid_votes")[recv] else NA_real_,
                 pool_voters = pvot, pool_valid = getamt("valid_votes"),
                 pool_invalid = getamt("invalid_votes"), weight = wlab, n_capped = n_capped)
    }
  }
  if (length(unmatched)) {
    warning(sprintf("%s: %d pooled code(s) matched no municipality and were NOT distributed: %s",
                    label, length(unmatched), paste(unique(unmatched), collapse = ", ")),
            call. = FALSE)
  }
  cat(sprintf("  %s: distributed %d pooled row(s) over %d group(s) -- voters %+0.f, valid %+0.f%s\n",
              label, nrow(pool), nrow(agg),
              if ("number_voters" %in% cols) moved[["number_voters"]] else NA_real_,
              if ("valid_votes" %in% cols) moved[["valid_votes"]] else NA_real_,
              if (capped_total) sprintf(", %d receiver(s) capped at their electorate", capped_total) else ""))
  gem
}

###############################################################################
####                      SACHSEN-ANHALT (15)                              ####
###############################################################################
## 8 elections: 1990, 1994, 1998, 2002, 2006, 2011, 2016, 2021
## Three format variants:
##   1990-2006: Wahlbezirk-level, AGS in col3, eligible=col8, voters=col9.
##              Two vote sections: Personenstimmen + Parteienstimmen.
##              Use Parteienstimmen (proportional vote). Col7 = Wahllokalart.
##              "Gültige Parteienstimmen" column anchors the party block.
##   2011-2016: Wahlbezirk-level with Verbandsgemeinde hierarchy.
##              AGS in col3, eligible=col12, voters=col13.
##              Two vote sections: Erststimmen + Zweitstimmen.
##              Use Zweitstimmen. Col11 = Wahllokalart.
##   2021:      Gemeinde-level (sheet "Gemeinden"), skip 7 header rows.
##              AGS in col1, eligible=col4, voters=col8.
##              Filter "Insgesamt" rows with 8-digit AGS. Zweitstimmen at cols 30+.
##   2026:      Gemeinde-level CSV (endgültiges Ergebnis, Stand 22.09.2026),
##              three rows per Gemeinde keyed by Wahllokal -- keep the total.
## All years: aggregate Wahlbezirk → Gemeinde by AGS (sum counts).

st_dates <- c(
  "1990" = "1990-10-14", "1994" = "1994-06-26", "1998" = "1998-04-26",
  "2002" = "2002-04-21", "2006" = "2006-03-26", "2011" = "2011-03-20",
  "2016" = "2016-03-13", "2021" = "2021-06-06", "2026" = "2026-09-06"
)

st_results <- list()

for (yr in names(st_dates)) {
  cat("Processing Sachsen-Anhalt", yr, "...\n")

  fpath <- here(raw_path, "Sachsen-Anhalt",
                paste0("Sachsen-Anhalt_", yr, "_Landtagswahl.xlsx"))

  if (yr == "2026") {
    ## ---- 2026: Gemeinde-level CSV ----
    ## Source: Ergebnisse_Gemeinden_LT_2026.csv, wahlergebnisse.sachsen-anhalt.de
    ## (Datensatzbeschreibung saved next to it). UTF-8, ";", one row per
    ## Gemeinde x Wahllokal: U = Urnenwahl, B = Briefwahl, "" = total. Only the
    ## total rows are kept -- summing all three double-counts. U + B == total for
    ## every cell, and the 218 totals sum exactly to the Land row of the
    ## Land/Kreis/Wahlkreis file. Postal votes are counted in each Gemeinde (all
    ## 511 Briefwahlbezirke of the Wahlbezirk file carry an 8-digit AGS), so
    ## nothing is pooled above Gemeinde level. Columns are addressed by header
    ## code, not by position: A = Wahlberechtigte, B = Wähler, E/F = ungültige/
    ## gültige Zweitstimmen, Fnn.<Kurzbezeichnung> = Zweitstimmen per party.
    raw26 <- fread(here(raw_path, "Sachsen-Anhalt",
                        "Sachsen-Anhalt_2026_Landtagswahl_Gemeinden.csv"),
                   sep = ";", encoding = "UTF-8", colClasses = "character",
                   na.strings = NULL)
    hdr26 <- names(raw26)
    col26 <- function(code) {
      idx <- which(sub("\\..*$", "", hdr26) == code)
      stopifnot(length(idx) == 1)
      hdr26[idx]
    }
    df <- raw26[raw26[[3]] == "GEM" & raw26[[6]] == ""]
    stopifnot(hdr26[3] == "Satzart", hdr26[6] == "Wahllokal",
              all(df[[1]] == "E"),                       # endgültiges Ergebnis
              nrow(df) == uniqueN(df[[4]]), all(grepl("^15\\d{6}$", df[[4]])))
    safe_num <- function(x) as.numeric(na_if(trimws(x), ""))

    party_hdr <- grep("^F[0-9]{2}\\.", hdr26, value = TRUE)
    party_votes <- list()
    for (h in party_hdr) {
      std_name <- normalise_party(sub("^F[0-9]{2}\\.", "", h))
      v <- safe_num(df[[h]])
      if (std_name %in% names(party_votes)) {
        existing <- party_votes[[std_name]]
        existing[is.na(existing)] <- 0
        v[is.na(v)] <- 0
        party_votes[[std_name]] <- existing + v
      } else {
        party_votes[[std_name]] <- v
      }
    }

    result <- tibble(
      ags            = as.character(df[[4]]),
      election_year  = as.integer(2026),
      state          = "15",
      election_date  = as.Date(st_dates["2026"]),
      eligible_voters = safe_num(df[[col26("A")]]),
      number_voters  = safe_num(df[[col26("B")]]),
      invalid_votes  = safe_num(df[[col26("E")]]),
      valid_votes    = safe_num(df[[col26("F")]])
    )
    stopifnot(all(result$valid_votes + result$invalid_votes == result$number_voters))

    for (std_name in names(party_votes)) {
      result[[paste0(std_name, "_n")]] <- party_votes[[std_name]]
    }

    ## Other = valid - sum(all named party counts); every list is named, so 0
    mapped_sum <- rep(0, nrow(result))
    for (std_name in names(party_votes)) {
      v <- party_votes[[std_name]]; v[is.na(v)] <- 0
      mapped_sum <- mapped_sum + v
    }
    stopifnot(all(mapped_sum == result$valid_votes))
    ## Reconcile with the Land row of the Land/Kreis/Wahlkreis file, so a re-issued
    ## file whose total rows are keyed differently cannot pass as zero Gemeinden
    st26_land <- fread(here("data", "state_elections", "raw", "Landtagswahlen_Wahlkreis",
                            "Sachsen-Anhalt", "ST_2026_Landtagswahl_Wahlkreis.csv"),
                       sep = ";", encoding = "UTF-8", colClasses = "character",
                       na.strings = NULL)
    st26_land <- st26_land[st26_land[[3]] == "LAN" & st26_land[[6]] == ""]
    stopifnot(nrow(result) == 218, nrow(st26_land) == 1,
              sum(result$eligible_voters) == safe_num(st26_land[[col26("A")]]),
              sum(result$number_voters) == safe_num(st26_land[[col26("B")]]),
              sum(result$valid_votes) == safe_num(st26_land[[col26("F")]]))
    result$other_n <- pmax(result$valid_votes - mapped_sum, 0, na.rm = TRUE)

    ## Convert counts to shares
    result <- result |> mutate(turnout = number_voters / eligible_voters)
    for (std_name in c(names(party_votes), "other")) {
      result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-ends_with("_n"))

  } else if (yr == "2021") {
    ## ---- 2021: Gemeinde-level, sheet "Gemeinden" ----
    ## Read with headers to get party names from row 5
    raw_full <- read_excel(fpath, sheet = "Gemeinden", col_names = FALSE,
                           col_types = "text", skip = 0)
    r5 <- as.character(raw_full[5, ])

    raw <- raw_full[8:nrow(raw_full), ]
    cnames <- names(raw)

    ## Filter to "Insgesamt" rows with 8-digit AGS
    df <- raw |> filter(.data[[cnames[3]]] == "Insgesamt",
                        nchar(.data[[cnames[1]]]) == 8)

    ## Helper: safe numeric conversion
    safe_num <- function(x) as.numeric(na_if(na_if(x, "-"), "x"))

    ## Zweitstimmen block: cols 31 (Gültige) through end
    ## Party columns start at 32
    zs_valid_col <- 31
    party_start <- 32
    party_end <- length(r5)

    ## Extract ALL party vote counts from Zweitstimmen block
    ## Map raw header names to standardised names
    ## ST 2021 headers: CDU, AfD, DIE LINKE, SPD, GRÜNE, FDP, FREIE (WÄHLER),
    ## NPD, Tier- (schutzpartei), Tier- (schutzallianz), LKR, Die PARTEI,
    ## Garten- (partei), FBM, TIERSCHUTZ (hier!), dieBasis, Klimaliste, ÖDP,
    ## Die Humanisten, Gesundheits- (forschung), PIRATEN, WiR2020
    st_2021_name_map <- c(
      "32" = "CDU", "33" = "AfD", "34" = "DIE LINKE", "35" = "SPD",
      "36" = "GRÜNE", "37" = "FDP", "38" = "FREIE WÄHLER", "39" = "NPD",
      "40" = "Tierschutzpartei", "41" = "Tierschutzallianz",
      "42" = "LKR", "43" = "Die PARTEI", "44" = "Gartenpartei",
      "45" = "FBM", "46" = "TIERSCHUTZ hier!", "47" = "dieBasis",
      "48" = "Klimaliste", "49" = "ÖDP", "50" = "Die Humanisten",
      "51" = "Gesundheitsforschung", "52" = "PIRATEN", "53" = "WiR2020"
    )

    party_votes <- list()
    for (ci_str in names(st_2021_name_map)) {
      ci <- as.integer(ci_str)
      raw_name <- st_2021_name_map[ci_str]
      std_name <- normalise_party(raw_name)
      v <- safe_num(df[[cnames[ci]]])
      if (std_name %in% names(party_votes)) {
        existing <- party_votes[[std_name]]
        existing[is.na(existing)] <- 0
        v[is.na(v)] <- 0
        party_votes[[std_name]] <- existing + v
      } else {
        party_votes[[std_name]] <- v
      }
    }

    result <- tibble(
      ags            = as.character(df[[cnames[1]]]),
      election_year  = as.integer(2021),
      state          = "15",
      election_date  = as.Date(st_dates["2021"]),
      eligible_voters = safe_num(df[[cnames[4]]]),
      number_voters  = safe_num(df[[cnames[8]]]),
      invalid_votes  = safe_num(df[[cnames[30]]]),
      valid_votes    = safe_num(df[[cnames[31]]])
    )

    for (std_name in names(party_votes)) {
      result[[paste0(std_name, "_n")]] <- party_votes[[std_name]]
    }

    ## Other = valid - sum(all named party counts)
    mapped_sum <- rep(0, nrow(result))
    for (std_name in names(party_votes)) {
      v <- party_votes[[std_name]]; v[is.na(v)] <- 0
      mapped_sum <- mapped_sum + v
    }
    result$other_n <- pmax(result$valid_votes - mapped_sum, 0, na.rm = TRUE)

    ## Convert counts to shares
    result <- result |> mutate(turnout = number_voters / eligible_voters)
    for (std_name in c(names(party_votes), "other")) {
      result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-ends_with("_n"))

  } else {
    ## ---- 1990-2016: Wahlbezirk-level, single sheet ----
    raw <- read_excel(fpath, sheet = 1, col_names = FALSE, col_types = "text")
    raw <- gerda_fix_st_2011_burg(raw, yr)
    cnames <- names(raw)
    ## 2011 writes the code of Brücken-Hackpfüffel's postal district as
    ## "15087101\r\n": untrimmed it is neither a Gemeinde nor a pooled code, and
    ## its 34 voters were dropped until October 2026.
    raw[[cnames[3]]] <- trimws(raw[[cnames[3]]])

    ## Helper: safe numeric
    get_num <- function(df, col_idx) {
      as.numeric(na_if(na_if(df[[cnames[col_idx]]], "-"), "x"))
    }

    ## Read header row (row 4 contains all column headers)
    r4 <- as.character(raw[4, ])

    ## --- Determine format variant and column positions ---
    if (yr %in% c("2011", "2016")) {
      ## 2011-2016: VG columns shift everything right
      ags_col     <- 3
      eligible_col <- 12
      voters_col  <- 13
      lokal_col   <- 11

      ## Find Zweitstimmen block: "Ungültige Zweit-stimmen" column
      zs_invalid_col <- which(grepl("Zweit.*stimmen", r4) & grepl("ng.ltig", r4))[1]
      zs_valid_col   <- zs_invalid_col + 1

      ## Party columns start right after gültige Zweitstimmen
      party_start <- zs_valid_col + 1
      ## Find last party col: it's either last col or cols before "Gemeinde" at end
      gemeinde_end <- which(r4 == "Gemeinde")
      gemeinde_end <- gemeinde_end[gemeinde_end > zs_valid_col]
      if (length(gemeinde_end) > 0) {
        party_end <- gemeinde_end[1] - 1
      } else {
        party_end <- length(r4)
      }

    } else {
      ## 1990-2006: simpler layout
      ags_col     <- 3
      eligible_col <- 8
      voters_col  <- 9
      lokal_col   <- 7

      ## Find Parteienstimmen block via "Partei(en)" keyword in header
      ## "Ungültige Parteien-stimmen" = invalid party votes column
      ## "Gültige Parteien-stimmen" = valid party votes column
      zs_invalid_col <- which(grepl("Parteien|Partei", r4) &
                                grepl("ng.ltig", r4))[1]
      zs_valid_col   <- which(grepl("Parteien|Partei", r4) &
                                grepl("[Gg].ltig", r4) &
                                !grepl("ng.ltig", r4))[1]

      party_start <- zs_valid_col + 1
      ## Find "Gemeinde" column at end
      gemeinde_end <- which(r4 == "Gemeinde")
      gemeinde_end <- gemeinde_end[gemeinde_end > zs_valid_col]
      if (length(gemeinde_end) > 0) {
        party_end <- gemeinde_end[1] - 1
      } else {
        party_end <- length(r4)
      }
    }

    ## --- Filter to data rows (skip header rows 1-6) ---
    df_all <- raw[7:nrow(raw), ]
    all_codes <- as.character(df_all[[cnames[ags_col]]])
    is_gem <- grepl("^15\\d{6}$", all_codes)
    ## Pooled postal Wahlbezirke are booked on the Kreis (5-digit) or the Land
    ## ("15"), never on an 8-digit AGS. They used to be dropped here together
    ## with the blank/total rows, which deleted every pooled postal vote in the
    ## state (1990: 58,762 voters; 2016: 20,335). Keep them and distribute them
    ## below.
    is_pool <- !is_gem & !is.na(all_codes) & grepl("^15[0-9]*$", all_codes) &
      nchar(all_codes) != 8
    df <- df_all[is_gem, , drop = FALSE]
    df_pool <- df_all[is_pool, , drop = FALSE]

    ## --- Extract columns ---
    ags_vec  <- as.character(df[[cnames[ags_col]]])
    eligible <- get_num(df, eligible_col)
    voters   <- get_num(df, voters_col)
    valid    <- get_num(df, zs_valid_col)
    invalid  <- get_num(df, zs_invalid_col)

    ## --- Extract ALL party vote counts from party block ---
    party_votes <- list()
    for (ci in party_start:party_end) {
      raw_name <- r4[ci]
      if (is.na(raw_name) || raw_name == "") next
      ## Clean word-wrap hyphens from Excel column width
      raw_name <- gsub("-\n", "", raw_name)
      raw_name <- gsub("\r\n", "", raw_name)
      raw_name <- trimws(raw_name)
      if (raw_name == "" || grepl("^(Gemeinde|zusammen|insgesamt)$", raw_name,
                                  ignore.case = TRUE)) next
      std_name <- normalise_party(raw_name)
      v <- get_num(df, ci)
      if (std_name %in% names(party_votes)) {
        existing <- party_votes[[std_name]]
        existing[is.na(existing)] <- 0
        v[is.na(v)] <- 0
        party_votes[[std_name]] <- existing + v
      } else {
        party_votes[[std_name]] <- v
      }
    }

    ## --- Build result ---
    result <- tibble(
      ags = ags_vec,
      election_year = as.integer(yr),
      state = "15",
      election_date = as.Date(st_dates[yr]),
      eligible_voters = eligible,
      number_voters = voters,
      valid_votes = valid,
      invalid_votes = invalid
    )

    ## Add ALL party vote counts
    for (std_name in names(party_votes)) {
      result[[paste0(std_name, "_n")]] <- party_votes[[std_name]]
    }

    ## Other = valid - sum(all named party counts)
    mapped_sum <- rep(0, nrow(result))
    for (std_name in names(party_votes)) {
      v <- party_votes[[std_name]]; v[is.na(v)] <- 0
      mapped_sum <- mapped_sum + v
    }
    result$other_n <- pmax(valid - mapped_sum, 0, na.rm = TRUE)

    ## --- Aggregate Wahlbezirk → Gemeinde (sum all counts by AGS) ---
    count_cols <- c(paste0(names(party_votes), "_n"), "other_n")
    result <- result |>
      group_by(ags) |>
      summarise(
        election_year   = first(election_year),
        state           = first(state),
        election_date   = first(election_date),
        eligible_voters = sum(eligible_voters, na.rm = TRUE),
        number_voters   = sum(number_voters, na.rm = TRUE),
        valid_votes     = sum(valid_votes, na.rm = TRUE),
        invalid_votes   = sum(invalid_votes, na.rm = TRUE),
        across(all_of(count_cols), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    ## --- Distribute pooled (Kreis-/Land-level) Briefwahl over the Gemeinden ---
    if (nrow(df_pool) > 0) {
      pool <- tibble(pool_code = as.character(df_pool[[cnames[ags_col]]]),
                     number_voters = get_num(df_pool, voters_col),
                     valid_votes   = get_num(df_pool, zs_valid_col),
                     invalid_votes = get_num(df_pool, zs_invalid_col))
      for (ci in party_start:party_end) {
        raw_name <- r4[ci]
        if (is.na(raw_name) || raw_name == "") next
        raw_name <- trimws(gsub("\r\n", "", gsub("-\n", "", raw_name)))
        if (raw_name == "" || grepl("^(Gemeinde|zusammen|insgesamt)$", raw_name,
                                    ignore.case = TRUE)) next
        std_name <- normalise_party(raw_name)
        v <- get_num(df_pool, ci); v[is.na(v)] <- 0
        cn <- paste0(std_name, "_n")
        pool[[cn]] <- if (cn %in% names(pool)) pool[[cn]] + v else v
      }
      pmapped <- rowSums(as.data.frame(pool[intersect(names(pool), count_cols)]), na.rm = TRUE)
      pool$other_n <- pmax(pool$valid_votes - pmapped, 0, na.rm = TRUE)
      alloc_cols <- c("number_voters", "valid_votes", "invalid_votes",
                      intersect(count_cols, names(pool)))
      ## Every pooled row carries its Landtagswahlkreis (column 1), as does every
      ## Gemeinde row, and a Briefwahlbezirk counts the ballots of one Wahlkreis.
      ## So a pool goes to Gemeinde parts of its Wahlkreis only, each weighted by
      ## its electorate there; a Gemeinde split between Wahlkreise takes part in
      ## the pools of each. Some pools serve only part of a Gemeinde (OT Allrode
      ## of Thale, three Wahlbezirke of Jessen, Sandersdorf-Brehna split between
      ## two pools, Petersberg's OT Brachstedt in the Landsberg pools).
      ## 2006, 2011 and 2016 label each pooled district with the Gemeinden or the
      ## Verwaltungs- or Verbandsgemeinde it serves ("Ballenstedt, Ditfurt,
      ## Hedersleben, Selke-Aue"); metadata/st_postal_pool_members.csv pins those
      ## members. 2006 takes the VG members from the Gemeindeverzeichnis of
      ## 31.12.2005, whose Gemeindeverband key the pool's Wahlbezirk number starts
      ## with (Storkau (Elbe) moved to VG Tangermünde on 12.01.2006, before the
      ## election), without the Gemeinden that count their own postal votes
      ## (review/st_postal_pools_2026-10-19/st_postal_pool_members_build_2006.R).
      ## VG Laucha-Schwarzeiche (Delitz am Berge, Schafstädt), which no label
      ## names, is pinned to the Bad Lauchstädt pool: that pool holds 135 voters
      ## more than its own Gemeinden's 2005 Wahlschein holders predict, about what
      ## the two predict (83), and the other pools of Wahlkreis 41 show no excess.
      ## 1990-2002 book the pools on the Kreis, or on the Land where the source
      ## could not assign them to one Kreis: a pool goes to its Kreis's part of
      ## the Wahlkreis, and to the whole Wahlkreis where it is booked on the Land
      ## (1990, 1994), on a code with no Gemeinde there (1994 "15368" in Wahlkreis
      ## 49) or where a Kreis of the Wahlkreis has no pool of its own (1990
      ## Wahlkreis 2: the one Stendal pool, 3.5 % of the Wahlkreis's voters, also
      ## serves its Osterburg part, which would otherwise get no postal votes).
      ## Until October 2026 every pool went to every Gemeinde of its Kreis, the
      ## Land pools of 1990 and 1994 to every Gemeinde of the state: Quedlinburg,
      ## which counts its own postal votes, received part of Ballenstedt's (2011),
      ## and 26 of the 29 Gemeinden counting their own in 2006 got 8,947 pooled
      ## voters.
      lwk_ev <- tapply(eligible, paste(ags_vec, trimws(df[[cnames[1]]])),
                       sum, na.rm = TRUE)
      if (yr %in% c("2006", "2011", "2016")) {
        st_clean <- function(x) trimws(gsub("\\s+", " ", x))
        lab_cols <- if (yr == "2006") c(6, 4) else c(9, 10)   # Wahlbezirk, label
        st_pins <- fread(here("data", "state_elections", "metadata",
                              "st_postal_pool_members.csv"),
                         colClasses = "character", encoding = "UTF-8")
        st_pins <- st_pins[st_pins$election_year == yr, ]
        pin_key <- paste(st_pins$pool_code, st_pins$wahlbezirk, st_pins$pool_label,
                         sep = " | ")
        pool$pool_code <- paste(pool$pool_code, st_clean(df_pool[[cnames[lab_cols[1]]]]),
                                st_clean(df_pool[[cnames[lab_cols[2]]]]), sep = " | ")
        stopifnot(!anyDuplicated(pin_key), setequal(pool$pool_code, pin_key))
        ## The pins also record each pool's voters and Wahlkreis as printed (2006
        ## prints some pools in several rows): a re-issued source with other
        ## figures stops here.
        o <- match(pool$pool_code, pin_key)
        pool_v <- tapply(pool$number_voters, pool$pool_code, sum)
        stopifnot(identical(trimws(df_pool[[cnames[1]]]), st_pins$landtagswahlkreis[o]),
                  all(pool_v[pin_key] == as.numeric(st_pins$pool_voters)))
        st_members <- lapply(seq_len(nrow(st_pins)), function(k) {
          m <- strsplit(st_pins$member_ags[k], ";")[[1]]
          w <- as.numeric(lwk_ev[paste(m, st_pins$landtagswahlkreis[k])])
          stopifnot(!anyNA(w), all(w > 0))
          setNames(w, m)
        })
        ## `shared_ags` (2006, 12 Gemeinde parts): no pool of the Wahlkreis names
        ## them (their VG's pool sits in another Wahlkreis, or it has none), so
        ## their postal ballots are in one of the pools of their Wahlkreis and
        ## Kreis, which list them all. Each such part's electorate is split over
        ## those pools in proportion to the electorate the pools name, so it
        ## receives their average rate rather than their sum. Pools that print
        ## the same members in several rows (Stadt Sangerhausen) count once.
        named_ev <- vapply(st_members, sum, numeric(1))
        member_set <- vapply(st_members, function(m) paste(sort(names(m)), collapse = ";"), "")
        shared <- lapply(st_pins$shared_ags, function(s)
          if (is.na(s) || !nzchar(s)) character(0) else strsplit(s, ";")[[1]])
        for (k in which(lengths(shared) > 0)) {
          lwk_k <- st_pins$landtagswahlkreis[k]
          w <- vapply(shared[[k]], function(a) {
            ks <- which(st_pins$landtagswahlkreis == lwk_k &
                          vapply(shared, function(z) a %in% z, logical(1)))
            ks <- ks[!duplicated(member_set[ks])]
            as.numeric(lwk_ev[paste(a, lwk_k)]) * named_ev[k] / sum(named_ev[ks])
          }, numeric(1))
          stopifnot(!anyNA(w), all(w > 0), !any(shared[[k]] %in% names(st_members[[k]])))
          st_members[[k]] <- c(st_members[[k]], setNames(w, shared[[k]]))
        }
        names(st_members) <- pin_key
        stopifnot(all(unlist(lapply(st_members, names)) %in% result$ags))
      } else {
        ## No Gemeinde counts its own postal votes in 1990-2002; if a re-issued
        ## file had one, it must not receive pooled votes as well.
        stopifnot(all(df[[cnames[lokal_col]]] == "Urne"))
        pool_lwk <- trimws(df_pool[[cnames[1]]])
        pool_kreis <- pool$pool_code
        pool$pool_code <- paste0(pool_kreis, " | WK ", pool_lwk)
        part_ags <- sub(" .*$", "", names(lwk_ev))
        part_lwk <- sub("^\\S+ ", "", names(lwk_ev))
        st_members <- lapply(unique(pool$pool_code), function(key) {
          code <- sub(" .*$", "", key)
          wk <- sub("^.* WK ", "", key)
          in_wk <- part_lwk == wk
          in_kreis <- in_wk & startsWith(part_ags, code)
          take <- if (nchar(code) == 5 && any(in_kreis) &&
                      all(substr(part_ags[in_wk], 1, 5) %in% pool_kreis[pool_lwk == wk]))
            in_kreis else in_wk
          stopifnot(any(take), all(lwk_ev[take] > 0))
          setNames(as.numeric(lwk_ev[take]), part_ags[take])
        })
        names(st_members) <- unique(pool$pool_code)
      }
      result <- as.data.frame(result)
      result <- allocate_pooled_counts(result, as.data.frame(pool), alloc_cols,
                                       label = paste("ST", yr, "Briefwahl"),
                                       members = st_members,
                                       weight_label = "eligible voters in the pool's Landtagswahlkreis")
      result <- tibble::as_tibble(result)
    }

    ## --- Convert counts to shares ---
    result <- result |> mutate(turnout = number_voters / eligible_voters)
    for (std_name in c(names(party_votes), "other")) {
      result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-ends_with("_n"))
  }

  ## --- Standardise and validate ---
  result <- standardise(result)
  n_muni <- nrow(result)
  total_eligible <- sum(result$eligible_voters, na.rm = TRUE)
  cat("  ST", yr, ":", n_muni, "municipalities,",
      format(total_eligible, big.mark = ","), "eligible voters\n")

  st_results[[yr]] <- result
}

all_states[["st"]] <- bind_rows(st_results)
cat("Sachsen-Anhalt total:", nrow(all_states[["st"]]), "rows\n\n")


###############################################################################
####                          SACHSEN (14)                                  ####
###############################################################################
## 8 elections: 1990, 1994, 1999, 2004, 2009, 2014, 2019, 2024
## Four format variants:
##   1990-1994: Separate Listenstimmen files. Col1 has LW-codes.
##              Filter to LW##-14XXXXXXX rows (8-digit AGS in the code).
##              Col3=eligible, col4=voters, col5=invalid, col6=valid, col7+=parties.
##              Party names in row 5. Headers in rows 4-7, data starts row 8+.
##   1999-2009: Combined Direkt+Listenstimmen files. Same column layout.
##              Find "Listenstimmen" marker row, extract municipality data below it.
##   2014:      Sheet "LW14_Ergebnisse_GE_TG". Named headers in row 1.
##              Col4=Ebene (GE/TG), col5=AGS. _2 suffix = Listenstimmen.
##              Filter to Ebene=="GE", or aggregate TG→GE by 8-digit AGS.
##   2019-2024: Sheet "LW##_endgErgebnisse_GE&TG". Named headers in row 1.
##              Col5=Ebene (GE/TG), col6=AGS. _2 suffix = Listenstimmen.
## All years: aggregate split municipalities by 8-digit AGS.

sn_dates <- c(
  "1990" = "1990-10-14", "1994" = "1994-09-11", "1999" = "1999-09-19",
  "2004" = "2004-09-19", "2009" = "2009-08-30", "2014" = "2014-08-31",
  "2019" = "2019-09-01", "2024" = "2024-09-01"
)

sn_results <- list()

## --- Briefwahl pools (2019, 2024) --------------------------------------------
## Many small Gemeinden hand their postal vote to a neighbour. The source says
## so per Gemeinde ("genaue Briefwahlzuordung"): the member reads "Briefwahl der
## Gemeinde wurde von <lead> durchgeführt.", the lead "Gemeinde führte Briefwahl
## ebenfalls für <A>, <B> und <C> durch.", and the lead's row holds the pool's
## entire postal vote ("darunter Briefwähler") -- Schönfeld 2024: 1,878 voters
## for 1,428 electors (131 %) while Lampertswalde and Thiendorf showed urn
## votes only. Returns member/lead AGS pairs; stops on any note it cannot place.
sn_postal_pools <- function(ge) {
  mem <- grepl("^Briefwahl der Gemeinde wurde von .+ durchgef\u00fchrt\\.?$", ge$note)
  lead_name <- sub("^Briefwahl der Gemeinde wurde von (.+) durchgef\u00fchrt\\.?$", "\\1", ge$note[mem])
  lead <- mapply(function(n, a) {
    hit <- ge$ags[ge$name == n & substr(ge$ags, 1, 5) == substr(a, 1, 5)]
    if (length(hit) != 1) stop("SN Briefwahl pool: lead '", n, "' of ", a, " matches ", length(hit), " Gemeinden")
    hit
  }, lead_name, ge$ags[mem], USE.NAMES = FALSE)
  pools <- data.frame(member = ge$ags[mem], lead = lead)
  ## Cross-check against the leads' own notes: every lead says it served others,
  ## names each of its members, and no Gemeinde is both lead and member.
  lead_note <- ge$note[match(pools$lead, ge$ags)]
  named <- mapply(function(m, n) grepl(sub(",.*$", "", m), n, fixed = TRUE),
                  ge$name[match(pools$member, ge$ags)], lead_note)
  stopifnot(all(grepl("^Gemeinde f\u00fchrte Briefwahl ebenfalls f\u00fcr ", lead_note)), all(named),
            !any(pools$lead %in% pools$member),
            setequal(unique(pools$lead), ge$ags[grepl("^Gemeinde f\u00fchrte Briefwahl ebenfalls", ge$note)]))
  pools
}

## Moves the pool's postal votes out of the lead and splits them over lead and
## members by Wahlschein holders (A2), the weight of the federal data and the
## GERDA paper. The postal voters P are known (the lead's "darunter
## Briefwähler"); their valid/invalid and party votes are not reported apart
## from the lead's urn votes, so they are taken as the share P / voters of the
## lead's counts -- i.e. postal voters are assumed to vote like the lead's
## voters as a whole. Counts are left unrounded, so every pool's totals are
## conserved exactly.
sn_reallocate_postal_pools <- function(result, pools, yr, cols) {
  for (L in unique(pools$lead)) {
    idx <- match(c(L, pools$member[pools$lead == L]), result$ags)
    stopifnot(!anyNA(idx))
    li <- idx[1]
    P <- result$briefw[li]
    stopifnot(!is.na(P), P > 0, P <= result$number_voters[li])
    w <- coalesce(result$a2[idx], 0)
    stopifnot(sum(w) > 0)
    w <- w / sum(w)
    f <- P / result$number_voters[li]
    moved_by <- list()
    for (cl in cols) {
      moved <- if (cl == "number_voters") P else result[[cl]][li] * f
      moved_by[[cl]] <- moved
      result[[cl]][li] <- result[[cl]][li] - moved
      result[[cl]][idx] <- result[[cl]][idx] + moved * w
    }
    postal_alloc_log <<- c(postal_alloc_log, paste(yr, result$ags[idx]))
    mv_of <- function(cl) if (is.null(moved_by[[cl]])) NA_real_ else moved_by[[cl]]
    log_postal(paste("SN", yr, "lead-Gemeinde Briefwahl"), L, result$ags[idx],
               voters_added = P * w, valid_added = mv_of("valid_votes") * w,
               pool_voters = P, pool_valid = mv_of("valid_votes"),
               pool_invalid = mv_of("invalid_votes"), weight = "Wahlschein holders (A2)")
  }
  cat(sprintf("  SN %s: redistributed the postal vote of %d Briefwahl pools over %d Gemeinden\n",
              yr, length(unique(pools$lead)), nrow(pools) + length(unique(pools$lead))))
  result
}

for (yr in names(sn_dates)) {
  cat("Processing Sachsen", yr, "...\n")

  if (yr %in% c("2014", "2019", "2024")) {
    ## ---- 2014-2024: New structured format with named columns ----
    if (yr == "2014") {
      sheet_name <- "LW14_Ergebnisse_GE_TG"
    } else if (yr == "2019") {
      sheet_name <- "LW19_endgErgebnisse_GE&TG"
    } else {
      sheet_name <- "LW24_endgErgebnisse_GE&TG"
    }

    fpath <- here(raw_path, "Sachsen",
                  paste0("Sachsen_", yr, "_Landtagswahl.xlsx"))
    raw <- read_excel(fpath, sheet = sheet_name, col_names = FALSE,
                      col_types = "text")
    cnames_raw <- as.character(raw[1, ])  # Header names in row 1

    ## Determine column positions by name
    if (yr == "2014") {
      ebene_col <- which(cnames_raw == "Ebene")[1]  # col 4
      ags_col   <- which(cnames_raw == "AGS")[1]    # col 5
    } else {
      ## 2019/2024: col2 is "Ebene" (WK-level), col5 is "Ebene" (GE/TG-level)
      ebene_col <- which(cnames_raw == "Ebene")[2]  # second "Ebene" = col 5
      ags_col   <- which(cnames_raw == "AGS")[1]    # col 6
    }
    eligible_col <- which(cnames_raw == "Wahlberechtigte")[1]
    voters_col   <- which(cnames_raw == "W\u00e4hler")[1]
    zs_inv_col   <- which(cnames_raw == "ung\u00fcltige_2")[1]
    zs_val_col   <- which(cnames_raw == "g\u00fcltige_2")[1]

    cnames <- names(raw)

    ## Include both GE (Gemeinde) and TG (Teilgemeinde) rows.
    ## TG rows have 9-digit AGS (e.g., 145243301); truncate to 8 digits
    ## for aggregation. The 4 largest cities (Chemnitz, Dresden, Leipzig,
    ## Zwickau) only appear as TG rows, not GE rows.
    df <- raw[2:nrow(raw), ]
    df <- df |> filter(.data[[cnames[ebene_col]]] %in% c("GE", "TG"))
    ## Truncate AGS to 8 digits for TG rows
    df[[cnames[ags_col]]] <- substr(df[[cnames[ags_col]]], 1, 8)

    safe_num <- function(x) as.numeric(na_if(na_if(x, "-"), "x"))

    result <- tibble(
      ags           = as.character(df[[cnames[ags_col]]]),
      election_year = as.integer(yr),
      state         = "14",
      election_date = as.Date(sn_dates[yr]),
      eligible_voters = safe_num(df[[cnames[eligible_col]]]),
      number_voters = safe_num(df[[cnames[voters_col]]]),
      invalid_votes = safe_num(df[[cnames[zs_inv_col]]]),
      valid_votes   = safe_num(df[[cnames[zs_val_col]]])
    )
    sn_pooled_year <- yr %in% c("2019", "2024")
    if (sn_pooled_year) {
      result$a2     <- safe_num(df[[cnames[which(cnames_raw == "A2")[1]]]])
      ## Postal voters of the pool: "darunter Briefwähler" (B2) in 2024; 2019 has
      ## only "Wähler mit Wahlschein" (B1), which adds the lead's few in-person
      ## Wahlschein voters (2024 leads: B1 exceeds B2 by 0-6).
      b_col <- which(cnames_raw == "darunter Briefw\u00e4hler")[1]
      if (is.na(b_col)) b_col <- which(cnames_raw == "B1")[1]
      stopifnot(!is.na(b_col))
      result$briefw <- safe_num(df[[cnames[b_col]]])
      sn_ge <- df |> filter(.data[[cnames[ebene_col]]] == "GE")
      sn_pools <- sn_postal_pools(data.frame(
        ags  = as.character(sn_ge[[cnames[ags_col]]]),
        name = trimws(as.character(sn_ge[[cnames[which(cnames_raw == "Ortname")[1]]]])),
        note = trimws(coalesce(as.character(sn_ge[[cnames[which(cnames_raw == "genaue Briefwahlzuordung")[1]]]]), ""))
      ))
    }

    ## Extract ALL party counts from _2 columns (Listenstimmen)
    ## Find all column names ending in _2 that are party names
    party_votes <- list()
    for (ci in seq_along(cnames_raw)) {
      nm <- cnames_raw[ci]
      if (is.na(nm)) next
      if (!grepl("_2$", nm)) next
      ## Skip admin columns
      if (grepl("^(ung.ltig|g.ltig)", nm, ignore.case = TRUE)) next
      raw_name <- sub("_2$", "", nm)
      std_name <- normalise_party(raw_name)
      v <- safe_num(df[[cnames[ci]]])
      if (std_name %in% names(party_votes)) {
        existing <- party_votes[[std_name]]; existing[is.na(existing)] <- 0
        v[is.na(v)] <- 0
        party_votes[[std_name]] <- existing + v
      } else {
        party_votes[[std_name]] <- v
      }
    }

    for (std_name in names(party_votes)) {
      result[[paste0(std_name, "_n")]] <- party_votes[[std_name]]
    }

    ## Compute other
    mapped_sum <- rep(0, nrow(result))
    for (std_name in names(party_votes)) {
      v <- party_votes[[std_name]]; v[is.na(v)] <- 0
      mapped_sum <- mapped_sum + v
    }
    result$other_n <- pmax(result$valid_votes - mapped_sum, 0, na.rm = TRUE)

    ## Aggregate duplicate AGS (cities split across Wahlkreise)
    count_cols <- c(paste0(names(party_votes), "_n"), "other_n")
    result <- result |>
      group_by(ags) |>
      summarise(
        election_year = first(election_year), state = first(state),
        election_date = first(election_date),
        eligible_voters = sum(eligible_voters, na.rm = TRUE),
        number_voters   = sum(number_voters, na.rm = TRUE),
        valid_votes     = sum(valid_votes, na.rm = TRUE),
        invalid_votes   = sum(invalid_votes, na.rm = TRUE),
        across(all_of(count_cols), ~ sum(.x, na.rm = TRUE)),
        across(any_of(c("a2", "briefw")), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )
    if (sn_pooled_year) {
      result <- sn_reallocate_postal_pools(
        result, sn_pools, yr, c("number_voters", "valid_votes", "invalid_votes", count_cols))
      result <- result |> select(-a2, -briefw)
    }

    ## Convert to shares
    result <- result |> mutate(turnout = number_voters / eligible_voters)
    for (std_name in c(names(party_votes), "other")) {
      result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-ends_with("_n"))

  } else {
    ## ---- 1990-2009: Statistical office format ----
    ## Determine file path
    if (yr == "1990") {
      fpath <- here(raw_path, "Sachsen",
                    "Sachsen_1990_Landtagswahl_Listenstimmen.xlsx")
    } else if (yr == "1994") {
      fpath <- here(raw_path, "Sachsen",
                    "Sachsen_1994_Landtagswahl_Listenstimme.xlsx")
    } else {
      fpath <- here(raw_path, "Sachsen",
                    paste0("Sachsen_", yr, "_Landtagswahl.xlsx"))
    }

    raw <- read_excel(fpath, sheet = 1, col_names = FALSE, col_types = "text")
    cnames <- names(raw)

    ## Header row 5 contains party names
    r5 <- as.character(raw[5, ])

    ## For combined files (1999-2009), find "Listenstimmen" marker and offset data
    if (yr %in% c("1999", "2004", "2009")) {
      ls_marker <- which(raw[[1]] == "Listenstimmen")
      if (length(ls_marker) == 0) stop("Could not find 'Listenstimmen' marker for ", yr)
      data_start <- ls_marker[1] + 1  # State total row is right after marker
    } else {
      ## 1990/1994: separate files, data starts after header (row 8+)
      data_start <- 8
    }

    ## Find valid column positions from row 5
    ## Col3=eligible, col4=voters, col5=invalid, col6=valid, col7+=parties
    eligible_col <- which(grepl("Wahlberechtigte", as.character(raw[4, ])))[1]
    if (is.na(eligible_col)) eligible_col <- 3
    voters_col   <- eligible_col + 1  # voters = next col after eligible
    invalid_col  <- which(grepl("Ung.ltig", r5))[1]
    if (is.na(invalid_col)) invalid_col <- 5
    valid_col    <- which(grepl("G.ltig", r5) & !grepl("Ung.ltig", r5))[1]
    if (is.na(valid_col)) valid_col <- 6
    party_start  <- valid_col + 1

    get_num <- function(df, col_idx) {
      as.numeric(na_if(na_if(df[[cnames[col_idx]]], "-"), "x"))
    }

    ## Extract municipality-level rows
    ## Municipality codes: LW##-14XXXXXX (8 digits after the state prefix)
    df <- raw[data_start:nrow(raw), ]
    yr2 <- substr(yr, 3, 4)
    ## Pattern: LW90-14XXXXXXX or LW99-14XXXXXXX-X (split cities)
    ags_pattern <- paste0("^LW", yr2, "-14[0-9]{6}")

    ## Postal votes counted centrally per Wahlkreis appear as their own rows
    ## ("LW99-16-BRIEF  Briefwahl WK 16", Wahlberechtigte = "x"). They do not
    ## match the municipality pattern and used to be dropped, which cost Sachsen
    ## 1999 exactly 22,740 voters (1.0% of turnout). Capture them, and note which
    ## Wahlkreis each municipality sits in from the document order: a two-digit
    ## "LW99-NN" Wahlkreis row is followed by that Wahlkreis's municipalities.
    id_col <- as.character(df[[cnames[1]]])
    brief_idx <- grepl(paste0("^LW", yr2, "-[0-9]+-BRIEF$"), id_col)
    wk_of_row <- rep(NA_character_, length(id_col))
    cur_wk <- NA_character_
    for (i in seq_along(id_col)) {
      if (!is.na(id_col[i]) && grepl(paste0("^LW", yr2, "-[0-9]{1,2}$"), id_col[i])) {
        cur_wk <- sub(paste0("^LW", yr2, "-"), "", id_col[i])
      }
      wk_of_row[i] <- cur_wk
    }
    sn_brief <- df[brief_idx, , drop = FALSE]
    sn_brief_wk <- sub("-BRIEF$", "", sub(paste0("^LW", yr2, "-"), "", id_col[brief_idx]))
    keep_idx <- grepl(ags_pattern, id_col)
    sn_wk_members <- split(substr(sub(paste0("^LW", yr2, "-"), "", id_col[keep_idx]), 1, 8),
                           wk_of_row[keep_idx])
    df <- df[keep_idx, , drop = FALSE]

    ## Extract 8-digit AGS from col1 (strip LW##- prefix and any -X suffix)
    ags_vec <- sub(paste0("^LW", yr2, "-"), "", df[[cnames[1]]])
    ags_vec <- substr(ags_vec, 1, 8)  # Take first 8 digits (drops -1, -2 suffixes)

    eligible <- get_num(df, eligible_col)
    voters   <- get_num(df, voters_col)
    valid    <- get_num(df, valid_col)
    invalid  <- get_num(df, invalid_col)

    ## Extract ALL party votes from party block
    party_votes <- list()

    ## Find last party column (before any non-party cols)
    party_end <- ncol(raw)
    for (ci in party_start:ncol(raw)) {
      if (is.na(r5[ci]) || r5[ci] == "") {
        party_end <- ci - 1
        break
      }
    }

    for (ci in party_start:party_end) {
      raw_name <- r5[ci]
      if (is.na(raw_name) || raw_name == "") next
      raw_name <- gsub("-\n", "", raw_name)
      raw_name <- gsub("\r\n", "", raw_name)
      raw_name <- trimws(raw_name)
      if (raw_name == "") next
      std_name <- normalise_party(raw_name)
      v <- get_num(df, ci)
      if (std_name %in% names(party_votes)) {
        existing <- party_votes[[std_name]]; existing[is.na(existing)] <- 0
        v[is.na(v)] <- 0
        party_votes[[std_name]] <- existing + v
      } else {
        party_votes[[std_name]] <- v
      }
    }

    ## Build result
    result <- tibble(
      ags = ags_vec,
      election_year = as.integer(yr),
      state = "14",
      election_date = as.Date(sn_dates[yr]),
      eligible_voters = eligible,
      number_voters = voters,
      valid_votes = valid,
      invalid_votes = invalid
    )

    for (std_name in names(party_votes)) {
      result[[paste0(std_name, "_n")]] <- party_votes[[std_name]]
    }

    ## Other
    mapped_sum <- rep(0, nrow(result))
    for (std_name in names(party_votes)) {
      v <- party_votes[[std_name]]; v[is.na(v)] <- 0
      mapped_sum <- mapped_sum + v
    }
    result$other_n <- pmax(valid - mapped_sum, 0, na.rm = TRUE)

    ## Aggregate split municipalities (same AGS from multiple Wahlkreise)
    count_cols <- c(paste0(names(party_votes), "_n"), "other_n")
    result <- result |>
      group_by(ags) |>
      summarise(
        election_year = first(election_year), state = first(state),
        election_date = first(election_date),
        eligible_voters = sum(eligible_voters, na.rm = TRUE),
        number_voters   = sum(number_voters, na.rm = TRUE),
        valid_votes     = sum(valid_votes, na.rm = TRUE),
        invalid_votes   = sum(invalid_votes, na.rm = TRUE),
        across(all_of(count_cols), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    ## Distribute the per-Wahlkreis Briefwahl rows over that Wahlkreis's Gemeinden
    if (exists("sn_brief") && nrow(sn_brief) > 0 && length(sn_wk_members) > 0) {
      bp <- tibble(pool_code = sn_brief_wk,
                   number_voters = get_num(sn_brief, voters_col),
                   valid_votes   = get_num(sn_brief, valid_col),
                   invalid_votes = get_num(sn_brief, invalid_col))
      for (std_name in names(party_votes)) bp[[paste0(std_name, "_n")]] <- 0
      for (ci in party_start:party_end) {
        raw_name <- r5[ci]
        if (is.na(raw_name) || trimws(raw_name) == "") next
        std_name <- normalise_party(trimws(raw_name))
        cn <- paste0(std_name, "_n")
        if (!cn %in% names(bp)) bp[[cn]] <- 0
        v <- get_num(sn_brief, ci); v[is.na(v)] <- 0
        bp[[cn]] <- bp[[cn]] + v
      }
      bcols <- intersect(setdiff(names(bp), "pool_code"), names(result))
      result <- tibble::as_tibble(allocate_pooled_counts(
        as.data.frame(result), as.data.frame(bp), bcols,
        label = paste("SN", yr, "Wahlkreis-Briefwahl"), members = sn_wk_members))
    }

    ## Convert to shares
    result <- result |> mutate(turnout = number_voters / eligible_voters)
    for (std_name in c(names(party_votes), "other")) {
      result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-ends_with("_n"))
  }

  ## Standardise and validate
  result <- standardise(result)
  n_muni <- nrow(result)
  total_eligible <- sum(result$eligible_voters, na.rm = TRUE)
  cat("  SN", yr, ":", n_muni, "municipalities,",
      format(total_eligible, big.mark = ","), "eligible voters\n")
  sn_results[[yr]] <- result
}

all_states[["sn"]] <- bind_rows(sn_results)
cat("Sachsen total:", nrow(all_states[["sn"]]), "rows\n\n")


###############################################################################
####                       BRANDENBURG (12)                                ####
###############################################################################
## 8 elections: 1990, 1994, 1999, 2004, 2009, 2014, 2019, 2024
## 1990/1994 use verified polling-station XLSX; 1999 retains its OCR CSV.
##
## Five format variants:
##   2004: XLS, 44 Tab5-Wk## sheets (one per Wahlkreis). Each municipality has
##         4 rows: E Anz., E %, Z Anz., Z %. Krs(col3)+Gem(col4) → AGS.
##         Party names in row 5 (cols 13-28). Briefwahl rows in each sheet.
##         kfS split across multiple Wahlkreise → aggregate by AGS.
##   2009: XLS, per-Landkreis sheets (5.1-5.14) for Zweitstimmen + kreisfreie
##         Städte in sheets 4.1-4.4. Names only (no AGS) → match to 2014 ref.
##         Party names in row 4 (cols 5-17). Briefwahl/county total rows mixed in.
##   2014: XLSX, two Zweitstimmen Gemeinden sheets (amtsfrei 5-digit codes,
##         amtsangehörig 8-digit ARS codes). kfS NOT in file → supplemented
##         from existing API data. Briefwahl for amtsangehörig in Amt totals →
##         allocate proportionally.
##   2019: XLSX, sheet "Brandenburg_Landtagswahl_A_2" (Zweistimme).
##         Rows tagged by Gebiet type. ARS in col2 (8 or 10+digits with space).
##         AGS = first 8 digits. Amt rows contain Briefwahl → allocate.
##   2024: XLSX, sheet 4 = Zweitstimme polling-district level.
##         12-digit ARS. Amt-level Briefwahl rows. Reuse 03_state_2022-24.R logic.

bb_dates <- c(
  "1990" = "1990-10-14",
  "1994" = "1994-09-11",
  "1999" = "1999-09-05",
  "2004" = "2004-09-19", "2009" = "2009-09-27", "2014" = "2014-09-14",
  "2019" = "2019-09-01", "2024" = "2024-09-22"
)

bb_results <- list()

for (yr in names(bb_dates)) {
  cat("Processing Brandenburg", yr, "...\n")

  fpath <- here(raw_path, "Brandenburg",
                paste0("Brandenburg_", yr, "_Landtagswahl.",
                       ifelse(yr %in% c("2004", "2009"), "xls", "xlsx")))

  safe_num <- function(x) as.numeric(na_if(na_if(x, "-"), "x"))

  if (yr %in% c("1990", "1994")) {
    ## Verified second-vote spreadsheets; original geography, no pooled postal allocation.
    result <- if (yr == "1990") gerda_bb_1990_verified()$data else gerda_bb_1994_verified()$data

  } else if (yr == "1999") {
    ## ==================================================================
    ## 1999: OCR-extracted CSV (from scanned PDF, see 00_bb_1999_ocr.py)
    ## ==================================================================
    ocr_path <- here(raw_path, "Brandenburg", "bb_1999_ocr.csv")
    raw99 <- read.csv(ocr_path, colClasses = "character")

    ## Map OCR column names to standard party names
    party_map <- c(
      spd = "spd", cdu = "cdu", pds = "linke_pds",
      bfwg = "freie_wahler", bfb = "bfb", gruene_b90 = "gruene",
      buerger = "buerger", dvu = "dvu", fdp = "fdp",
      npd = "npd", eb = "einzelbewerber"
    )

    result <- tibble(
      ags             = raw99$ags,
      eligible_voters = as.numeric(raw99$eligible_voters),
      number_voters   = as.numeric(raw99$number_voters),
      invalid_votes   = as.numeric(raw99$invalid_votes),
      valid_votes     = as.numeric(raw99$valid_votes)
    )

    ## Add party vote counts and shares
    for (ocr_col in names(party_map)) {
      std_name <- party_map[[ocr_col]]
      votes <- as.numeric(raw99[[ocr_col]])
      votes[is.na(votes)] <- 0
      result[[paste0(std_name, "_n")]] <- votes
      result[[std_name]] <- votes / result$valid_votes
    }

    ## Compute other
    mapped_n_cols <- paste0(unique(party_map), "_n")
    mapped_n_cols <- mapped_n_cols[mapped_n_cols %in% names(result)]
    result <- result |>
      mutate(
        other_n = valid_votes - rowSums(across(all_of(mapped_n_cols)), na.rm = TRUE),
        other_n = pmax(other_n, 0, na.rm = TRUE),
        other   = other_n / valid_votes
      )

    ## Add metadata
    result <- result |>
      mutate(
        election_year = 1999L,
        state = "12",
        election_date = as.Date(bb_dates["1999"]),
        turnout = number_voters / eligible_voters,
        cdu_csu = cdu
      ) |>
      select(-ends_with("_n"))

  } else if (yr == "2004") {
    ## ==================================================================
    ## 2004: 44 Tab5-Wk## sheets, 4 rows per municipality (E Anz, E %, Z Anz, Z %)
    ## ==================================================================
    ## Structure per sheet:
    ##   Row 5: party names in cols 13-28
    ##   Row 9+: WK header row (col3 = WK name) followed by WK-level E/Z
    ##   Identifier rows: col3=Kreis(2-digit), col4=Gem(3-digit), col6=name
    ##   Immediately after: E Anz, E %, Z Anz, Z % rows (col7=E/Z, col8=Anz./%)
    ##   Briefwahl: identifier row with col6="Briefwahl", treated as separate

    ## Read party names from first sheet
    d_ref <- read_excel(fpath, sheet = "Tab5-Wk01", col_names = FALSE,
                        col_types = "text")
    cnames <- names(d_ref)
    r5 <- as.character(d_ref[5, ])

    ## Collect all Z+Anz municipality data + Briefwahl across all 44 sheets
    all_bb04 <- list()
    all_brief <- list()

    for (wk in sprintf("Tab5-Wk%02d", 1:44)) {
      d <- read_excel(fpath, sheet = wk, col_names = FALSE, col_types = "text")

      ## Find identifier rows: non-NA col3 with numeric Kreis code
      ## and col4 with numeric Gem code
      id_rows <- which(!is.na(d[[cnames[3]]]) & grepl("^\\d+$", d[[cnames[3]]]) &
                         !is.na(d[[cnames[4]]]) & grepl("^\\d+$", d[[cnames[4]]]))

      ## Exclude Amt-level aggregate rows (col4=000 AND col5!=00)
      ## Keep kreisfreie Städte (col4=000 AND col5=00): Brandenburg, Cottbus, Frankfurt, Potsdam
      amt_mask <- d[[cnames[4]]][id_rows] == "000" &
                  !is.na(d[[cnames[5]]][id_rows]) & d[[cnames[5]]][id_rows] != "00"
      if (any(amt_mask)) {
        cat("  Excluding", sum(amt_mask), "Amt-level rows from", wk, "\n")
        id_rows <- id_rows[!amt_mask]
      }

      for (id_r in id_rows) {
        kreis <- as.integer(d[[cnames[3]]][id_r])
        gem   <- as.integer(d[[cnames[4]]][id_r])
        ags   <- paste0("120", sprintf("%02d", kreis), sprintf("%03d", gem))

        ## Find the Z+Anz row following this identifier (within next 5 rows)
        for (offset in 1:5) {
          r <- id_r + offset
          if (r > nrow(d)) break
          if (!is.na(d[[cnames[7]]][r]) && d[[cnames[7]]][r] == "Z" &&
              !is.na(d[[cnames[8]]][r]) && d[[cnames[8]]][r] == "Anz.") {
            ## This is the Zweitstimmen absolute row
            row_data <- tibble(
              ags = ags,
              wk_sheet = wk,
              eligible_voters = safe_num(d[[cnames[9]]][r]),
              number_voters   = NA_real_,  # "x" for Z rows
              invalid_votes   = safe_num(d[[cnames[11]]][r]),
              valid_votes     = safe_num(d[[cnames[12]]][r])
            )

            ## Extract party votes
            for (ci in 13:min(28, ncol(d))) {
              pname <- r5[ci]
              if (!is.na(pname)) {
                row_data[[paste0("p_", ci)]] <- safe_num(d[[cnames[ci]]][r])
              }
            }
            all_bb04[[length(all_bb04) + 1]] <- row_data
            break
          }
        }
      }

      ## Capture Briefwahl Z+Anz row (identifier: col6 = "Briefwahl")
      brief_id <- which(!is.na(d[[cnames[6]]]) & d[[cnames[6]]] == "Briefwahl")
      if (length(brief_id) == 1) {
        for (offset in 1:5) {
          r <- brief_id + offset
          if (r > nrow(d)) break
          if (!is.na(d[[cnames[7]]][r]) && d[[cnames[7]]][r] == "Z" &&
              !is.na(d[[cnames[8]]][r]) && d[[cnames[8]]][r] == "Anz.") {
            brief_data <- tibble(
              wk_sheet = wk,
              brief_invalid = safe_num(d[[cnames[11]]][r]),
              brief_valid   = safe_num(d[[cnames[12]]][r])
            )
            for (ci in 13:min(28, ncol(d))) {
              pname <- r5[ci]
              if (!is.na(pname)) {
                brief_data[[paste0("brief_p_", ci)]] <- safe_num(d[[cnames[ci]]][r])
              }
            }
            all_brief[[length(all_brief) + 1]] <- brief_data
            break
          }
        }
      }
    }

    result <- bind_rows(all_bb04)
    brief_df <- bind_rows(all_brief)
    cat("  Raw Z+Anz rows:", nrow(result), "\n")
    cat("  Briefwahl WK rows:", nrow(brief_df),
        "total VV:", sum(brief_df$brief_valid, na.rm = TRUE), "\n")

    ## Each Wahlkreis's Briefwahl goes to that Wahlkreis's Gemeinde parts,
    ## weighted by their in-person valid votes (the source has no Wahlschein
    ## counts), through allocate_pooled_counts() since October 2026: flagged and
    ## handed out exactly (before: round() per Gemeinde, no flag).
    pool04 <- brief_df
    names(pool04) <- sub("^brief_", "", names(pool04))
    pool04 <- pool04 |>
      rename(invalid_votes = invalid, valid_votes = valid) |>
      mutate(pool_code = wk_sheet)
    alloc_cols04 <- intersect(c("invalid_votes", "valid_votes",
                                grep("^p_", names(pool04), value = TRUE)), names(result))
    result$log_ags <- result$ags
    result$ags <- paste(result$ags, result$wk_sheet)
    stopifnot(!anyDuplicated(result$ags))
    members04 <- lapply(setNames(nm = unique(pool04$pool_code)), function(wk) {
      k <- result$wk_sheet == wk
      setNames(coalesce(result$valid_votes[k], 0), result$ags[k])
    })
    result <- tibble::as_tibble(allocate_pooled_counts(
      as.data.frame(result), as.data.frame(pool04), alloc_cols04,
      label = "BB 2004 Wahlkreis-Briefwahl", members = members04,
      weight_label = "in-person valid votes in the Wahlkreis (no Wahlschein counts in the source)"))
    result$ags <- result$log_ags
    result <- result |> select(-log_ags, -wk_sheet)
    cat("  After Briefwahl allocation: VV =", sum(result$valid_votes, na.rm = TRUE), "\n")

    ## Get eligible voters from E+Anz rows (where eligible is not "x")
    ## Re-read to get E+Anz eligible voters by AGS
    all_e_anz <- list()
    for (wk in sprintf("Tab5-Wk%02d", 1:44)) {
      d <- read_excel(fpath, sheet = wk, col_names = FALSE, col_types = "text")
      id_rows <- which(!is.na(d[[cnames[3]]]) & grepl("^\\d+$", d[[cnames[3]]]) &
                         !is.na(d[[cnames[4]]]) & grepl("^\\d+$", d[[cnames[4]]]))
      ## Exclude Amt rows but keep kfS (col4=000, col5=00)
      id_rows <- id_rows[!(d[[cnames[4]]][id_rows] == "000" &
                            !is.na(d[[cnames[5]]][id_rows]) & d[[cnames[5]]][id_rows] != "00")]
      for (id_r in id_rows) {
        kreis <- as.integer(d[[cnames[3]]][id_r])
        gem   <- as.integer(d[[cnames[4]]][id_r])
        ags   <- paste0("120", sprintf("%02d", kreis), sprintf("%03d", gem))
        for (offset in 1:5) {
          r <- id_r + offset
          if (r > nrow(d)) break
          if (!is.na(d[[cnames[7]]][r]) && d[[cnames[7]]][r] == "E" &&
              !is.na(d[[cnames[8]]][r]) && d[[cnames[8]]][r] == "Anz.") {
            e_val <- safe_num(d[[cnames[9]]][r])
            if (!is.na(e_val)) {
              all_e_anz[[length(all_e_anz) + 1]] <- tibble(
                ags = ags, eligible_voters = e_val
              )
            }
            break
          }
        }
      }
    }
    eligible_df <- bind_rows(all_e_anz) |>
      group_by(ags) |>
      summarise(eligible_voters = sum(eligible_voters, na.rm = TRUE),
                .groups = "drop")

    ## Map ALL party columns using normalise_party
    pcol_map <- list()
    for (ci in 13:min(28, ncol(d_ref))) {
      pname <- r5[ci]
      if (is.na(pname)) next
      pname_clean <- gsub("\r?\n", " ", trimws(pname))
      pname_clean <- gsub("\\s+", " ", pname_clean)
      if (pname_clean == "") next
      pcol_map[[paste0("p_", ci)]] <- normalise_party(pname_clean)
    }

    ## Aggregate to AGS level (sum across Wahlkreise + Briefwahl)
    pcols <- paste0("p_", 13:min(28, ncol(d_ref)))
    pcols <- pcols[pcols %in% names(result)]

    result_agg <- result |>
      group_by(ags) |>
      summarise(
        invalid_votes = sum(invalid_votes, na.rm = TRUE),
        valid_votes   = sum(valid_votes, na.rm = TRUE),
        across(all_of(pcols), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    ## Add eligible voters
    result_agg <- result_agg |>
      left_join(eligible_df, by = "ags", suffix = c("_z", ""))

    ## Compute mapped party vote counts
    for (pcol in names(pcol_map)) {
      std_name <- pcol_map[[pcol]]
      if (pcol %in% names(result_agg)) {
        if (paste0(std_name, "_n") %in% names(result_agg)) {
          result_agg[[paste0(std_name, "_n")]] <- result_agg[[paste0(std_name, "_n")]] +
            result_agg[[pcol]]
        } else {
          result_agg[[paste0(std_name, "_n")]] <- result_agg[[pcol]]
        }
      }
    }

    ## Compute other
    mapped_n_cols <- paste0(unique(unlist(pcol_map)), "_n")
    mapped_n_cols <- mapped_n_cols[mapped_n_cols %in% names(result_agg)]
    result_agg <- result_agg |>
      mutate(
        other_n = valid_votes - rowSums(across(all_of(mapped_n_cols)), na.rm = TRUE),
        other_n = pmax(other_n, 0, na.rm = TRUE)
      )

    ## Build final result
    result <- result_agg |>
      mutate(
        election_year = as.integer(2004),
        state = "12",
        election_date = as.Date(bb_dates["2004"]),
        number_voters = invalid_votes + valid_votes,
        turnout = number_voters / eligible_voters
      )
    for (std_name in c(unique(unlist(pcol_map)), "other")) {
      ncol_name <- paste0(std_name, "_n")
      if (ncol_name %in% names(result)) {
        result[[std_name]] <- result[[ncol_name]] / result$valid_votes
      }
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-starts_with("p_"), -ends_with("_n"),
                                -any_of("eligible_voters_z"))

  } else if (yr == "2009") {
    ## ==================================================================
    ## 2009: Sheets 5.1-5.14 (Zweitstimmen by Landkreis) + 4.1-4.4 (kfS)
    ## Names only → match to AGS using 2014 reference
    ## ==================================================================

    ## Build name → AGS reference from 2014 raw file
    f14_path <- here(raw_path, "Brandenburg",
                     "Brandenburg_2014_Landtagswahl.xlsx")
    d14_af <- read_excel(f14_path,
                         sheet = "Zweitstimmen_Gemeinden amtsfrei",
                         col_names = FALSE, col_types = "text")
    d14_ag <- read_excel(f14_path,
                         sheet = "Zweitstimmen_Gemeinden amtsang.",
                         col_names = FALSE, col_types = "text")
    af_data <- d14_af[10:nrow(d14_af), ] |> filter(!is.na(.data[["...1"]]))
    ag_data <- d14_ag[10:nrow(d14_ag), ] |> filter(!is.na(.data[["...1"]]))

    ref_ags <- bind_rows(
      tibble(name = af_data[["...2"]],
             ags = paste0("120", af_data[["...1"]])),
      tibble(name = ag_data[["...2"]],
             ags = paste0("120", substr(ag_data[["...1"]], 1, 2),
                          substr(ag_data[["...1"]], 6, 8)))
    )
    ## Clean names: remove ", Stadt" suffix, trim whitespace
    ref_ags$name_clean <- gsub(",\\s*Stadt$", "", ref_ags$name)
    ref_ags$name_clean <- trimws(ref_ags$name_clean)

    ## Add kfS
    kfs_ref <- tibble(
      name = c("Brandenburg an der Havel", "Cottbus",
               "Frankfurt (Oder)", "Potsdam"),
      ags = c("12051000", "12052000", "12053000", "12054000"),
      name_clean = c("Brandenburg an der Havel", "Cottbus",
                     "Frankfurt (Oder)", "Potsdam")
    )
    ref_ags <- bind_rows(ref_ags, kfs_ref)

    ## Manual mapping for known name mismatches (2009→2014 name changes)
    manual_map <- c(
      "Krausnick- Groß Wasserburg" = "Krausnick-Groß Wasserburg",
      "Krausnick-\nGroß Wasserburg" = "Krausnick-Groß Wasserburg",
      "Buckow  (Märkische Schweiz)" = "Buckow (Märkische Schweiz)",
      "Buckow \n(Märkische Schweiz)" = "Buckow (Märkische Schweiz)",
      "Groß Schacksdorf- Simmersdorf" = "Groß Schacksdorf-Simmersdorf",
      "Groß Schacksdorf-\nSimmersdorf" = "Groß Schacksdorf-Simmersdorf",
      "Hohenselchow- Groß Pinnow" = "Hohenselchow-Groß Pinnow",
      "Hohenselchow-\nGroß Pinnow" = "Hohenselchow-Groß Pinnow",
      "Madlitz-Wilmersdorf" = "Falkenhagen (Mark)",
      "Ketzin" = "Ketzin/Havel",
      "Belzig" = "Bad Belzig"
    )

    ## Read Landkreis Zweitstimmen (sheets 5.1-5.14)
    all_bb09 <- list()
    ## Each Landkreis sheet carries a "Briefwahlergebnis" row: postal votes that
    ## belong to the Kreis, not to any one Gemeinde. It used to be filtered away
    ## with the county totals, which deleted 178,942 voters (12.6% of the state's
    ## turnout). Capture it per sheet and distribute it over that sheet's
    ## Gemeinden below.
    bb09_brief <- list()
    bb09_sheet_ags <- list()
    county_names <- c("Barnim", "Dahme-Spreewald", "Elbe-Elster",
                      "Havelland", "M\u00e4rkisch-Oderland", "Oberhavel",
                      "Oberspreewald-Lausitz", "Oder-Spree",
                      "Ostprignitz-Ruppin", "Potsdam-Mittelmark",
                      "Prignitz", "Spree-Nei\u00dfe", "Teltow-Fl\u00e4ming",
                      "Uckermark")

    for (si in 1:14) {
      s <- paste0("5.", si)
      d <- read_excel(fpath, sheet = s, col_names = FALSE, col_types = "text")
      cnames <- names(d)
      r4 <- as.character(d[4, ])

      ## Party names in row 4, cols 5+ (cols 1-4 = Region, Eligible, Voters, Valid)
      ## Stop before the "%" section (percentages, not counts)
      pct_row <- which(trimws(as.character(d[[cnames[2]]])) == "%")
      last_row <- if (length(pct_row) > 0) min(pct_row) - 1 else nrow(d)
      data_rows <- d[10:last_row, ]
      names_col <- trimws(data_rows[[cnames[1]]])

      ## Capture the Briefwahlergebnis row before it is filtered away
      brief_idx <- !is.na(names_col) & grepl("^Briefwahl", names_col, ignore.case = TRUE)
      if (any(brief_idx)) {
        br <- data_rows[brief_idx, , drop = FALSE]
        be <- tibble(pool_code = s,
                     number_voters = sum(safe_num(br[[cnames[3]]]), na.rm = TRUE),
                     valid_votes   = sum(safe_num(br[[cnames[4]]]), na.rm = TRUE))
        lastp <- ncol(d) - 1
        for (ci in 5:lastp) if (!is.na(r4[ci]))
          be[[paste0("p_", ci)]] <- sum(safe_num(br[[cnames[ci]]]), na.rm = TRUE)
        bb09_brief[[s]] <- be
      }

      ## Filter out county totals, Briefwahl, empty, and summary rows
      valid_idx <- !is.na(names_col) & names_col != "" &
        !grepl("^insgesamt|^darunter|^Briefwahl|^Land ", names_col, ignore.case = TRUE) &
        !names_col %in% county_names

      data_rows <- data_rows[valid_idx, ]
      names_col <- names_col[valid_idx]

      for (i in seq_along(names_col)) {
        row_name <- names_col[i]
        ## Clean name (remove newlines, extra spaces)
        row_name_clean <- gsub("\r?\n", " ", row_name)
        row_name_clean <- gsub("\\s+", " ", row_name_clean)
        row_name_clean <- trimws(row_name_clean)

        ## Apply manual mapping
        if (row_name_clean %in% names(manual_map)) {
          row_name_clean <- manual_map[row_name_clean]
        }

        ## Match to reference
        ags_match <- ref_ags$ags[ref_ags$name_clean == row_name_clean]
        if (length(ags_match) == 0) {
          ## Try without ", Stadt"
          ags_match <- ref_ags$ags[ref_ags$name_clean == row_name_clean]
        }
        if (length(ags_match) == 0) {
          cat("  WARNING: No AGS match for '", row_name_clean, "' in sheet ", s, "\n")
          next
        }
        ags_val <- ags_match[1]

        entry <- tibble(
          ags = ags_val,
          eligible_voters = safe_num(data_rows[[cnames[2]]][i]),
          voters          = safe_num(data_rows[[cnames[3]]][i]),
          valid_votes     = safe_num(data_rows[[cnames[4]]][i])
        )

        ## Party votes (cols 5 to 17, or last non-duplicate col)
        last_party <- ncol(d) - 1  # Col 18 is duplicate of col 1
        if (identical(r4[ncol(d)], r4[1])) last_party <- ncol(d) - 1
        for (ci in 5:last_party) {
          if (!is.na(r4[ci])) {
            entry[[paste0("p_", ci)]] <- safe_num(data_rows[[cnames[ci]]][i])
          }
        }

        all_bb09[[length(all_bb09) + 1]] <- entry
        bb09_sheet_ags[[s]] <- unique(c(bb09_sheet_ags[[s]], ags_val))
      }
    }

    ## Read kreisfreie Städte (sheets 4.1-4.4)
    kfs_ags <- c("12051000", "12052000", "12053000", "12054000")
    kfs_names_09 <- c("Brandenburg an der Havel", "Cottbus",
                      "Frankfurt (Oder)", "Potsdam")
    for (ki in 1:4) {
      s <- paste0("4.", ki)
      d <- read_excel(fpath, sheet = s, col_names = FALSE, col_types = "text")
      cnames <- names(d)
      r4 <- as.character(d[4, ])

      ## Find city total row: the row with the city name AND numeric data
      ## in col2 (eligible voters). The first such row is Anzahl (counts),
      ## the second is % (percentages) → we want the first.
      city_name <- kfs_names_09[ki]
      found <- FALSE
      for (r in 10:nrow(d)) {
        v <- trimws(as.character(d[[cnames[1]]][r]))
        if (!is.na(v) && v == city_name) {
          ## Check if col2 has numeric data (not "x")
          col2 <- as.character(d[[cnames[2]]][r])
          if (!is.na(col2) && col2 != "x" && grepl("^\\d", col2)) {
            entry <- tibble(
              ags = kfs_ags[ki],
              eligible_voters = safe_num(d[[cnames[2]]][r]),
              voters          = safe_num(d[[cnames[3]]][r]),
              valid_votes     = safe_num(d[[cnames[4]]][r])
            )
            last_party <- ncol(d) - 1
            if (identical(r4[ncol(d)], r4[1])) last_party <- ncol(d) - 1
            for (ci in 5:last_party) {
              if (!is.na(r4[ci])) {
                entry[[paste0("p_", ci)]] <- safe_num(d[[cnames[ci]]][r])
              }
            }
            all_bb09[[length(all_bb09) + 1]] <- entry
            found <- TRUE
            break
          }
        }
      }
      if (!found) cat("  WARNING: kfS total not found for ", city_name, "\n")
    }

    result <- bind_rows(all_bb09)
    cat("  Raw 2009 rows:", nrow(result), "\n")

    ## Map ALL party columns using normalise_party
    d_ref09 <- read_excel(fpath, sheet = "5.1", col_names = FALSE,
                          col_types = "text")
    r4_ref <- as.character(d_ref09[4, ])

    pcol_map <- list()
    for (ci in 5:17) {
      pname <- r4_ref[ci]
      if (is.na(pname)) next
      pname_clean <- gsub("\r?\n", " ", trimws(pname))
      pname_clean <- gsub("\\s+", " ", pname_clean)
      if (pname_clean == "") next
      pcol_map[[paste0("p_", ci)]] <- normalise_party(pname_clean)
    }

    ## Aggregate by AGS (some municipalities may appear multiple times)
    pcols <- grep("^p_", names(result), value = TRUE)
    result_agg <- result |>
      group_by(ags) |>
      summarise(
        eligible_voters = sum(eligible_voters, na.rm = TRUE),
        number_voters   = sum(voters, na.rm = TRUE),
        valid_votes     = sum(valid_votes, na.rm = TRUE),
        across(all_of(pcols), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    ## Distribute each Landkreis's Briefwahlergebnis over its own Gemeinden.
    ## The kreisfreie Städte need nothing: their sheet total already includes
    ## the city's postal votes.
    if (length(bb09_brief) > 0) {
      bpool <- bind_rows(bb09_brief)
      bcols <- intersect(names(bpool), names(result_agg))
      bcols <- setdiff(bcols, c("pool_code", "eligible_voters"))
      for (cl in bcols) if (!cl %in% names(bpool)) bpool[[cl]] <- 0
      result_agg <- tibble::as_tibble(allocate_pooled_counts(
        as.data.frame(result_agg), as.data.frame(bpool), bcols,
        label = "BB 2009 Kreis-Briefwahl", members = bb09_sheet_ags))
    }

    ## Map party columns
    for (pcol in names(pcol_map)) {
      std_name <- pcol_map[[pcol]]
      if (pcol %in% names(result_agg)) {
        if (paste0(std_name, "_n") %in% names(result_agg)) {
          result_agg[[paste0(std_name, "_n")]] <- result_agg[[paste0(std_name, "_n")]] +
            result_agg[[pcol]]
        } else {
          result_agg[[paste0(std_name, "_n")]] <- result_agg[[pcol]]
        }
      }
    }

    mapped_n_cols <- paste0(unique(unlist(pcol_map)), "_n")
    mapped_n_cols <- mapped_n_cols[mapped_n_cols %in% names(result_agg)]
    result_agg <- result_agg |>
      mutate(
        invalid_votes = number_voters - valid_votes,
        other_n = valid_votes - rowSums(across(all_of(mapped_n_cols)), na.rm = TRUE),
        other_n = pmax(other_n, 0, na.rm = TRUE)
      )

    result <- result_agg |>
      mutate(
        election_year = as.integer(2009),
        state = "12",
        election_date = as.Date(bb_dates["2009"]),
        turnout = number_voters / eligible_voters
      )
    for (std_name in c(unique(unlist(pcol_map)), "other")) {
      ncol_name <- paste0(std_name, "_n")
      if (ncol_name %in% names(result)) {
        result[[std_name]] <- result[[ncol_name]] / result$valid_votes
      }
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-starts_with("p_"), -ends_with("_n"))

  } else if (yr == "2014") {
    ## ==================================================================
    ## 2014: Zweitstimmen_Gemeinden amtsfrei + amtsangehörig
    ## NOTE: amtsangehörig votes are "ohne Briefwahlergebnis"
    ##       Briefwahl is in Amt totals → needs proportional allocation
    ## kfS (12051-12054) not in file → use existing API data
    ## ==================================================================

    ## --- Read amtsfrei (independent municipalities) ---
    d_af <- read_excel(fpath, sheet = "Zweitstimmen_Gemeinden amtsfrei",
                       col_names = FALSE, col_types = "text")
    cnames <- names(d_af)
    ## Headers in row 6, party names in row 7-8 merged cells
    ## Col layout: 1=code, 2=name, 3-5=admin, 6=Wahl, 7=eligible,
    ##   8=voters, 9=turnout%, 10=invalid, 11=valid,
    ##   12-33=party pairs (count,%), 34=Wahl2, 35=code2
    r7 <- as.character(d_af[7, ])
    r8 <- as.character(d_af[8, ])

    af_data <- d_af[10:nrow(d_af), ] |> filter(!is.na(.data[[cnames[1]]]))
    af_ags <- paste0("120", af_data[[cnames[1]]])

    af_result <- tibble(
      ags = af_ags,
      eligible_voters = safe_num(af_data[[cnames[7]]]),
      number_voters   = safe_num(af_data[[cnames[8]]]),
      invalid_votes   = safe_num(af_data[[cnames[10]]]),
      valid_votes     = safe_num(af_data[[cnames[11]]])
    )

    ## Extract party count columns (even-indexed cols 12,14,16,...,32)
    party_cols_idx <- seq(12, 32, by = 2)
    for (ci in party_cols_idx) {
      af_result[[paste0("p_", ci)]] <- safe_num(af_data[[cnames[ci]]])
    }

    ## --- Read amtsangehörig (municipalities in Ämter) ---
    ## NOTE: "ohne Briefwahlergebnis" - mail-in votes are NOT included
    d_ag <- read_excel(fpath, sheet = "Zweitstimmen_Gemeinden amtsang.",
                       col_names = FALSE, col_types = "text")
    ag_data <- d_ag[10:nrow(d_ag), ] |> filter(!is.na(.data[[cnames[1]]]))
    ## AGS: "120" + Krs(first 2 digits) + Gem(last 3 digits of 8-digit code)
    ag_ags <- paste0("120", substr(ag_data[[cnames[1]]], 1, 2),
                     substr(ag_data[[cnames[1]]], 6, 8))

    ag_result <- tibble(
      ags = ag_ags,
      amt_code = substr(ag_data[[cnames[1]]], 1, 5),
      eligible_voters = safe_num(ag_data[[cnames[7]]]),
      number_voters   = safe_num(ag_data[[cnames[8]]]),
      invalid_votes   = safe_num(ag_data[[cnames[10]]]),
      valid_votes     = safe_num(ag_data[[cnames[11]]])
    )
    for (ci in party_cols_idx) {
      ag_result[[paste0("p_", ci)]] <- safe_num(ag_data[[cnames[ci]]])
    }

    ## --- Read Amt totals (includes Briefwahl) ---
    d_amt <- read_excel(fpath, sheet = "Zweitstimmen_\u00c4mter",
                        col_names = FALSE, col_types = "text")
    amt_data <- d_amt[10:nrow(d_amt), ] |> filter(!is.na(.data[[cnames[1]]]))
    amt_codes <- amt_data[[cnames[1]]]

    amt_totals <- tibble(
      amt_code = amt_codes,
      amt_eligible = safe_num(amt_data[[cnames[7]]]),
      amt_voters   = safe_num(amt_data[[cnames[8]]]),
      amt_invalid  = safe_num(amt_data[[cnames[10]]]),
      amt_valid    = safe_num(amt_data[[cnames[11]]])
    )
    for (ci in party_cols_idx) {
      amt_totals[[paste0("amt_p_", ci)]] <- safe_num(amt_data[[cnames[ci]]])
    }

    ## --- Allocate Briefwahl from Amt to municipalities proportionally ---
    ## Briefwahl = Amt total - sum(municipality data within Amt)
    ag_sums <- ag_result |>
      group_by(amt_code) |>
      summarise(
        sum_eligible = sum(eligible_voters, na.rm = TRUE),
        sum_voters   = sum(number_voters, na.rm = TRUE),
        sum_invalid  = sum(invalid_votes, na.rm = TRUE),
        sum_valid    = sum(valid_votes, na.rm = TRUE),
        across(starts_with("p_"), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    ## Compute Briefwahl residuals per Amt
    brief_alloc <- amt_totals |>
      inner_join(ag_sums, by = "amt_code") |>
      mutate(
        brief_voters  = amt_voters - sum_voters,
        brief_invalid = amt_invalid - sum_invalid,
        brief_valid   = amt_valid - sum_valid
      )
    for (ci in party_cols_idx) {
      brief_alloc[[paste0("brief_p_", ci)]] <-
        brief_alloc[[paste0("amt_p_", ci)]] - brief_alloc[[paste0("p_", ci)]]
    }

    ## Each Amt's Briefwahl residual goes to its Gemeinden by eligible voters
    ## (no Wahlschein counts in the source), through allocate_pooled_counts()
    ## since October 2026: flagged and handed out exactly (before: round() per
    ## Gemeinde, no flag).
    pool14 <- brief_alloc |> select(amt_code, starts_with("brief_"))
    names(pool14) <- sub("^brief_", "", names(pool14))
    pool14 <- pool14 |>
      rename(pool_code = amt_code, number_voters = voters,
             invalid_votes = invalid, valid_votes = valid)
    alloc_cols14 <- c("number_voters", "invalid_votes", "valid_votes",
                      paste0("p_", party_cols_idx))
    ag_final <- tibble::as_tibble(allocate_pooled_counts(
      as.data.frame(ag_result), as.data.frame(pool14), alloc_cols14,
      label = "BB 2014 Amt-Briefwahl",
      members = split(ag_result$ags, ag_result$amt_code))) |>
      select(-amt_code)

    ## --- Combine amtsfrei + amtsangehörig ---
    result <- bind_rows(af_result, ag_final)

    ## --- Add kfS from existing API data ---
    existing <- readRDS("data/state_elections/final/_old_regionalstatistik/state_unharm.rds")
    kfs_2014 <- existing |>
      filter(state == "12", election_year == 2014,
             ags %in% c("12051000", "12052000", "12053000", "12054000"))
    if (nrow(kfs_2014) == 4) {
      cat("  Adding 4 kfS from existing API data\n")
      ## kfs_2014 already has shares (no number_voters/invalid_votes in API data)
      ## Reconstruct: number_voters ≈ valid_votes / (1 - invalid_share)
      ## Since we don't know exact invalid votes, approximate:
      ## number_voters ≈ eligible_voters * turnout
      kfs_rows <- kfs_2014 |>
        mutate(
          number_voters = round(eligible_voters * turnout),
          invalid_votes = number_voters - valid_votes,
          invalid_votes = pmax(invalid_votes, 0)
        ) |>
        select(ags, eligible_voters, number_voters, invalid_votes, valid_votes,
               cdu, spd, linke_pds, gruene, fdp, afd, other, turnout)
    }

    ## Map ALL party columns using normalise_party
    pcol_map <- list()
    for (ci in party_cols_idx) {
      pname <- r7[ci]
      if (is.na(pname)) pname <- r8[ci]
      if (is.na(pname)) next
      pname_clean <- gsub("\r?\n", " ", trimws(pname))
      pname_clean <- gsub("\\s+", " ", pname_clean)
      if (pname_clean == "") next
      pcol_map[[paste0("p_", ci)]] <- normalise_party(pname_clean)
    }

    ## Compute mapped party counts
    for (pcol in names(pcol_map)) {
      std_name <- pcol_map[[pcol]]
      if (pcol %in% names(result)) {
        result[[paste0(std_name, "_n")]] <- result[[pcol]]
      }
    }

    mapped_n_cols <- paste0(unique(unlist(pcol_map)), "_n")
    mapped_n_cols <- mapped_n_cols[mapped_n_cols %in% names(result)]
    result <- result |>
      mutate(
        other_n = valid_votes - rowSums(across(all_of(mapped_n_cols)), na.rm = TRUE),
        other_n = pmax(other_n, 0, na.rm = TRUE)
      )

    ## Convert counts to shares
    result <- result |>
      mutate(
        election_year = as.integer(2014),
        state = "12",
        election_date = as.Date(bb_dates["2014"]),
        turnout = number_voters / eligible_voters
      )
    for (std_name in c(unique(unlist(pcol_map)), "other")) {
      ncol_name <- paste0(std_name, "_n")
      if (ncol_name %in% names(result)) {
        result[[std_name]] <- result[[ncol_name]] / result$valid_votes
      }
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-starts_with("p_"), -ends_with("_n"))

    ## Append kfS
    if (nrow(kfs_2014) == 4) {
      result <- bind_rows(result, kfs_rows |>
        mutate(election_year = 2014L, state = "12",
               election_date = as.Date(bb_dates["2014"]),
               cdu_csu = cdu))
    }

  } else if (yr == "2019") {
    ## ==================================================================
    ## 2019: Sheet "Brandenburg_Landtagswahl_A_2" (Zweistimme)
    ## Row types identified by col3 (Gebiet): amtsfreie Gemeinde,
    ##   amtsangehörige Gemeinde, kreisefreie Stadt, Amt
    ## ARS in col2 (8-digit or "XXXXXXXX XX" with space for amtsangehörig)
    ## Party columns: alternating count/% starting at col 13
    ## ==================================================================
    raw <- read_excel(fpath, sheet = "Brandenburg_Landtagswahl_A_2",
                      col_names = FALSE, col_types = "text")
    cnames <- names(raw)
    r1 <- as.character(raw[1, ])  # Main header
    r2 <- as.character(raw[2, ])  # Sub-header (Anzahl/%)

    ## Identify municipality + kfS rows
    gem_types <- c("amtsfreie Gemeinde", "amtsangehörige Gemeinde",
                   "kreisefreie Stadt")
    gem <- raw[3:nrow(raw), ] |>
      filter(.data[[cnames[3]]] %in% gem_types)

    ## Construct AGS: first 8 digits of col2 (remove spaces)
    ars_clean <- gsub(" ", "", gem[[cnames[2]]])
    ags_vec <- substr(ars_clean, 1, 8)

    ## Party count columns: odd-positioned from 13 (13=SPD count, 14=SPD%,
    ##   15=CDU count, 16=CDU%, ...)
    ## col 7 = Wahlberechtigte A2 (Wahlschein holders): the weight for the
    ## Amt-level postal votes below, as in the federal data
    stopifnot(identical(trimws(r1[7]), "Wahlberechtigte A2"))
    result <- tibble(
      ags = ags_vec,
      eligible_voters = safe_num(gem[[cnames[5]]]),
      number_voters   = safe_num(gem[[cnames[9]]]),
      invalid_votes   = safe_num(gem[[cnames[11]]]),
      valid_votes     = safe_num(gem[[cnames[12]]]),
      pool_weight     = safe_num(gem[[cnames[7]]])
    )

    ## Extract party count columns (odd cols: 13, 15, 17, ...)
    party_count_cols <- seq(13, ncol(raw), by = 2)
    party_count_cols <- party_count_cols[party_count_cols <= ncol(raw)]
    for (ci in party_count_cols) {
      if (!is.na(r1[ci])) {
        result[[paste0("p_", ci)]] <- safe_num(gem[[cnames[ci]]])
      }
    }

    ## Map ALL party columns using normalise_party
    pcol_map <- list()
    for (ci in party_count_cols) {
      pname <- r1[ci]
      if (is.na(pname)) next
      pname_clean <- gsub("\r?\n", " ", trimws(pname))
      pname_clean <- gsub("\\s+", " ", pname_clean)
      if (pname_clean == "") next
      pcol_map[[paste0("p_", ci)]] <- normalise_party(pname_clean)
    }

    ## Handle Amt-level Briefwahl.
    ## In the 2019 workbook the "Amt" rows are NOT aggregates of their member
    ## Gemeinden: they carry Wahlberechtigte = 0 and hold ONLY the postal votes
    ## counted centrally for the Amt (35,999 voters statewide). The old code
    ## looked for rows whose type column equalled exactly "Amt", but the column
    ## reads "Amt 5101" etc., so it matched nothing and the block never ran --
    ## which is why Brandenburg 2019 was 2.8% short of the official turnout.
    ## Match on the prefix and allocate the Amt rows straight through, without
    ## subtracting the member Gemeinden (that residual logic belongs to the
    ## workbooks where the Amt row IS the total).
    ## NB: no "\\b" here -- R's default TRE engine does not honour word
    ## boundaries reliably, and "^Amt\\b" silently matched nothing. The only
    ## row types starting with a capital A are the Amt rows ("Amt 5101"); the
    ## Gemeinde types are lower-case ("amtsfreie"/"amtsangehörige Gemeinde").
    amt_rows <- raw[3:nrow(raw), ] |> filter(grepl("^Amt", .data[[cnames[3]]]))
    ag_rows <- raw[3:nrow(raw), ] |>
      filter(grepl("^amtsangeh", .data[[cnames[3]]]))

    if (nrow(amt_rows) > 0 && nrow(ag_rows) > 0) {
      amt_ev <- safe_num(amt_rows[[cnames[5]]])
      if (any(amt_ev > 0, na.rm = TRUE)) {
        stop("BB 2019: Amt rows report eligible voters - they are totals, not a ",
             "pure Briefwahl residual, so allocating them straight through would ",
             "double-count. Re-check the workbook layout.")
      }
      ## The Amt is keyed by Kreis + Amt number, not by a shared ARS prefix:
      ## the Amt row reads "12060000 03" (Kreis code + Amt no.) while its member
      ## Gemeinde reads "12060024 03" (own AGS + the same Amt no.). Join on
      ## Kreis(5) + Amt no.(2); keying on the first 10 characters matches nothing.
      bb19_amt_key <- function(x) {
        x <- gsub(" ", "", x)
        paste0(substr(x, 1, 5), substr(x, 9, 10))
      }
      amt_key <- bb19_amt_key(amt_rows[[cnames[2]]])
      bpool <- tibble(pool_code = amt_key,
                      number_voters = safe_num(amt_rows[[cnames[9]]]),
                      invalid_votes = safe_num(amt_rows[[cnames[11]]]),
                      valid_votes   = safe_num(amt_rows[[cnames[12]]]))
      for (ci in party_count_cols) {
        if (paste0("p_", ci) %in% names(result)) {
          bpool[[paste0("p_", ci)]] <- safe_num(amt_rows[[cnames[ci]]])
        }
      }
      ag_ars <- gsub(" ", "", ag_rows[[cnames[2]]])
      amt_members <- split(substr(ag_ars, 1, 8), bb19_amt_key(ag_rows[[cnames[2]]]))
      if (!all(amt_key %in% names(amt_members))) {
        stop("BB 2019: ", sum(!amt_key %in% names(amt_members)),
             " Amt row(s) match no amtsangehoerige Gemeinde - check the ARS key")
      }
      bcols <- intersect(names(bpool), names(result))
      bcols <- setdiff(bcols, c("pool_code", "eligible_voters"))
      result <- tibble::as_tibble(allocate_pooled_counts(
        as.data.frame(result), as.data.frame(bpool), bcols,
        label = "BB 2019 Amt-Briefwahl", members = amt_members))
    }
    result$pool_weight <- NULL

    ## Map party columns and compute "other"
    for (pcol in names(pcol_map)) {
      std_name <- pcol_map[[pcol]]
      if (pcol %in% names(result)) {
        result[[paste0(std_name, "_n")]] <- result[[pcol]]
      }
    }

    mapped_n_cols <- paste0(unique(unlist(pcol_map)), "_n")
    mapped_n_cols <- mapped_n_cols[mapped_n_cols %in% names(result)]
    result <- result |>
      mutate(
        other_n = valid_votes - rowSums(across(all_of(mapped_n_cols)), na.rm = TRUE),
        other_n = pmax(other_n, 0, na.rm = TRUE)
      )

    ## Aggregate any duplicates (shouldn't be any, but safety)
    count_cols <- c(mapped_n_cols, "other_n")
    result <- result |>
      group_by(ags) |>
      summarise(
        eligible_voters = sum(eligible_voters, na.rm = TRUE),
        number_voters   = sum(number_voters, na.rm = TRUE),
        invalid_votes   = sum(invalid_votes, na.rm = TRUE),
        valid_votes     = sum(valid_votes, na.rm = TRUE),
        across(all_of(count_cols), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    ## Convert to shares
    result <- result |>
      mutate(
        election_year = as.integer(2019),
        state = "12",
        election_date = as.Date(bb_dates["2019"]),
        turnout = number_voters / eligible_voters
      )
    for (std_name in c(unique(unlist(pcol_map)), "other")) {
      ncol_name <- paste0(std_name, "_n")
      if (ncol_name %in% names(result)) {
        result[[std_name]] <- result[[ncol_name]] / result$valid_votes
      }
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-starts_with("p_"), -ends_with("_n"))

  } else if (yr == "2024") {
    ## ==================================================================
    ## 2024: Adapted from 03_state_2022-24.R (lines 1527-1695)
    ## Sheet 4 = Zweitstimme, polling-district level with W/B flag
    ## 12-digit ARS → AGS, Amt-level Briefwahl allocation
    ## ==================================================================
    raw24 <- read_excel(fpath, sheet = 4) |> janitor::clean_names()

    bb24_party_cols <- c("spd", "af_d", "cdu", "grune_b_90", "die_linke",
                         "bvb_freie_wahler", "fdp", "tierschutzpartei",
                         "plus", "bsw", "iii_weg", "dkp", "dlw", "wu")

    raw24 <- raw24 |>
      mutate(across(c(wahlberechtigte_insgesamt, wahlende, gultige_stimmen,
                      ungultige_stimmen, all_of(bb24_party_cols)), as.numeric))

    ## Separate rows with valid Gemeinde vs Amt-level Briefwahl
    bb24_with_gem <- raw24 |>
      filter(!is.na(gemeindenummer) & gemeindenummer != "keine Gemeinde") |>
      mutate(ags = paste0(substr(ars, 1, 5), substr(ars, 10, 12)))

    ## Aggregate to municipality (combine W + B rows)
    bb24_agg <- bb24_with_gem |>
      group_by(ags) |>
      summarize(
        eligible_voters = sum(wahlberechtigte_insgesamt, na.rm = TRUE),
        number_voters   = sum(wahlende, na.rm = TRUE),
        valid_votes     = sum(gultige_stimmen, na.rm = TRUE),
        invalid_votes   = sum(ungultige_stimmen, na.rm = TRUE),
        across(all_of(bb24_party_cols), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    ## Handle Amt-level Briefwahl allocation
    bb24_no_gem <- raw24 |> filter(gemeindenummer == "keine Gemeinde")

    if (nrow(bb24_no_gem) > 0) {
      cat("  Amt-level Briefwahl rows:", nrow(bb24_no_gem), "\n")

      bb24_amt_brief <- bb24_no_gem |>
        mutate(amt_id = paste0(substr(ars, 1, 5), substr(ars, 6, 9))) |>
        group_by(amt_id) |>
        summarize(
          across(c(wahlende, gultige_stimmen, ungultige_stimmen,
                   all_of(bb24_party_cols)),
                 ~ sum(.x, na.rm = TRUE)),
          .groups = "drop"
        )

      ## Each Amt's Briefwahl goes to its Gemeinden by eligible voters (no
      ## Wahlschein counts in the source), through allocate_pooled_counts()
      ## since October 2026: flagged and handed out exactly (before: round()
      ## per Gemeinde, no flag).
      bb24_members <- bb24_with_gem |>
        mutate(amt_id = paste0(substr(ars, 1, 5), substr(ars, 6, 9))) |>
        distinct(amt_id, ags)
      pool24 <- bb24_amt_brief |>
        rename(pool_code = amt_id, number_voters = wahlende,
               valid_votes = gultige_stimmen, invalid_votes = ungultige_stimmen)
      bb24_agg <- tibble::as_tibble(allocate_pooled_counts(
        as.data.frame(bb24_agg), as.data.frame(pool24),
        c("number_voters", "invalid_votes", "valid_votes", bb24_party_cols),
        label = "BB 2024 Amt-Briefwahl",
        members = split(bb24_members$ags, bb24_members$amt_id)))
    }

    ## Rename janitor-cleaned names to normalised names
    ## bb24_party_cols from janitor: spd, af_d, cdu, grune_b_90, die_linke,
    ##   bvb_freie_wahler, fdp, tierschutzpartei, plus, bsw, iii_weg, dkp, dlw, wu
    bb24_rename <- c(
      "af_d" = "afd", "grune_b_90" = "gruene", "die_linke" = "linke_pds",
      "bvb_freie_wahler" = "freie_wahler", "tierschutzpartei" = "tierschutz",
      "iii_weg" = "iii_weg", "wu" = "werteunion", "dlw" = "dlw"
    )
    for (old_name in names(bb24_rename)) {
      if (old_name %in% names(bb24_agg)) {
        names(bb24_agg)[names(bb24_agg) == old_name] <- bb24_rename[old_name]
      }
    }

    result <- bb24_agg |>
      mutate(
        election_year = as.integer(2024),
        state = "12",
        election_date = as.Date(bb_dates["2024"])
      )

    ## Identify all party columns (everything except meta)
    all_party_names_24 <- setdiff(
      names(result),
      c("ags", "election_year", "state", "election_date",
        "eligible_voters", "number_voters", "valid_votes", "invalid_votes")
    )

    ## Compute "other" as residual
    party_sum <- rowSums(result[, all_party_names_24], na.rm = TRUE)
    result$other_n <- pmax(result$valid_votes - party_sum, 0, na.rm = TRUE)

    ## Convert all party columns to shares
    result <- result |> mutate(turnout = number_voters / eligible_voters)
    for (p in all_party_names_24) {
      result[[p]] <- result[[p]] / result$valid_votes
    }
    result$other <- result$other_n / result$valid_votes
    result$cdu_csu <- result$cdu
    result <- result |> select(-other_n)
  }

  ## --- Standardise and validate ---
  result <- standardise(result)
  n_muni <- nrow(result)
  total_eligible <- sum(result$eligible_voters, na.rm = TRUE)
  cat("  BB", yr, ":", n_muni, "municipalities,",
      format(total_eligible, big.mark = ","), "eligible voters\n")

  ## Check for duplicate AGS
  dups <- result |> group_by(ags) |> filter(n() > 1)
  if (nrow(dups) > 0) {
    cat("  WARNING:", nrow(dups), "duplicate AGS rows!\n")
  }

  bb_results[[yr]] <- result
}

all_states[["bb"]] <- bind_rows(bb_results)
cat("Brandenburg total:", nrow(all_states[["bb"]]), "rows\n\n")


###############################################################################
####        Mecklenburg-Vorpommern (state code 13, 1990-2026)              ####
###############################################################################

cat("=== Mecklenburg-Vorpommern ===\n")
mv_raw_path <- file.path(raw_path, "Mecklenburg-Vorpommern")

mv_dates <- c(
  "1990" = "1990-10-14",
  "1994" = "1994-10-16",
  "1998" = "1998-09-27",
  "2002" = "2002-09-22",
  "2006" = "2006-09-17",
  "2011" = "2011-09-04",
  "2016" = "2016-09-04",
  "2021" = "2021-09-26"
)

mv_files <- c(
  "1990" = "Mecklenburg-Vorpommern_1990_Landtagswahl.xls",
  "1994" = "Mecklenburg-Vorpommern_1994_Landtagswahl.xls",
  "1998" = "Mecklenburg-Vorpommern_1998_Landtagswahl.xls",
  "2002" = "Mecklenburg-Vorpommern_2002_Landtagswahl.xls",
  "2006" = "Mecklenburg-Vorpommern_2006_Landtagswahl.csv",
  "2011" = "Mecklenburg-Vorpommern_2011_Landtagswahl.xls",
  "2016" = "Mecklenburg-Vorpommern_2021_2016_Landtagswahl.xlsx"
)

## Party mappings per year (Zweitstimmen column names → standard names)
mv_party_map <- list(
  "1990" = list(
    cols = 8:22,  # party columns in data
    names = c("CDU", "SPD", "LL_PDS", "FDP", "B90", "CSU", "DBU", "DSU",
              "GRÜNE", "FABU", "LVP", "NPD", "Forum", "GRAUE", "REP"),
    map = c("CDU" = "cdu", "SPD" = "spd", "LL_PDS" = "linke_pds",
            "FDP" = "fdp", "B90" = "gruene", "GRÜNE" = "gruene")
  ),
  "1994" = list(
    # ZS party cols 28-40 (row 7 labels)
    cols = 28:40,
    names = c("CDU", "SPD", "PDS", "F.D.P.", "GRÜNE", "BUMV", "GRAUE",
              "NATUR", "REP", "NPD", "Norddt.", "PBC", "PASS"),
    map = c("CDU" = "cdu", "SPD" = "spd", "PDS" = "linke_pds",
            "F.D.P." = "fdp", "GRÜNE" = "gruene")
  ),
  "1998" = list(
    # ZS party cols 28-40 (row 7 labels)
    cols = 28:40,
    names = c("CDU", "SPD", "PDS", "BFB", "GRÜNE", "DVU", "GRAUE",
              "REP", "F.D.P.", "Pro DM", "NPD", "PBC", "AB 2000"),
    map = c("CDU" = "cdu", "SPD" = "spd", "PDS" = "linke_pds",
            "F.D.P." = "fdp", "GRÜNE" = "gruene")
  ),
  "2002" = list(
    # ZS party cols 25-38 (row 6 labels)
    cols = 25:38,
    names = c("SPD", "CDU", "PDS", "GRÜNE", "FDP", "NPD", "REP",
              "GRAUE", "PBC", "BMV", "SPASSPARTEI", "Schill", "SLP", "V.P.M.V."),
    map = c("CDU" = "cdu", "SPD" = "spd", "PDS" = "linke_pds",
            "FDP" = "fdp", "GRÜNE" = "gruene")
  ),
  "2011" = list(
    # ZS party cols 35-50 (row 7 labels)
    cols = 35:50,
    names = c("SPD", "CDU", "DIE LINKE", "FDP", "NPD", "GRÜNE",
              "FAMILIE", "PBC", "AB", "APD", "AUF", "REP",
              "FREIE WÄHLER", "ödp", "Die PARTEI", "PIRATEN"),
    map = c("CDU" = "cdu", "SPD" = "spd", "DIE LINKE" = "linke_pds",
            "FDP" = "fdp", "GRÜNE" = "gruene")
  )
)

mv_results <- list()

## MV pools postal votes in Briefwahlbezirke of the Kreis (1994, 1998) or of the
## Amt (2002-2021), published as rows without an electorate. They go to the
## member Gemeinden through allocate_pooled_counts(): weighted by Wahlschein
## holders (A2) where the source reports them (1994, 1998, 2011), else by
## eligible voters; integer counts, every pool handed out exactly, and
## flag_postal_allocated set on the receivers. Until October 2026 each year had
## a loop of its own: fractional counts (1994-2011), per-Gemeinde rounding that
## lost 13 valid votes in 2016 and 11 in 2021, a cap of voters at the electorate
## (which never bound), and no flag on any MV row.
mv_allocate_postal <- function(gem, pool, members, cols, yr, weight_label = NULL) {
  member_ags <- unlist(lapply(members, function(m) if (is.numeric(m)) names(m) else m))
  stopifnot(!anyDuplicated(names(members)),
            setequal(unique(pool$pool_code), names(members)),
            all(lengths(members) > 0), all(member_ags %in% gem$ags))
  out <- allocate_pooled_counts(as.data.frame(gem), as.data.frame(pool), cols,
                                label = paste("MV", yr, "Briefwahl"),
                                members = members, weight_label = weight_label)
  tibble::as_tibble(out)
}

for (yr in names(mv_dates)) {
  ## 2021 is handled together with 2016 from the same combined file
  if (yr == "2021") next
  cat("Processing MV", yr, "...\n")

  if (yr == "1990") {
    ## ==================================================================
    ## 1990: Sheet LW90-GEM — municipality-level Zweitstimmen
    ## "ohne Briefwahl" (Gebietsstand Oktober 1994)
    ## Col 2 = AGS (8-digit), Col 4 = eligible, Col 5 = voters,
    ## Col 6 = invalid ZS, Col 7 = valid ZS, Cols 8-22 = parties
    ## Data starts row 6
    ## ==================================================================
    fpath <- file.path(mv_raw_path, mv_files[["1990"]])
    raw <- read_excel(fpath, sheet = "LW90-GEM", col_names = FALSE,
                      col_types = "text")
    cnames <- names(raw)

    ## Extract data rows (6 to end), filtering for valid AGS
    data_rows <- raw[6:nrow(raw), ]
    ags_vec <- data_rows[[cnames[2]]]
    valid_rows <- !is.na(ags_vec) & grepl("^13", ags_vec) & nchar(ags_vec) == 8
    data_rows <- data_rows[valid_rows, ]

    pmap <- mv_party_map[["1990"]]
    result <- tibble(
      ags = data_rows[[cnames[2]]],
      eligible_voters = safe_num(data_rows[[cnames[4]]]),
      number_voters   = safe_num(data_rows[[cnames[5]]]),
      invalid_votes   = safe_num(data_rows[[cnames[6]]]),
      valid_votes     = safe_num(data_rows[[cnames[7]]])
    )

    ## Extract party counts
    for (i in seq_along(pmap$cols)) {
      ci <- pmap$cols[i]
      pname <- pmap$names[i]
      result[[paste0("p_", pname)]] <- safe_num(data_rows[[cnames[ci]]])
    }

    ## Map ALL parties to standard names using normalise_party
    mapped_cols <- list()
    for (pname in pmap$names) {
      std <- normalise_party(pname)
      ncol_name <- paste0(std, "_n")
      pcol_name <- paste0("p_", pname)
      if (ncol_name %in% names(result)) {
        result[[ncol_name]] <- result[[ncol_name]] + coalesce(result[[pcol_name]], 0)
      } else {
        result[[ncol_name]] <- result[[pcol_name]]
      }
      mapped_cols[[ncol_name]] <- TRUE
    }

    mapped_n_cols <- names(mapped_cols)
    result$other_n <- result$valid_votes -
      rowSums(result[, mapped_n_cols], na.rm = TRUE)
    result$other_n <- pmax(result$other_n, 0, na.rm = TRUE)

    ## Convert to shares
    result <- result |>
      mutate(
        election_year = 1990L,
        state = "13",
        election_date = as.Date(mv_dates["1990"]),
        turnout = number_voters / eligible_voters
      )
    all_std_names <- unique(sapply(pmap$names, normalise_party))
    for (std_name in c(all_std_names, "other")) {
      ncol_name <- paste0(std_name, "_n")
      if (ncol_name %in% names(result)) {
        result[[std_name]] <- result[[ncol_name]] / result$valid_votes
      }
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-starts_with("p_"), -ends_with("_n"))

  } else if (yr %in% c("1994", "1998")) {
    ## ==================================================================
    ## 1994/1998: Wahlbezirk-level data with Erst+Zweitstimmen
    ## AGS in col 2, WBZ in col 3
    ## 1994: eligible=col7, voters=col8, ZS invalid=col26, valid=col27,
    ##        parties=cols28-40, data starts row 10
    ## 1998: eligible=col7, voters=col8, ZS invalid=col26, valid=col27,
    ##        parties=cols28-40, data starts row 10
    ## ==================================================================
    fpath <- file.path(mv_raw_path, mv_files[[yr]])
    if (yr == "1994") {
      raw <- read_excel(fpath, sheet = 1, col_names = FALSE,
                        col_types = "text")
    } else {
      raw <- read_excel(fpath, sheet = "B724W 199801", col_names = FALSE,
                        col_types = "text")
    }
    cnames <- names(raw)
    data_start <- 10

    ## Filter to rows with valid AGS in col 2
    data_rows <- raw[data_start:nrow(raw), ]
    ags_vec <- data_rows[[cnames[2]]]
    valid_rows <- !is.na(ags_vec) & grepl("^13", ags_vec) & nchar(ags_vec) == 8
    data_rows <- data_rows[valid_rows, ]

    pmap <- mv_party_map[[yr]]

    ## Build WBZ-level tibble
    wbz <- tibble(
      ags = data_rows[[cnames[2]]],
      wk  = trimws(data_rows[[cnames[1]]]),                 # Landtagswahlkreis
      eligible_voters = safe_num(data_rows[[cnames[7]]]),
      pool_weight     = safe_num(data_rows[[cnames[5]]]),   # A2: Wahlschein holders
      number_voters   = safe_num(data_rows[[cnames[8]]]),
      invalid_votes   = safe_num(data_rows[[cnames[26]]]),
      valid_votes     = safe_num(data_rows[[cnames[27]]])
    )

    for (i in seq_along(pmap$cols)) {
      ci <- pmap$cols[i]
      wbz[[paste0("p_", i)]] <- safe_num(data_rows[[cnames[ci]]])
    }

    ## Map ALL parties using normalise_party
    pcol_map <- list()
    for (i in seq_along(pmap$names)) {
      pcol_map[[paste0("p_", i)]] <- normalise_party(pmap$names[i])
    }

    ## Briefwahl: each Kreis books its Briefwahlbezirke on a code with suffix
    ## "249" and no electorate, one or more per Landtagswahlkreis. A
    ## Briefwahlbezirk counts one Wahlkreis's ballots, so it serves the Gemeinde
    ## parts in that Wahlkreis that have no Briefwahlbezirk of their own, across
    ## the Kreis line where a Gemeinde's own Kreis has no pool there: Stralsund's
    ## part of Wahlkreis 25 votes by post in Nordvorpommern's pool (1994: 2,884
    ## postal voters for 1,057 Wahlschein holders in Nordvorpommern's own part).
    ## Each part weighs with its Wahlschein holders (A2). Until October 2026 the
    ## pools went Kreis-wide, so Stralsund lost about 1,900 postal voters.
    count_cols <- grep("^p_", names(wbz), value = TRUE)
    is_pool_wbz <- substr(wbz$ags, 6, 8) == "249" & wbz$eligible_voters %in% 0
    own_brief <- unique(paste(wbz$ags, wbz$wk)[!is_pool_wbz & wbz$eligible_voters %in% 0])
    mv_parts <- wbz[!is_pool_wbz, ] |>
      group_by(ags, wk) |>
      summarise(a2 = sum(pool_weight, na.rm = TRUE),
                ev = sum(eligible_voters, na.rm = TRUE), .groups = "drop") |>
      filter(ev > 0, !paste(ags, wk) %in% own_brief) |>
      mutate(kreis = substr(ags, 1, 5))
    mv_pools <- wbz[is_pool_wbz, ] |>
      group_by(ags, wk) |>
      summarise(across(c(number_voters, invalid_votes, valid_votes, all_of(count_cols)),
                       ~ sum(.x, na.rm = TRUE)), .groups = "drop") |>
      mutate(kreis = substr(ags, 1, 5), pool_code = paste(ags, wk))
    ## A part goes to its own Kreis's pool in its Wahlkreis, else to the one
    ## pool of another Kreis there.
    mv_parts$pool_code <- NA_character_
    for (r in seq_len(nrow(mv_parts))) {
      cand <- mv_pools[mv_pools$wk == mv_parts$wk[r], ]
      own <- cand$pool_code[cand$kreis == mv_parts$kreis[r]]
      if (length(own) == 1) mv_parts$pool_code[r] <- own
      else if (length(own) == 0 && nrow(cand) == 1) mv_parts$pool_code[r] <- cand$pool_code
      else if (nrow(cand) > 1) stop("MV ", yr, ": ambiguous postal pool for ", mv_parts$ags[r],
                                    " in Wahlkreis ", mv_parts$wk[r])
    }
    stopifnot(all(mv_pools$pool_code %in% mv_parts$pool_code))
    cat(sprintf(" (%d Gemeinde parts in a Wahlkreis without any postal pool)",
                sum(is.na(mv_parts$pool_code))))
    mv_members <- lapply(setNames(nm = mv_pools$pool_code), function(pc) {
      p <- mv_parts[mv_parts$pool_code %in% pc, ]
      w <- if (sum(p$a2) > 0) p$a2 else p$ev
      tapply(w, p$ags, sum)
    })
    mv_members <- lapply(mv_members, function(m) setNames(as.numeric(m), names(m)))

    ## Aggregate WBZ → Gemeinde (pool rows apart)
    result <- wbz[!is_pool_wbz, ] |>
      group_by(ags) |>
      summarise(
        eligible_voters = sum(eligible_voters, na.rm = TRUE),
        pool_weight     = sum(pool_weight, na.rm = TRUE),
        number_voters   = sum(number_voters, na.rm = TRUE),
        invalid_votes   = sum(invalid_votes, na.rm = TRUE),
        valid_votes     = sum(valid_votes, na.rm = TRUE),
        across(all_of(count_cols), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    if (nrow(mv_pools) > 0) {
      vote_cols <- c("number_voters", "invalid_votes", "valid_votes", count_cols)
      vote_cols <- intersect(vote_cols, names(result))
      result <- mv_allocate_postal(result, mv_pools, mv_members, vote_cols, yr,
                                   weight_label = "Wahlschein holders (A2) of the Gemeinde part in the Wahlkreis")
      cat(sprintf(" (allocated %d Kreis x Wahlkreis Brief pools)", nrow(mv_pools)))
    }
    result <- result |> select(-pool_weight)

    ## Rename party columns to standard names
    for (pcol in names(pcol_map)) {
      std_name <- pcol_map[[pcol]]
      ncol_name <- paste0(std_name, "_n")
      if (ncol_name %in% names(result)) {
        result[[ncol_name]] <- result[[ncol_name]] + coalesce(result[[pcol]], 0)
      } else {
        result[[ncol_name]] <- result[[pcol]]
      }
    }

    mapped_n_cols <- paste0(unique(unlist(pcol_map)), "_n")
    mapped_n_cols <- mapped_n_cols[mapped_n_cols %in% names(result)]
    result$other_n <- result$valid_votes -
      rowSums(result[, mapped_n_cols], na.rm = TRUE)
    result$other_n <- pmax(result$other_n, 0, na.rm = TRUE)

    ## Convert to shares
    result <- result |>
      mutate(
        election_year = as.integer(yr),
        state = "13",
        election_date = as.Date(mv_dates[yr]),
        turnout = number_voters / eligible_voters
      )
    for (std_name in c(unique(unlist(pcol_map)), "other")) {
      ncol_name <- paste0(std_name, "_n")
      if (ncol_name %in% names(result)) {
        result[[std_name]] <- result[[ncol_name]] / result$valid_votes
      }
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-starts_with("p_"), -ends_with("_n"))

  } else if (yr == "2002") {
    ## ==================================================================
    ## 2002: Wahlbezirk-level, sheet "B724W 200201"
    ## AGS in col 2, data starts row 8
    ## eligible=col4, voters=col5, ZS invalid=col23, valid=col24,
    ## parties=cols 25-38
    ## ==================================================================
    fpath <- file.path(mv_raw_path, mv_files[["2002"]])
    raw <- read_excel(fpath, sheet = "B724W 200201", col_names = FALSE,
                      col_types = "text")
    cnames <- names(raw)

    data_rows <- raw[8:nrow(raw), ]
    ags_vec <- data_rows[[cnames[2]]]
    valid_rows <- !is.na(ags_vec) & grepl("^13", ags_vec) & nchar(ags_vec) == 8
    data_rows <- data_rows[valid_rows, ]

    pmap <- mv_party_map[["2002"]]

    wbz <- tibble(
      ags = data_rows[[cnames[2]]],
      wbz_nr = data_rows[[cnames[3]]],
      eligible_voters = safe_num(data_rows[[cnames[4]]]),
      number_voters   = safe_num(data_rows[[cnames[5]]]),
      invalid_votes   = safe_num(data_rows[[cnames[23]]]),
      valid_votes     = safe_num(data_rows[[cnames[24]]])
    )

    for (i in seq_along(pmap$cols)) {
      ci <- pmap$cols[i]
      wbz[[paste0("p_", i)]] <- safe_num(data_rows[[cnames[ci]]])
    }

    ## Map ALL parties using normalise_party
    pcol_map <- list()
    for (i in seq_along(pmap$names)) {
      pcol_map[[paste0("p_", i)]] <- normalise_party(pmap$names[i])
    }

    ## Separate Briefwahl WBZ (AGS suffix "249", EV=0) BEFORE aggregation
    ## In 2002, each Briefwahl WBZ corresponds to one Amt (117 WBZ = 117 Ämter).
    ## WBZ numbers (911,912,...) map positionally to GV Amt VB codes within each Kreis.
    count_cols <- grep("^p_", names(wbz), value = TRUE)
    is_brief_wbz <- substr(wbz$ags, 6, 8) == "249" & (is.na(wbz$eligible_voters) | wbz$eligible_voters == 0)
    brief_wbz <- wbz[is_brief_wbz, ]
    real_wbz <- wbz[!is_brief_wbz, ]
    own_brief_ags <- unique(real_wbz$ags[is.na(real_wbz$eligible_voters) | real_wbz$eligible_voters == 0])

    ## Aggregate regular WBZ → Gemeinde
    result <- real_wbz |>
      group_by(ags) |>
      summarise(
        eligible_voters = sum(eligible_voters, na.rm = TRUE),
        number_voters   = sum(number_voters, na.rm = TRUE),
        invalid_votes   = sum(invalid_votes, na.rm = TRUE),
        valid_votes     = sum(valid_votes, na.rm = TRUE),
        across(all_of(count_cols), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    ## Amt-level Briefwahl allocation using GV 2002
    if (nrow(brief_wbz) > 0) {
      mv_gv02 <- read_xlsx(
        "data/covars_municipality/raw/municipality_sizes/31122002_Auszug_GV.xlsx",
        sheet = 2, col_types = "text", skip = 4
      )
      ## Ämter (Satzart=50, Land=13, VB != 0000)
      mv02_amts <- mv_gv02[mv_gv02[[1]] == "50" & !is.na(mv_gv02[[1]]) &
                            mv_gv02[[3]] == "13" & !is.na(mv_gv02[[3]]) &
                            mv_gv02[[6]] != "0000", ]
      ## Member Gemeinden (Satzart=60, Land=13, VB != 0000)
      mv02_gems <- mv_gv02[mv_gv02[[1]] == "60" & !is.na(mv_gv02[[1]]) &
                            mv_gv02[[3]] == "13" & !is.na(mv_gv02[[3]]) &
                            mv_gv02[[6]] != "0000", ]
      gem_to_amt <- data.frame(
        gem_ags = paste0("130", mv02_gems[[5]], mv02_gems[[7]]),
        amt_vb = mv02_gems[[6]],
        amt_kreis = mv02_gems[[5]],
        stringsAsFactors = FALSE
      )

      ## Build WBZ→Amt mapping: within each Kreis, sort Brief WBZ by number and
      ## Ämter by VB code — they align positionally (verified: WBZ 911↔VB xx11, etc.)
      ## Aggregate Brief WBZ per (kreis, wbz_nr) first (some WBZ appear once already)
      brief_agg <- brief_wbz |>
        mutate(kreis = substr(ags, 4, 5)) |>
        group_by(kreis, wbz_nr) |>
        summarise(across(c(number_voters, invalid_votes, valid_votes, all_of(count_cols)),
                         ~ sum(.x, na.rm = TRUE)), .groups = "drop") |>
        arrange(kreis, wbz_nr)

      vote_cols <- c("number_voters", "invalid_votes", "valid_votes", count_cols)
      brief_agg$pool_code <- paste(brief_agg$kreis, brief_agg$wbz_nr, sep = "-")
      mv_members <- list()
      for (kr in unique(brief_agg$kreis)) {
        br_kr <- brief_agg[brief_agg$kreis == kr, ]
        kr_amts <- mv02_amts[mv02_amts[[5]] == kr, ]
        kr_amts <- kr_amts[order(kr_amts[[6]]), ]  # sort by VB
        if (nrow(br_kr) != nrow(kr_amts)) {
          cat(sprintf("  WARNING: Kreis %s Brief WBZ (%d) != Ämter (%d), falling back to Kreis-level\n",
                      kr, nrow(br_kr), nrow(kr_amts)))
          ## Fallback: every Brief WBZ of this Kreis goes to the entire Kreis
          for (pc in br_kr$pool_code)
            mv_members[[pc]] <- result$ags[substr(result$ags, 4, 5) == kr]
          next
        }
        ## Positional matching: i-th Brief WBZ → i-th Amt (sorted by VB). A
        ## Gemeinde with a Briefwahlbezirk of its own (Neukalen) counts its
        ## postal votes there and is no member of its Amt's pool.
        for (j in seq_len(nrow(br_kr))) {
          amt_vb <- kr_amts[[6]][j]
          members <- gem_to_amt[gem_to_amt$amt_vb == amt_vb & gem_to_amt$amt_kreis == kr, ]
          mv_members[[br_kr$pool_code[j]]] <- result$ags[result$ags %in% members$gem_ags &
                                                           !result$ags %in% own_brief_ags]
        }
      }
      result <- mv_allocate_postal(result, brief_agg, mv_members, vote_cols, "2002")
      cat(sprintf(" (allocated %d Amt-level Brief WBZ via GV 2002)", nrow(brief_agg)))
    }

    for (pcol in names(pcol_map)) {
      std_name <- pcol_map[[pcol]]
      ncol_name <- paste0(std_name, "_n")
      if (ncol_name %in% names(result)) {
        result[[ncol_name]] <- result[[ncol_name]] + coalesce(result[[pcol]], 0)
      } else {
        result[[ncol_name]] <- result[[pcol]]
      }
    }

    mapped_n_cols <- paste0(unique(unlist(pcol_map)), "_n")
    mapped_n_cols <- mapped_n_cols[mapped_n_cols %in% names(result)]
    result$other_n <- result$valid_votes -
      rowSums(result[, mapped_n_cols], na.rm = TRUE)
    result$other_n <- pmax(result$other_n, 0, na.rm = TRUE)

    result <- result |>
      mutate(
        election_year = 2002L,
        state = "13",
        election_date = as.Date(mv_dates["2002"]),
        turnout = number_voters / eligible_voters
      )
    for (std_name in c(unique(unlist(pcol_map)), "other")) {
      ncol_name <- paste0(std_name, "_n")
      if (ncol_name %in% names(result)) {
        result[[std_name]] <- result[[ncol_name]] / result$valid_votes
      }
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-starts_with("p_"), -ends_with("_n"))

  } else if (yr == "2006") {
    ## ==================================================================
    ## 2006: CSV semicolon-delimited, Latin-1 encoding
    ## Skip 4 header lines. Filter: Ausgabe=="A" & Erst-/Zweitstimme==2
    ## AGS in "Gemeinde" column, eligible in "Wahlberechtigte",
    ## voters in "Waehler", invalid in "ungueltige Stimmen",
    ## valid in "gueltige Stimmen"
    ## Party columns: SPD, CDU, Die Linke., FDP, GRÜNE, + others
    ## ==================================================================
    fpath <- file.path(mv_raw_path, mv_files[["2006"]])
    raw06 <- fread(fpath, encoding = "Latin-1", sep = ";", skip = 4,
                   header = TRUE, fill = TRUE)

    ## Filter to Zweitstimme + Absolute values
    zs06 <- raw06[Ausgabe == "A" & `Erst-/Zweitstimme` == 2]

    ## Extract meta columns
    result <- tibble(
      ags             = as.character(zs06$Gemeinde),
      eligible_voters = as.numeric(zs06$Wahlberechtigte),
      number_voters   = as.numeric(zs06$Waehler),
      invalid_votes   = as.numeric(zs06$`ungueltige Stimmen`),
      valid_votes     = as.numeric(zs06$`gueltige Stimmen`)
    )

    ## Extract ALL party columns dynamically
    skip_cols <- c("Ausgabe", "Kreis", "Kreisname", "Amt", "Amtsname",
                   "Gemeinde", "Gemeindename", "Wahlbezirke insg.",
                   "erf. Wahlbezirke", "Wahlberechtigte", "Waehler",
                   "Wahlbeteiligung", "Erst-/Zweitstimme",
                   "ungueltige Stimmen", "gueltige Stimmen")
    party_col_names <- setdiff(names(zs06), skip_cols)
    ## Remove any empty or V## columns at end
    party_col_names <- party_col_names[!grepl("^V\\d+$", party_col_names)]

    party_votes <- list()
    for (pcn in party_col_names) {
      std_name <- normalise_party(pcn)
      v <- as.numeric(zs06[[pcn]])
      if (std_name %in% names(party_votes)) {
        existing <- party_votes[[std_name]]; existing[is.na(existing)] <- 0
        v[is.na(v)] <- 0
        party_votes[[std_name]] <- existing + v
      } else {
        party_votes[[std_name]] <- v
      }
    }

    for (std_name in names(party_votes)) {
      result[[paste0(std_name, "_n")]] <- party_votes[[std_name]]
    }

    ## Filter to valid AGS
    result <- result |> filter(grepl("^13", ags) & nchar(ags) == 8)

    ## Briefwahl allocation: distribute Amt-level Briefwahl votes to municipalities
    ## The "Amt" column maps each AGS to its Amt, allowing proper allocation.
    amt_vec <- as.integer(zs06$Amt[match(result$ags, as.character(zs06$Gemeinde))])
    result$amt <- amt_vec
    is_brief <- result$eligible_voters == 0 & !is.na(result$valid_votes) & result$valid_votes > 0
    brief_rows <- result[is_brief, ]
    real_rows  <- result[!is_brief, ]

    if (nrow(brief_rows) > 0) {
      mapped_n_cols <- paste0(names(party_votes), "_n")
      vote_cols <- c("number_voters", "invalid_votes", "valid_votes", mapped_n_cols)
      vote_cols <- intersect(vote_cols, names(result))
      stopifnot(!anyNA(brief_rows$amt))
      brief_rows$pool_code <- paste0("amt", brief_rows$amt)
      mv_members <- lapply(setNames(nm = unique(brief_rows$pool_code)), function(pc)
        real_rows$ags[!is.na(real_rows$amt) & paste0("amt", real_rows$amt) == pc])
      result <- mv_allocate_postal(real_rows, brief_rows, mv_members, vote_cols, "2006")
      cat(sprintf(" (allocated %d Brief rows across %d Ämter)",
                  nrow(brief_rows), length(unique(brief_rows$amt))))
    }
    result <- result |> select(-amt)

    mapped_n_cols <- paste0(names(party_votes), "_n")
    result$other_n <- result$valid_votes -
      rowSums(result[, mapped_n_cols], na.rm = TRUE)
    result$other_n <- pmax(result$other_n, 0, na.rm = TRUE)

    result <- result |>
      mutate(
        election_year = 2006L,
        state = "13",
        election_date = as.Date(mv_dates["2006"]),
        turnout = number_voters / eligible_voters
      )
    for (std_name in c(names(party_votes), "other")) {
      result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-ends_with("_n"))

  } else if (yr == "2011") {
    ## ==================================================================
    ## 2011: Sheet "gem" — municipality-level (ohne Briefwahl for amtsangehörig)
    ## AGS in col 3, name in col 4, eligible in col 8
    ## voters in col 9, ZS invalid=col33, valid=col34, parties=cols 35-50
    ## Data starts row 10. Note: 884 unique AGS
    ## ==================================================================
    fpath <- file.path(mv_raw_path, mv_files[["2011"]])
    raw <- read_excel(fpath, sheet = "gem", col_names = FALSE,
                      col_types = "text")
    cnames <- names(raw)

    data_rows <- raw[10:nrow(raw), ]
    ags_vec <- data_rows[[cnames[3]]]
    valid_rows <- !is.na(ags_vec) & grepl("^13", ags_vec) & nchar(ags_vec) == 8
    data_rows <- data_rows[valid_rows, ]

    pmap <- mv_party_map[["2011"]]

    result <- tibble(
      ags = data_rows[[cnames[3]]],
      eligible_voters = safe_num(data_rows[[cnames[8]]]),
      pool_weight     = safe_num(data_rows[[cnames[6]]]),   # A2: Wahlschein holders
      number_voters   = safe_num(data_rows[[cnames[9]]]),
      invalid_votes   = safe_num(data_rows[[cnames[33]]]),
      valid_votes     = safe_num(data_rows[[cnames[34]]])
    )

    for (i in seq_along(pmap$cols)) {
      ci <- pmap$cols[i]
      result[[paste0("p_", i)]] <- safe_num(data_rows[[cnames[ci]]])
    }

    ## Briefwahl allocation: distribute Amt-level Briefwahl to member municipalities
    ## Briefwahl rows have EV=0 and AGS suffix 751-767; names start with "Briefwahl"
    result$mv_name <- data_rows[[cnames[4]]]
    p_cols <- grep("^p_", names(result), value = TRUE)
    is_brief <- result$eligible_voters == 0 &
      grepl("^Briefwahl", result$mv_name, ignore.case = TRUE)
    if (any(is_brief)) {
      ## Members: the source's own Amt code (column 2), which the Briefwahl rows
      ## carry too. Until October 2026 they came from the Gemeindeverzeichnis of
      ## 31.12.2013 by Amt name, which misses the Gemeinden merged between 2011
      ## and 2013: 36 of them got no postal votes and their Amt's others got
      ## theirs (Penzliner Land, Seenlandschaft Waren, ...).
      result$amt <- trimws(data_rows[[cnames[2]]])
      brief_rows <- result[is_brief, ]
      real_rows <- result[!is_brief, ]
      stopifnot(!anyDuplicated(paste(substr(brief_rows$ags, 1, 5), brief_rows$amt)),
                !anyNA(brief_rows$amt))

      vote_cols <- c("number_voters", "invalid_votes", "valid_votes", p_cols)
      vote_cols <- intersect(vote_cols, names(result))
      mv_members <- lapply(setNames(seq_len(nrow(brief_rows)), brief_rows$ags), function(k)
        real_rows$ags[real_rows$amt %in% brief_rows$amt[k] &
                        substr(real_rows$ags, 1, 5) == substr(brief_rows$ags[k], 1, 5)])
      if (any(lengths(mv_members) == 0))
        stop("MV 2011 postal total has no recipient municipalities: ",
             paste(brief_rows$mv_name[lengths(mv_members) == 0], collapse = ", "))
      result <- mv_allocate_postal(real_rows, rename(brief_rows, pool_code = ags),
                                   mv_members, vote_cols, "2011")
      cat(sprintf(" (allocated %d Amt-level Brief rows by the source's Amt code)",
                  length(mv_members)))
    }
    result <- result |> select(-mv_name, -pool_weight, -any_of("amt"))

    ## Map ALL parties using normalise_party
    pcol_map <- list()
    for (i in seq_along(pmap$names)) {
      pcol_map[[paste0("p_", i)]] <- normalise_party(pmap$names[i])
    }

    for (pcol in names(pcol_map)) {
      std_name <- pcol_map[[pcol]]
      ncol_name <- paste0(std_name, "_n")
      if (ncol_name %in% names(result)) {
        result[[ncol_name]] <- result[[ncol_name]] + coalesce(result[[pcol]], 0)
      } else {
        result[[ncol_name]] <- result[[pcol]]
      }
    }

    mapped_n_cols <- paste0(unique(unlist(pcol_map)), "_n")
    mapped_n_cols <- mapped_n_cols[mapped_n_cols %in% names(result)]
    result$other_n <- result$valid_votes -
      rowSums(result[, mapped_n_cols], na.rm = TRUE)
    result$other_n <- pmax(result$other_n, 0, na.rm = TRUE)

    result <- result |>
      mutate(
        election_year = 2011L,
        state = "13",
        election_date = as.Date(mv_dates["2011"]),
        turnout = number_voters / eligible_voters
      )
    for (std_name in c(unique(unlist(pcol_map)), "other")) {
      ncol_name <- paste0(std_name, "_n")
      if (ncol_name %in% names(result)) {
        result[[std_name]] <- result[[ncol_name]] / result$valid_votes
      }
    }
    result$cdu_csu <- result$cdu
    result <- result |> select(-starts_with("p_"), -ends_with("_n"))

  } else if (yr %in% c("2016", "2021")) {
    ## ==================================================================
    ## 2016+2021: Combined XLSX, sheet "3.12 Zweitst. n. Gemeinden"
    ## Skip 10 header rows. 4 rows per municipality:
    ##   2021 Anzahl, 2016 Anzahl, 2021 %, 2016 %
    ## NO AGS column — name-based matching needed
    ## Col 1=name, col 2=Wahljahr, col 3=Maßeinheit
    ## Col 4=Wahlberechtigte, col 5=Wähler, col 6=ungültig, col 7=gültig
    ## Party columns 8-32
    ## Landkreis headers for disambiguation
    ## Briefwahl rows need allocation to Amt member municipalities
    ## Adapted from 03_state_2022-24.R lines 2341-2648
    ## ==================================================================
    fpath <- file.path(mv_raw_path, mv_files[["2016"]])
    raw <- read_xlsx(fpath, sheet = "3.12 Zweitst. n. Gemeinden",
                     col_names = FALSE, col_types = "text", skip = 10)
    cnames <- names(raw)

    ## County (Landkreis) mapping for disambiguation
    mv_lk_map <- c(
      "Mecklenburgische Seenplatte" = "13071",
      "Landkreis Rostock" = "13072",
      "Landkreis Vorpommern R\u00fcgen" = "13073",
      "Landkreis Nordwestmecklenburg" = "13074",
      "Landkreis Vorpommern-Greifswald" = "13075",
      "Landkreis Ludwigslust-Parchim" = "13076"
    )

    ## Clean name helper
    clean_name <- function(x) {
      x |>
        gsub("\r\n|\n", " ", x = _) |>
        gsub("\\s+", " ", x = _) |>
        trimws()
    }

    ## Detect Landkreis headers and fill municipality names
    mv_data <- raw |>
      mutate(
        name = .data[[cnames[1]]],
        is_lk_header = !is.na(name) & is.na(.data[[cnames[2]]]) &
          is.na(.data[[cnames[3]]])
      ) |>
      mutate(
        lk_name = if_else(is_lk_header, clean_name(name), NA_character_)
      ) |>
      tidyr::fill(lk_name, .direction = "down") |>
      mutate(county_prefix = mv_lk_map[lk_name]) |>
      tidyr::fill(name, .direction = "down")

    ## Read header row 6 for party names (shared by both years)
    mv_hdr <- read_xlsx(fpath, sheet = "3.12 Zweitst. n. Gemeinden",
                        col_names = FALSE, col_types = "text", n_max = 10)
    mv_r6 <- as.character(mv_hdr[6, ])

    ## Process BOTH years from the combined file
    for (sub_yr in c("2021", "2016")) {
      mv_yr_data <- mv_data |>
        filter(.data[[cnames[2]]] == sub_yr, .data[[cnames[3]]] == "Anzahl")

      ## Separate Briefwahl from municipality rows
      mv_brief <- mv_yr_data |>
        filter(grepl("^Briefwahl", name))
      mv_munis <- mv_yr_data |>
        filter(!grepl("^Briefwahl", name),
               !grepl("^Mecklenburg-Vorpommern$", clean_name(name)))

      ## Convert numeric columns
      num_cols <- cnames[4:min(32, length(cnames))]
      ## "-" means zero. It stays NA in the party columns (a list with no vote,
      ## as elsewhere), but voters and invalid/valid votes become 0, or the
      ## voters = valid + invalid identity fails (invalid_votes was NA in 21 rows
      ## of 2016 and 15 of 2021).
      cnt_cols <- cnames[5:7]
      mv_munis <- mv_munis |>
        mutate(across(all_of(cnt_cols), ~ ifelse(.x == "-", "0", .x)),
               across(all_of(num_cols), ~ as.numeric(na_if(na_if(.x, "-"), "x"))))
      mv_brief <- mv_brief |>
        mutate(across(all_of(cnt_cols), ~ ifelse(.x == "-", "0", .x)),
               across(all_of(num_cols), ~ as.numeric(na_if(na_if(.x, "-"), "x"))))

      ## Build name-to-AGS crosswalk from BBSR reference
      ref_year <- if (sub_yr == "2021") "2021" else "2020"
      mv_ref <- read_xlsx(
        "data/crosswalks/raw/ref-gemeinden-ab-2020.xlsx",
        sheet = ref_year, col_types = "text"
      )
      ref_col1 <- names(mv_ref)[1]
      ref_col2 <- names(mv_ref)[2]
      mv_ref_mv <- mv_ref |>
        filter(grepl("^13", .data[[ref_col1]])) |>
        transmute(
          ref_ags = .data[[ref_col1]],
          ref_name = .data[[ref_col2]],
          ref_county = substr(ref_ags, 1, 5)
        ) |>
        mutate(ref_name_clean = clean_name(ref_name))

      mv_munis <- mv_munis |> mutate(name_clean = clean_name(name))

      ## Normalize name: replace decorative suffixes with "Stadt" or strip them
      ## Election data uses "Güstrow, Barlachstadt" while BBSR has "Güstrow, Stadt"
      mv_normalize_name <- function(x) {
        ## Decorative city titles that replace "Stadt" in election data
        city_titles <- c("Barlachstadt", "Bergringstadt", "Bernsteinstadt",
                         "Windm\u00fchlenstadt", "Residenzstadt", "Warbelstadt",
                         "Peenestadt", "Inselstadt", "Vier-Tore-Stadt",
                         "Hanse- und Universit\u00e4tsstadt",
                         "Universit\u00e4ts- und Hansestadt")
        for (suf in city_titles) {
          x <- gsub(paste0(",\\s*", suf, "\\s*$"), ", Stadt", x)
          x <- gsub(paste0(",\\s*", suf, ","), ", Stadt,", x)
        }
        ## Resort/spa suffixes (strip completely)
        resort_titles <- c("Ostseebad", "Seebad", "Ostseeheilbad")
        for (suf in resort_titles) {
          x <- gsub(paste0(",\\s*", suf, "\\s*$"), "", x)
          x <- gsub(paste0(",\\s*", suf, ","), ",", x)
        }
        ## Strip "Schliemann-gemeinde" / "Schliemanngemeinde"
        x <- gsub(",\\s*Schliemann-?\\s*gemeinde\\s*$", "", x)
        trimws(x)
      }

      ## Manual name overrides for known discrepancies
      mv_name_overrides <- c(
        "Neubukow, Stadt"     = "13072074",
        "Tessin, Stadt"       = "13072105",
        "Hansestadt Stralsund" = "13073088",
        "Hansestadt Wismar"    = "13074087",
        "Rostock, Hanse- und Universit\u00e4tsstadt" = "13003000",
        "Rostock, Hansestadt"  = "13003000",
        "Greifswald, Universit\u00e4ts- und Hansestadt" = "13075039",
        "Greifswald, Hansestadt" = "13075039",
        "Greifswald, Stadt"    = "13075039",
        "Anklam, Hansestadt"   = "13075005",
        "Ribnitz-Damgarten, Bernsteinstadt" = "13073075",
        "Ribnitz-Damgarten, Stadt" = "13073075",
        "K\u00fchlungsborn, Ostseebad, Stadt" = "13072060",
        "K\u00fchlungsborn, Stadt" = "13072060",
        "Rerik, Ostseebad, Stadt" = "13072085",
        "Rerik, Stadt"         = "13072085",
        "Ueckerm\u00fcnde, Seebad, Stadt" = "13075136",
        "Ueckerm\u00fcnde, Stadt" = "13075136",
        "M\u00f6nchgut, Ostseebad" = "13073107",
        "M\u00f6nchgut"           = "13073107"
      )

      ## Match municipalities to AGS
      mv_munis <- mv_munis |>
        mutate(
          name_norm = mv_normalize_name(name_clean),
          ref_ags = mv_name_overrides[name_clean]
        )
      ## Try normalized name overrides
      unmatched_idx <- which(is.na(mv_munis$ref_ags))
      for (idx in unmatched_idx) {
        nm_norm <- mv_munis$name_norm[idx]
        if (nm_norm %in% names(mv_name_overrides)) {
          mv_munis$ref_ags[idx] <- mv_name_overrides[nm_norm]
        }
      }

      ## Also normalize BBSR reference names
      mv_ref_mv <- mv_ref_mv |>
        mutate(ref_name_norm = mv_normalize_name(ref_name_clean))

      for (i in seq_len(nrow(mv_munis))) {
        if (!is.na(mv_munis$ref_ags[i])) next
        nm <- mv_munis$name_clean[i]
        nm_norm <- mv_munis$name_norm[i]
        cp <- mv_munis$county_prefix[i]

        ref_sub <- if (!is.na(cp)) {
          mv_ref_mv |> filter(ref_county == cp)
        } else {
          mv_ref_mv
        }

        ## Try exact match on original name
        exact <- ref_sub |> filter(ref_name_clean == nm)
        if (nrow(exact) == 1) {
          mv_munis$ref_ags[i] <- exact$ref_ags
          next
        }

        ## Try exact match on normalized name
        exact_norm <- ref_sub |> filter(ref_name_clean == nm_norm |
                                        ref_name_norm == nm_norm)
        if (nrow(exact_norm) == 1) {
          mv_munis$ref_ags[i] <- exact_norm$ref_ags
          next
        }

        ## Fuzzy match on normalized name (tight threshold)
        dists <- adist(nm_norm, ref_sub$ref_name_norm, ignore.case = TRUE,
                       partial = FALSE)
        best <- which.min(dists)
        if (length(best) > 0 && dists[best] <= 3) {
          mv_munis$ref_ags[i] <- ref_sub$ref_ags[best]
          if (dists[best] > 0) {
            cat("  Fuzzy matched:", nm, "->", ref_sub$ref_name_clean[best],
                "(AGS:", ref_sub$ref_ags[best], ")\n")
          }
        } else {
          cat("  FAILED to match:", nm, "/ normalized:", nm_norm,
              "(county:", cp, ")\n")
        }
      }

      gerda_require_mapped(mv_munis, "ref_ags", paste0("state_raw_mv_", sub_yr))
      mv_munis <- mv_munis |> filter(!is.na(ref_ags)) |> mutate(ags = ref_ags)
      cat("  MV", sub_yr, "matched:", nrow(mv_munis), "municipalities\n")

      ## Resolve duplicate AGS (e.g., two "Neuenkirchen" in same county)
      mv_dup_ags <- mv_munis |> group_by(ags) |> filter(n() > 1) |> ungroup()
      if (nrow(mv_dup_ags) > 0) {
        cat("  Resolving", nrow(mv_dup_ags), "duplicate AGS rows\n")
        for (dup_name in unique(mv_dup_ags$name_clean)) {
          dup_cp <- mv_dup_ags$county_prefix[mv_dup_ags$name_clean == dup_name][1]
          ref_candidates <- mv_ref_mv |>
            filter(ref_name_clean == dup_name, ref_county == dup_cp) |>
            arrange(ref_ags)
          dup_rows <- which(mv_munis$name_clean == dup_name &
                            mv_munis$county_prefix == dup_cp)
          if (length(dup_rows) == nrow(ref_candidates)) {
            ev_order <- order(as.numeric(mv_munis[[cnames[4]]][dup_rows]))
            for (j in seq_along(dup_rows)) {
              mv_munis$ags[dup_rows[ev_order[j]]] <- ref_candidates$ref_ags[j]
            }
          }
        }
      }

      ## Briefwahl allocation using GV file for Amt membership
      gv_file <- "data/crosswalks/raw/31122021_Auszug_GV.xlsx"
      mv_gv <- read_xlsx(gv_file, sheet = 2, col_types = "text", skip = 3)

      ## Municipality → Amt mapping (Satzart=60, Land=13, VB != 9999)
      mv_gem_amt <- mv_gv |>
        filter(.data[[names(mv_gv)[1]]] == "60", Land == "13",
               VB != "9999", Gem != "999") |>
        mutate(
          ags = paste0(Land, "0", Kreis, Gem),
          amt_code = paste0(Land, "0", Kreis, VB)
        ) |>
        select(ags, amt_code, VB)

      ## Amt names (Satzart=50, VB starting with 5 = actual Ämter)
      mv_amt_names <- mv_gv |>
        filter(.data[[names(mv_gv)[1]]] == "50", Land == "13",
               grepl("^5", VB)) |>
        mutate(
          amt_code = paste0(Land, "0", Kreis, VB),
          amt_name = clean_name(.data[[names(mv_gv)[8]]])
        ) |>
        select(amt_code, amt_name)

      ## Match Briefwahl rows to Amt codes
      mv_brief <- mv_brief |>
        mutate(
          brief_name = clean_name(gsub("^Briefwahl\\s+", "", name)),
          brief_name_alt = gsub("^Amt\\s+", "", brief_name)
        )

      mv_brief <- mv_brief |>
        left_join(mv_amt_names, by = c("brief_name" = "amt_name"))

      unmatched <- mv_brief |> filter(is.na(amt_code))
      if (nrow(unmatched) > 0) {
        for (i in seq_len(nrow(unmatched))) {
          alt <- unmatched$brief_name_alt[i]
          match_idx <- which(mv_amt_names$amt_name == alt)
          if (length(match_idx) == 1) {
            unmatched$amt_code[i] <- mv_amt_names$amt_code[match_idx]
          } else {
            dists <- adist(alt, mv_amt_names$amt_name, ignore.case = TRUE)
            best <- which.min(dists)
            if (dists[best] <= 5) {
              unmatched$amt_code[i] <- mv_amt_names$amt_code[best]
            }
          }
        }
        mv_brief <- mv_brief |> filter(!is.na(amt_code)) |>
          bind_rows(unmatched)
      }

      ## Join municipalities to their Amt
      mv_munis <- mv_munis |>
        left_join(mv_gem_amt |> filter(grepl("^5", VB)) |> select(ags, amt_code),
                  by = "ags")

      ## Members of each Amt (weights: eligible voters; no A2 in this file)
      mv_weights <- mv_munis |>
        filter(!is.na(amt_code)) |>
        select(ags, amt_code)

      gerda_require_mapped(mv_brief, "amt_code", paste0("state_raw_mv_postal_", sub_yr))
      gerda_require_join_coverage(mv_brief, mv_weights, "amt_code", paste0("state_raw_mv_postal_", sub_yr))

      ## Allocate Briefwahl votes. Voters and votes go under their own names
      ## for the allocation, so that it keeps voters = valid + invalid.
      cnt_names <- c(number_voters = cnames[5], invalid_votes = cnames[6],
                     valid_votes = cnames[7])
      brief_num_cols <- c(names(cnt_names), cnames[8:min(32, length(cnames))])
      mv_pool <- mv_brief |> filter(!is.na(amt_code)) |>
        mutate(pool_code = amt_code) |> rename(all_of(cnt_names))
      mv_members <- lapply(setNames(nm = unique(mv_pool$pool_code)), function(pc)
        mv_weights$ags[mv_weights$amt_code == pc])
      mv_munis <- mv_munis |>
        mutate(eligible_voters = as.numeric(.data[[cnames[4]]])) |>
        rename(all_of(cnt_names))
      mv_munis <- mv_allocate_postal(mv_munis, mv_pool, mv_members, brief_num_cols, sub_yr) |>
        select(-eligible_voters) |>
        rename(all_of(setNames(names(cnt_names), cnt_names)))

      ## Party mapping for 2016/2021 — extract ALL party cols dynamically
      r6 <- mv_r6
      party_start <- 8
      party_end <- length(cnames)
      ## Find last non-empty party col
      for (ci in party_start:length(cnames)) {
        if (is.na(r6[ci]) || r6[ci] == "") { party_end <- ci - 1; break }
      }
      ## Exclude "Sonstige" aggregate column (last col if present)
      ## Clean word-wrap hyphens first (e.g. "Sons-\r\ntige" → "Sonstige")
      last_pname <- gsub("-\\s*\r?\n\\s*", "", r6[party_end])
      last_pname <- gsub("\r?\n", " ", last_pname)
      last_pname <- gsub("[[:space:]]+", " ", last_pname)
      last_pname <- trimws(last_pname)
      if (grepl("^Sonstige", last_pname, ignore.case = TRUE)) {
        party_end <- party_end - 1
      }

      ## Build party column map
      ## Clean word-wrap hyphens from Excel headers before normalising
      pcol_map <- list()
      for (ci in party_start:party_end) {
        pname <- r6[ci]
        if (is.na(pname) || trimws(pname) == "") next
        ## Strip ALL word-wrap artifacts from Excel headers:
        ## hyphens + optional whitespace + newline (e.g. "Sons-\r\ntige")
        pname <- gsub("-\\s*\r?\n\\s*", "", pname)
        ## Remaining newlines (e.g. "FREiER HORI\r\nZONT" after first gsub)
        pname <- gsub("\r?\n", " ", pname)
        ## Mid-word hyphens from word-wrap without newlines (e.g. "Tier-schutz-partei")
        pname <- gsub("(?<=[[:alpha:]])-(?=[[:alpha:]])", "", pname, perl = TRUE)
        pname <- gsub("[[:space:]]+", " ", pname)
        pname <- trimws(pname)
        std <- normalise_party(pname)
        pcol_map[[as.character(ci)]] <- std
      }

      result <- mv_munis |>
        transmute(
          ags,
          eligible_voters = as.numeric(.data[[cnames[4]]]),
          number_voters   = as.numeric(.data[[cnames[5]]]),
          invalid_votes   = as.numeric(.data[[cnames[6]]]),
          valid_votes     = as.numeric(.data[[cnames[7]]])
        )

      ## Extract all party vote counts
      for (ci_str in names(pcol_map)) {
        ci <- as.integer(ci_str)
        std <- pcol_map[[ci_str]]
        col_n <- paste0(std, "_n")
        v <- as.numeric(mv_munis[[cnames[ci]]])
        if (col_n %in% names(result)) {
          result[[col_n]] <- result[[col_n]] + ifelse(is.na(v), 0, v)
        } else {
          result[[col_n]] <- v
        }
      }

      mapped_n_cols <- paste0(unique(unlist(pcol_map)), "_n")
      result$other_n <- pmax(result$valid_votes -
        rowSums(result[, mapped_n_cols], na.rm = TRUE), 0, na.rm = TRUE)

      result <- result |>
        mutate(
          election_year = as.integer(sub_yr),
          state = "13",
          election_date = as.Date(mv_dates[sub_yr]),
          turnout = number_voters / eligible_voters
        )
      for (std_name in c(unique(unlist(pcol_map)), "other")) {
        result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
      }
      result$cdu_csu <- result$cdu
      result <- result |> select(-ends_with("_n"))

      ## Standardise and validate
      result <- standardise(result)
      n_muni <- nrow(result)
      total_eligible <- sum(result$eligible_voters, na.rm = TRUE)
      cat("  MV", sub_yr, ":", n_muni, "municipalities,",
          format(total_eligible, big.mark = ","), "eligible voters\n")

      dups <- result |> group_by(ags) |> filter(n() > 1)
      if (nrow(dups) > 0) {
        cat("  WARNING:", nrow(dups), "duplicate AGS rows!\n")
      }

      mv_results[[sub_yr]] <- result
    }

    ## Skip the normal standardise block below
    next
  }

  ## --- Standardise and validate ---
  result <- standardise(result)
  n_muni <- nrow(result)
  total_eligible <- sum(result$eligible_voters, na.rm = TRUE)
  cat("  MV", yr, ":", n_muni, "municipalities,",
      format(total_eligible, big.mark = ","), "eligible voters\n")

  dups <- result |> group_by(ags) |> filter(n() > 1)
  if (nrow(dups) > 0) {
    cat("  WARNING:", nrow(dups), "duplicate AGS rows!\n")
  }

  mv_results[[yr]] <- result
}

## ── MV 2026: CSV files of the Landeswahlleiter ────────────────────────────
## Final result of 20 September 2026 (files of 29.09.2026), downloaded
## 2026-12-17 from laiv-mv.de/Wahlen/Landtagswahlen/2026/Ergebnisse/. Four rows
## per unit (Erst-/Zweitstimme x counts/percent); "x" = no Landesliste. The
## 2026 file names the Amt of every Gemeinde, so the postal rows ("Briefwahl
## <Amt>", code 13KKK7NN, electorate 0) need no name matching. Amt Wittenburg
## has no postal row: Wittenburg and its neighbour count their own.
cat("  MV 2026 (Landeswahlleiter CSV) ...")
mv26_read <- function(file) {
  lines <- iconv(readLines(file, warn = FALSE), "latin1", "UTF-8")
  lines <- lines[grep("^Berechnungsdatum", lines):length(lines)]
  x <- as.data.frame(data.table::fread(text = lines, sep = ";", header = TRUE,
                                       colClasses = "character", quote = ""))
  x <- x[x$Ausgabe == "A" & x[["Erst-/Zweitstimme"]] == "2", ]
  party <- names(x)[(match("G\u00fcltige Stimmen", names(x)) + 1):ncol(x)]
  party <- party[!vapply(party, function(p) all(x[[p]] == "x"), logical(1))]
  num <- c("Wahlberechtigte", "W\u00e4hler", "Ung\u00fcltige Stimmen",
           "G\u00fcltige Stimmen", party)
  stopifnot(all(grepl("^[0-9]+$", unlist(x[num]))))
  x[num] <- lapply(x[num], as.numeric)
  names(x)[match(num[1:4], names(x))] <-
    c("eligible_voters", "number_voters", "invalid_votes", "valid_votes")
  list(data = x, party = party)
}
mv26 <- mv26_read(file.path(
  mv_raw_path, "Mecklenburg-Vorpommern_2026_Landtagswahl_l_gemeinden.csv"))
mv26_cnt <- c("number_voters", "invalid_votes", "valid_votes", mv26$party)
mv26_gem <- mv26$data
mv26_gem$ags <- mv26_gem$Gemeinde
mv26_pool <- mv26_gem[grepl("^Briefwahl ", mv26_gem$Gemeindename), ]
mv26_gem <- mv26_gem[!grepl("^Briefwahl ", mv26_gem$Gemeindename), ]
mv26_pool$pool_code <- mv26_pool$Amt
stopifnot(nrow(mv26_gem) == 724, nrow(mv26_pool) == 75,
          all(grepl("^13[0-9]{6}$", mv26_gem$ags)), !anyDuplicated(mv26_gem$ags),
          !anyDuplicated(mv26_pool$Amt), all(mv26_pool$eligible_voters == 0),
          all(substr(mv26_pool$ags, 6, 6) == "7"), all(mv26_gem$eligible_voters > 0))
mv26_members <- lapply(setNames(nm = mv26_pool$Amt), function(a)
  mv26_gem$ags[mv26_gem$Amt == a])
mv26_gem <- as.data.frame(mv_allocate_postal(mv26_gem, mv26_pool, mv26_members,
                                             mv26_cnt, "2026"))
## The Gemeinden must add up to the Land row of the Wahlkreis file, per party
mv26_land <- mv26_read(file.path(
  raw_path, "..", "Landtagswahlen_Wahlkreis", "Mecklenburg-Vorpommern",
  "MV_2026_Landtagswahl_l_wahlkreise.csv"))
stopifnot(identical(mv26_land$party, mv26$party))
mv26_land <- mv26_land$data[mv26_land$data[["Wahlkreisname/Land"]] ==
                              "Mecklenburg-Vorpommern", ]
stopifnot(
  nrow(mv26_land) == 1,
  all(vapply(c("eligible_voters", mv26_cnt), function(v)
    sum(mv26_gem[[v]]) == mv26_land[[v]], logical(1))),
  all(mv26_gem$number_voters == mv26_gem$valid_votes + mv26_gem$invalid_votes),
  all(rowSums(mv26_gem[mv26$party]) == mv26_gem$valid_votes))
mv26_res <- tibble(
  ags = mv26_gem$ags, election_year = 2026L, state = "13",
  election_date = as.Date("2026-09-20"),
  eligible_voters = mv26_gem$eligible_voters,
  number_voters = mv26_gem$number_voters,
  valid_votes = mv26_gem$valid_votes, invalid_votes = mv26_gem$invalid_votes,
  turnout = mv26_gem$number_voters / mv26_gem$eligible_voters)
mv26_std <- vapply(mv26$party, normalise_party, character(1))
stopifnot(!anyDuplicated(mv26_std))
for (p in mv26$party) mv26_res[[mv26_std[[p]]]] <- mv26_gem[[p]] / mv26_gem$valid_votes
mv26_res$other <- 0
mv26_res$cdu_csu <- mv26_res$cdu
mv_results[["2026"]] <- standardise(mv26_res)
cat(nrow(mv26_res), "municipalities, EV=", sum(mv26_res$eligible_voters), "\n")

all_states[["mv"]] <- bind_rows(mv_results)
cat("Mecklenburg-Vorpommern total:", nrow(all_states[["mv"]]), "rows\n\n")


###############################################################################
####                     BADEN-WÜRTTEMBERG (08)                             ####
###############################################################################
## 1952 constituent assembly plus 1956-2021 compilation (and 2026 below)
## Source: Single XLSX compilation file with one sheet per election year
## Three format variants:
##   A (1956-1972, 1980): One row per muni, party cols alternate Anzahl/%.
##      AGS=col1, eligible=col3, voters=col4, invalid=col6, valid=col8.
##      Party names in row 3 at even indices starting col10. Skip=4.
##   B (1976 only): Two rows per muni (Anzahl/%), single col per party.
##      AGS=col1, Einheit=col3, eligible=col4, voters=col5, invalid=col6,
##      valid=col7. Party cols start col8. Skip=3.
##   C (1984-2021): Six rows per muni (U/B/Z × Anzahl/%).
##      AGS=col2, type=col3 (G/K/L), vote_type=col5 (U/B/Z), unit=col6.
##      eligible=col7, voters=col8, invalid=col9, valid=col10.
##      Party cols start col11. Filter: G + Z + Anzahl. Skip=3.
## AGS: 6-digit Kennziffer → prepend "08" for 8-digit AGS
## Drop gemeindefreie Gebiete (AGS ending in 99x)

bw_file <- list.files(file.path(raw_path, "Baden-Württemberg"),
                      pattern = "LW1956_bis_2021", recursive = TRUE,
                      full.names = TRUE)

bw_dates <- c(
  "1956" = "1956-03-04", "1960" = "1960-05-15", "1964" = "1964-04-26",
  "1968" = "1968-04-28", "1972" = "1972-04-23", "1976" = "1976-04-04",
  "1980" = "1980-03-16", "1984" = "1984-03-25", "1988" = "1988-03-20",
  "1992" = "1992-04-05", "1996" = "1996-03-24", "2001" = "2001-03-25",
  "2006" = "2006-03-26", "2011" = "2011-03-27", "2016" = "2016-03-13",
  "2021" = "2021-03-14"
)

bw_sheets <- c(
  "1956" = "LW1956", "1960" = "LW1960", "1964" = "LW1964",
  "1968" = "LW1968", "1972" = "LW1972", "1976" = "LW1976",
  "1980" = "LW1980", "1984" = "LW1984", "1988" = "LW1988",
  "1992" = "LW1992", "1996" = "LW1996", "2001" = "LW2001",
  "2006" = "LW2006", "2011" = "LW2011", "2016" = "LW2016",
  "2021" = "LW2021"
)

## Format classification
bw_format_a <- c("1956", "1960", "1964", "1968", "1972", "1980")
bw_format_b <- c("1976")
bw_format_c <- c("1984", "1988", "1992", "1996", "2001", "2006",
                 "2011", "2016", "2021")

## Helper: clean party names from Excel headers (remove word-wrap hyphens)
bw_clean_party <- function(x) {
  x <- gsub("-\n", "", x)      # Word-wrap hyphenation
  x <- gsub("\n", " ", x)      # Remaining newlines → spaces
  x <- gsub("[[:space:]]+", " ", x)  # Collapse whitespace
  x <- gsub("- ", "", x)       # Remaining broken hyphens
  trimws(x)
}

## Map raw party names to standard names (all parties kept)
bw_map_party <- function(pname) normalise_party(pname)

# 1952 is a separate constituent-assembly workbook on 1979 geography.
# Its restricted electorate is retained in derived provenance, not in turnout.
source("code/state_elections/parse_bw_1952.R")
bw_1952 <- read_bw_1952(raw_path)
write_bw_1952_provenance(bw_1952)
bw_results <- list("1952" = bw_1952$data)
cat("  BW 1952:", nrow(bw_1952$data), "municipalities on 1979-01-01 boundaries; electorate/turnout NA\n")

for (yr in names(bw_dates)) {
  cat("BW", yr, "...")
  sheet <- bw_sheets[yr]
  raw <- read_excel(bw_file, sheet = sheet, col_names = FALSE,
                    .name_repair = "minimal")
  cnames <- paste0("....", seq_len(ncol(raw)))  # consistent column refs
  colnames(raw) <- cnames

  if (yr %in% bw_format_a) {
    ## ── Format A: 1956-1972, 1980 ──────────────────────────────────────────
    ## Skip 4 header rows. One row per muni.
    ## Party cols: alternating Anzahl/% starting col 10 (every 2nd col = votes)
    r3 <- as.character(raw[3, ])  # party names row
    data_start <- 5
    df <- raw[data_start:nrow(raw), ]

    # Filter to valid municipality rows (col 1 = 6-digit AGS)
    ags_raw <- as.character(df[[cnames[1]]])
    valid_row <- grepl("^[0-9]{6}$", ags_raw)
    df <- df[valid_row, ]
    ags_vec <- paste0("08", ags_raw[valid_row])

    eligible <- as.numeric(df[[cnames[3]]])
    voters   <- as.numeric(df[[cnames[4]]])
    invalid  <- as.numeric(df[[cnames[6]]])
    valid_v  <- as.numeric(df[[cnames[8]]])

    # Party columns at even indices starting from 10
    # Row 3 has party name at even cols (10, 12, 14, ...) and "AusdrN" at odd
    party_vote_cols <- seq(10, ncol(raw), by = 2)
    party_vote_cols <- party_vote_cols[party_vote_cols <= ncol(raw)]
    # Filter to columns that actually have party names
    party_vote_cols <- party_vote_cols[
      !is.na(r3[party_vote_cols]) & !grepl("^Ausdr", r3[party_vote_cols])
    ]

    party_names_raw <- vapply(r3[party_vote_cols], bw_clean_party,
                              character(1), USE.NAMES = FALSE)
    party_std <- vapply(party_names_raw, bw_map_party, character(1),
                        USE.NAMES = FALSE)

    # Extract vote counts for mapped parties
    mapped_votes <- list()
    for (i in seq_along(party_vote_cols)) {
      std <- party_std[i]
      if (!is.na(std)) {
        v <- as.numeric(df[[cnames[party_vote_cols[i]]]])
        if (std %in% names(mapped_votes)) {
          mapped_votes[[std]] <- mapped_votes[[std]] + ifelse(is.na(v), 0, v)
        } else {
          mapped_votes[[std]] <- v
        }
      }
    }

  } else if (yr %in% bw_format_b) {
    ## ── Format B: 1976 only ────────────────────────────────────────────────
    ## Skip 3 header rows. Two rows per muni (Anzahl/%).
    ## Single col per party starting col 8.
    r3 <- as.character(raw[3, ])
    data_start <- 4
    df <- raw[data_start:nrow(raw), ]

    # Keep Anzahl rows only (col 3 = "Anzahl")
    einheit <- as.character(df[[cnames[3]]])
    df <- df[!is.na(einheit) & einheit == "Anzahl", ]

    ags_raw <- as.character(df[[cnames[1]]])
    valid_row <- grepl("^[0-9]{6}$", ags_raw)
    df <- df[valid_row, ]
    ags_vec <- paste0("08", ags_raw[valid_row])

    eligible <- as.numeric(df[[cnames[4]]])
    voters   <- as.numeric(df[[cnames[5]]])
    invalid  <- as.numeric(df[[cnames[6]]])
    valid_v  <- as.numeric(df[[cnames[7]]])

    # Party columns: single cols from 8 onward
    party_start <- 8
    party_end <- ncol(raw)
    # Find last party column (before trailing NA/duplicate AGS)
    for (ci in party_start:ncol(raw)) {
      if (is.na(r3[ci]) || r3[ci] == "") {
        party_end <- ci - 1
        break
      }
    }
    party_cols_idx <- party_start:party_end

    party_names_raw <- vapply(r3[party_cols_idx], bw_clean_party,
                              character(1), USE.NAMES = FALSE)
    party_std <- vapply(party_names_raw, bw_map_party, character(1),
                        USE.NAMES = FALSE)

    mapped_votes <- list()
    for (i in seq_along(party_cols_idx)) {
      std <- party_std[i]
      if (!is.na(std)) {
        v <- as.numeric(df[[cnames[party_cols_idx[i]]]])
        if (std %in% names(mapped_votes)) {
          mapped_votes[[std]] <- mapped_votes[[std]] + ifelse(is.na(v), 0, v)
        } else {
          mapped_votes[[std]] <- v
        }
      }
    }

  } else {
    ## ── Format C: 1984-2021 ────────────────────────────────────────────────
    ## Skip 3 header rows + 1 blank row 4. Six rows per muni.
    ## Filter: col3=="G", col5=="Z", col6=="Anzahl"
    r3 <- as.character(raw[3, ])
    data_start <- 4
    df <- raw[data_start:nrow(raw), ]

    geo_type  <- as.character(df[[cnames[3]]])
    vote_type <- as.character(df[[cnames[5]]])
    unit      <- as.character(df[[cnames[6]]])

    keep <- !is.na(geo_type) & geo_type == "G" &
            !is.na(vote_type) & vote_type == "Z" &
            !is.na(unit) & unit == "Anzahl"
    df <- df[keep, ]

    ags_raw <- as.character(df[[cnames[2]]])
    ags_vec <- paste0("08", ags_raw)

    eligible <- as.numeric(df[[cnames[7]]])
    voters   <- as.numeric(df[[cnames[8]]])
    invalid  <- as.numeric(df[[cnames[9]]])
    valid_v  <- as.numeric(df[[cnames[10]]])

    # Party columns: single cols from 11 onward
    party_start_c <- 11
    party_end_c <- ncol(raw)
    for (ci in party_start_c:ncol(raw)) {
      if (is.na(r3[ci]) || r3[ci] == "") {
        party_end_c <- ci - 1
        break
      }
    }
    party_cols_idx <- party_start_c:party_end_c

    party_names_raw <- vapply(r3[party_cols_idx], bw_clean_party,
                              character(1), USE.NAMES = FALSE)
    party_std <- vapply(party_names_raw, bw_map_party, character(1),
                        USE.NAMES = FALSE)

    mapped_votes <- list()
    for (i in seq_along(party_cols_idx)) {
      std <- party_std[i]
      if (!is.na(std)) {
        v <- as.numeric(df[[cnames[party_cols_idx[i]]]])
        if (std %in% names(mapped_votes)) {
          mapped_votes[[std]] <- mapped_votes[[std]] + ifelse(is.na(v), 0, v)
        } else {
          mapped_votes[[std]] <- v
        }
      }
    }
  }

  ## ── Build result (common to all formats) ───────────────────────────────
  result <- tibble(
    ags = ags_vec,
    election_year = as.integer(yr),
    state = "08",
    election_date = as.Date(bw_dates[yr]),
    eligible_voters = eligible,
    number_voters = voters,
    valid_votes = valid_v,
    invalid_votes = invalid
  )

  for (std_name in names(mapped_votes)) {
    result[[paste0(std_name, "_n")]] <- mapped_votes[[std_name]]
  }

  # Other = valid_votes - sum(mapped party votes)
  count_cols <- paste0(names(mapped_votes), "_n")
  mapped_sum <- rowSums(result[count_cols], na.rm = TRUE)
  result$other_n <- pmax(valid_v - mapped_sum, 0, na.rm = TRUE)
  count_cols <- c(count_cols, "other_n")

  # Drop gemeindefreie Gebiete (AGS ending in 99x)
  result <- result |> filter(!grepl("99[0-9]$", ags))

  # Aggregate duplicate AGS (split municipalities / non-allocatable Briefwahl)
  count_cols_all <- c(count_cols, "other_n")
  if (any(duplicated(result$ags))) {
    result <- result |>
      group_by(ags) |>
      summarise(
        election_year = first(election_year), state = first(state),
        election_date = first(election_date),
        eligible_voters = sum(eligible_voters, na.rm = TRUE),
        number_voters   = sum(number_voters, na.rm = TRUE),
        valid_votes     = sum(valid_votes, na.rm = TRUE),
        invalid_votes   = sum(invalid_votes, na.rm = TRUE),
        across(any_of(count_cols_all), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )
  }

  # Convert to shares
  result <- result |>
    mutate(turnout = number_voters / eligible_voters)
  for (std_name in c(names(mapped_votes), "other")) {
    result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
  }
  result$cdu_csu <- result$cdu
  result <- result |> select(-ends_with("_n"))

  n_muni <- nrow(result)
  cat(n_muni, "munis,", sum(result$eligible_voters, na.rm = TRUE), "EV\n")

  bw_results[[yr]] <- result
}

## ── BW 2026: two-vote Landtagswahl from GENESIS Flachdateien ───────────────
## The 2026 reform introduced a two-vote system (Erst-/Zweitstimme). The
## "Wahlen seit 1945"-derived XLSX above ends at 2021, so 2026 is added from the
## StaLA GENESIS regional tables (Flachdatei = long format, Latin-1, ";"-sep,
## one row per region × variable-attribute × value):
##   14311_0009 — Gemeinde party votes (Parteien × Erst-/Zweitstimme)
##   14311_0008 — Gemeinde Wahlbeteiligung & Stimmengültigkeit
## GERDA records the Zweitstimme (Landeslistenstimme) as the party vote, the
## headline proportional result and the natural continuation of the prior
## single-vote series. Party label → token uses the official Kurzbezeichnung in
## the trailing "(...)" so e.g. the Die-PARTEI long name (which contains the
## word "Tierschutz") is not mis-mapped onto a tierschutz party.
bw26_dir        <- file.path(raw_path, "Baden-Württemberg")
bw26_votes_file <- file.path(bw26_dir, "LTW2026_14311_0009_gemeinde_stimmen_flat.csv")
bw26_turn_file  <- file.path(bw26_dir, "LTW2026_14311_0008_gemeinde_wahlbeteiligung_flat.csv")

if (file.exists(bw26_votes_file) && file.exists(bw26_turn_file)) {
  cat("BW 2026 (GENESIS two-vote LTW) ...")

  ## Extract the official short name from a trailing "(...)", else the full label
  bw26_kurz <- function(label) {
    m <- regmatches(label, regexpr("\\(([^()]+)\\)\\s*$", label))
    if (length(m) == 0L || !nzchar(m)) return(label)
    sub("^\\((.*)\\)\\s*$", "\\1", m)
  }
  ## GENESIS value parser: German numbers (. thousands, , decimal); "-"/"." = NA
  bw26_num <- function(v) {
    v <- trimws(v)
    v[v %in% c("-", ".", "x", "/", "...", "")] <- NA_character_
    as.numeric(gsub(",", ".", gsub("\\.", "", v)))
  }

  ## --- party votes: keep Zweitstimme only ---
  v <- fread(bw26_votes_file, sep = ";", header = TRUE, encoding = "Latin-1",
             colClasses = "character", quote = "")
  setnames(v,
           c("1_variable_attribute_code", "2_variable_attribute_label",
             "3_variable_attribute_label"),
           c("geo", "party_raw", "stimme"))
  v <- v[stimme == "Zweitstimme"]
  v[, ags := substr(geo, 1, 8)]
  v[, party_raw := enc2utf8(party_raw)]
  v[, votes := bw26_num(value)]
  v <- v[!is.na(votes)]                       # "-" rows = party not on the ballot
  token_map <- vapply(unique(v$party_raw),
                      function(l) suppressMessages(normalise_party(bw26_kurz(l))),
                      character(1))
  v[, token := token_map[party_raw]]
  party_wide <- dcast(v, ags ~ token, value.var = "votes",
                      fun.aggregate = function(x) sum(x, na.rm = TRUE))
  tokens26 <- setdiff(names(party_wide), "ags")

  ## --- turnout & validity (Zweitstimme) ---
  tt <- fread(bw26_turn_file, sep = ";", header = TRUE, encoding = "Latin-1",
              colClasses = "character", quote = "")
  setnames(tt,
           c("1_variable_attribute_code", "2_variable_attribute_label",
             "3_variable_attribute_label", "value_variable_label"),
           c("geo", "sg", "stimme", "vvar"))
  tt[, ags := substr(geo, 1, 8)]
  tt[, val := bw26_num(value)]
  pick <- function(cond) {
    s <- tt[cond, .(ags, val)]
    setNames(s$val, s$ags)
  }
  elig_v  <- pick(tt$vvar == "Wahlberechtigte" & tt$value_unit == "Anzahl")
  vot_v   <- pick(tt$vvar == "Wähler/-innen"   & tt$value_unit == "Anzahl")
  val_v   <- pick(tt$vvar == "Stimmen" & tt$value_unit == "Anzahl" &
                  tt$sg == "gültig"   & tt$stimme == "Zweitstimme")
  inval_v <- pick(tt$vvar == "Stimmen" & tt$value_unit == "Anzahl" &
                  tt$sg == "ungültig" & tt$stimme == "Zweitstimme")

  ## --- assemble: one row per Gemeinde, party SHARES (consistent with the loop) ---
  result <- tibble(ags = sort(unique(party_wide$ags)))
  result$election_year <- 2026L
  result$state         <- "08"
  result$election_date <- as.Date("2026-03-08")
  result$eligible_voters <- unname(elig_v[result$ags])
  result$number_voters   <- unname(vot_v[result$ags])
  result$valid_votes     <- unname(val_v[result$ags])
  result$invalid_votes   <- unname(inval_v[result$ags])

  pw <- as.data.frame(party_wide)
  rownames(pw) <- pw$ags
  count_mat <- pw[result$ags, tokens26, drop = FALSE]
  count_mat[is.na(count_mat)] <- NA_real_          # absent token = party not on ballot
  mapped_sum <- rowSums(count_mat, na.rm = TRUE)
  result$turnout <- result$number_voters / result$eligible_voters
  for (tok in tokens26) {
    result[[tok]] <- count_mat[[tok]] / result$valid_votes
  }
  result$other   <- pmax(result$valid_votes - mapped_sum, 0) / result$valid_votes
  result$cdu_csu <- result$cdu

  ## Drop gemeindefreie Gebiete (AGS ending in 99x), as elsewhere in BW
  result <- result |> filter(!grepl("99[0-9]$", ags))

  cat(nrow(result), "munis,", sum(result$eligible_voters, na.rm = TRUE), "EV\n")
  bw_results[["2026"]] <- result
} else {
  cat("BW 2026 GENESIS flat files not found — skipping 2026.\n")
}

all_states[["bw"]] <- bind_rows(bw_results)
cat("Baden-Württemberg total:", nrow(all_states[["bw"]]), "rows\n\n")


###############################################################################
####                            HESSEN (06)                                ####
###############################################################################
## 21 elections: 1946-2023
## Source: XLSX compilation (1946-2018, 20 sheets) + 2023 CSV
## Three sub-formats in the XLSX:
##   Pre-reform (1946-1978): Col 1 = modern GKZ for crosswalk, many pre-reform
##     municipalities per modern GKZ → aggregate. Col 9 = eligible (Insgesamt),
##     Col 10 = voters, Col 12 = invalid, Col 13 = valid. Row 5 = state total.
##     Exception: 1978 has eligible at col 7. Party names in Row 3.
##   Post-reform single vote (1982-1987): Col 2 = 6-digit GKZ, Col 3 = name.
##     "Wahl nach Landeslisten" (single vote type). Row 6 = state total.
##   Dual vote (1991-2018): Col 2 = GKZ. Separate Wahlkreisstimmen + Landesstimmen.
##     Find Landesstimmen via Row 3 search. Row 6 = state total.
## AGS: 6-digit GKZ → prepend "06" for 8-digit AGS
## 2023 CSV: Filter Gebietstyp ∈ {VF, KS}, AGS = "06" + substr(Gebietsschlüssel, 4, 9)

he_file <- list.files(file.path(raw_path, "Hessen"), pattern = "xlsx",
                      full.names = TRUE)

he_dates <- c(
  "1946" = "1946-12-01", "1950" = "1950-11-19", "1954" = "1954-11-28",
  "1958" = "1958-11-23", "1962" = "1962-11-11", "1966" = "1966-11-06",
  "1970" = "1970-11-08", "1974" = "1974-10-27", "1978" = "1978-10-08",
  "1982" = "1982-09-26", "1983" = "1983-09-25", "1987" = "1987-04-05",
  "1991" = "1991-01-20", "1995" = "1995-02-19", "1999" = "1999-02-07",
  "2003" = "2003-02-02", "2008" = "2008-01-27", "2009" = "2009-01-18",
  "2013" = "2013-09-22", "2018" = "2018-10-28"
)

he_prereform   <- c("1946", "1950", "1954", "1958", "1962", "1966",
                    "1970", "1974", "1978")
he_single_vote <- c("1982", "1983", "1987")
he_dual_vote   <- c("1991", "1995", "1999", "2003", "2008", "2009",
                    "2013", "2018")

## Helper: clean party/header names from Excel (handles word-wrap hyphens)
he_clean_header <- function(x) {
  x[is.na(x)] <- ""
  x <- gsub("-\n", "", x)
  x <- gsub("\n", " ", x)
  x <- gsub("[[:space:]]+", " ", x)
  x <- gsub("- ", "", x)
  trimws(x)
}

## Map raw party names to standard names (all parties kept)
he_map_party <- function(pname) normalise_party(pname)

he_results <- list()

for (yr in names(he_dates)) {
  cat("HE", yr, "...")
  raw <- read_excel(he_file, sheet = yr, col_names = FALSE,
                    .name_repair = "minimal")
  nc <- ncol(raw)
  cnames <- paste0("c", seq_len(nc))
  colnames(raw) <- cnames

  r3 <- vapply(as.character(raw[3, ]), he_clean_header, character(1),
               USE.NAMES = FALSE)
  r4 <- vapply(as.character(raw[4, ]), he_clean_header, character(1),
               USE.NAMES = FALSE)

  if (yr %in% he_prereform) {
    ## ── Pre-reform: 1946-1978 ──────────────────────────────────────────
    ung_col <- which(grepl("ung.ltig", r3, ignore.case = TRUE))[1]
    gul_col <- which(grepl("^g.ltig", r3, ignore.case = TRUE))[1]
    insgesamt_col <- which(grepl("^Insgesamt", r3))[1]
    voters_col <- insgesamt_col + 1

    df <- raw[6:nrow(raw), ]  # row 5 = state total
    gkz <- as.character(df[[cnames[1]]])
    ## Rows without a current code in column 1 were dropped until December
    ## 2026. Two kinds hold votes (9.2 % of all 1978 voters together):
    ##  - "Briefwahl" (1970-1978): each Landkreis's postal votes, booked on
    ##    the Kreis; distributed below over the Kreis's Gemeinden.
    ##  - Stadt Lahn (1978, old code 117000): Gießen, Wetzlar and the later
    ##    Heuchelheim, Lahnau and Wettenberg, joined from 1977 to 1979. Kept
    ##    under its 1978 code 06117000; the harmonized files split it
    ##    (code/shared/state_pre1990.R).
    ## The other rows without a code are villages that voted in a
    ## neighbour's Wahlbezirk (1970, no counts of their own) and headings.
    he_label <- trimws(as.character(df[[cnames[4]]]))
    is_bw <- is.na(gkz) & he_label %in% "Briefwahl"
    is_lahn <- is.na(gkz) & yr == "1978" & as.character(df[[cnames[3]]]) %in% "117000"
    stopifnot(sum(is_lahn) == as.integer(yr == "1978"),
              any(is_bw) == (yr %in% c("1970", "1974", "1978")))
    gkz[is_lahn] <- "117000"
    ## The Kreis of each row: the "Landkreis" column (1970, 1974), else the
    ## first three digits of the 1978 code.
    r2 <- vapply(as.character(raw[2, ]), he_clean_header, character(1),
                 USE.NAMES = FALSE)
    kreis_col <- which(r2 == "Landkreis")
    stopifnot(length(kreis_col) <= 1,
              !(yr %in% c("1970", "1974")) || length(kreis_col) == 1,
              yr != "1978" || length(kreis_col) == 0)
    he_kreis <- if (length(kreis_col)) trimws(as.character(df[[cnames[kreis_col]]])) else
      substr(as.character(df[[cnames[3]]]), 1, 3)
    valid_row <- grepl("^[0-9]{3,6}$", gkz) | is_bw
    df <- df[valid_row, ]
    he_kreis <- he_kreis[valid_row]
    is_bw <- is_bw[valid_row]
    gkz <- ifelse(is_bw, NA_character_, sprintf("%06d", suppressWarnings(as.integer(gkz[valid_row]))))
    ags_vec <- ifelse(is_bw, NA_character_, paste0("06", gkz))

    eligible <- as.numeric(df[[cnames[insgesamt_col]]])
    voters   <- as.numeric(df[[cnames[voters_col]]])
    invalid  <- as.numeric(df[[cnames[ung_col]]])
    valid_v  <- as.numeric(df[[cnames[gul_col]]])

    party_start <- gul_col + 1
    party_end <- nc
    for (ci in party_start:nc) {
      if (r3[ci] == "") { party_end <- ci - 1; break }
    }
    party_cols_idx <- party_start:party_end
    party_names_raw <- r3[party_cols_idx]
    party_std <- vapply(party_names_raw, he_map_party, character(1),
                        USE.NAMES = FALSE)

    mapped_votes <- list()
    for (i in seq_along(party_cols_idx)) {
      std <- party_std[i]
      if (!is.na(std)) {
        v <- as.numeric(gsub("x", NA, df[[cnames[party_cols_idx[i]]]]))
        if (std %in% names(mapped_votes)) {
          mapped_votes[[std]] <- mapped_votes[[std]] + ifelse(is.na(v), 0, v)
        } else {
          mapped_votes[[std]] <- v
        }
      }
    }

    result <- tibble(
      ags = ags_vec, election_year = as.integer(yr), state = "06",
      election_date = as.Date(he_dates[yr]),
      eligible_voters = eligible, number_voters = voters,
      valid_votes = valid_v, invalid_votes = invalid
    )
    for (std_name in names(mapped_votes)) {
      result[[paste0(std_name, "_n")]] <- mapped_votes[[std_name]]
    }
    count_cols <- paste0(names(mapped_votes), "_n")
    mapped_sum <- rowSums(result[count_cols], na.rm = TRUE)
    result$other_n <- pmax(valid_v - mapped_sum, 0, na.rm = TRUE)
    count_cols <- c(count_cols, "other_n")

    # Postal votes booked on the Landkreis (1970-1978) go to its Gemeinden,
    # weighted by eligible voters (the source reports no Wahlschein holders
    # per Gemeinde), before the rows are added up to current codes: a
    # current code can join Gemeinden of two former Kreise.
    if (any(is_bw)) {
      bw_cols <- c("number_voters", "invalid_votes", "valid_votes", count_cols)
      gem <- as.data.frame(result[!is_bw, ])
      gem$log_ags <- gem$ags
      gem$ags <- paste0("row", seq_len(nrow(gem)))   # one receiver per source row
      gem_kreis <- he_kreis[!is_bw]
      pool <- as.data.frame(result[is_bw, bw_cols])
      pool$pool_code <- he_kreis[is_bw]
      stopifnot(!anyNA(pool$pool_code), !anyDuplicated(pool$pool_code),
                all(pool$pool_code %in% gem_kreis))
      # Receivers: the Kreis's Gemeinden that report voters of their own; not
      # Rommers 1970 ("Hat sich an der Wahl nicht beteiligt") nor villages
      # that voted in a neighbour's Wahlbezirk.
      members <- setNames(lapply(pool$pool_code, function(k)
        gem$ags[gem_kreis %in% k & !is.na(gem$number_voters)]), pool$pool_code)
      gem <- allocate_pooled_counts(gem, pool, bw_cols,
                                    label = paste("HE", yr, "Landkreis Briefwahl"),
                                    members = members)
      gem$ags <- gem$log_ags
      gem$log_ags <- NULL
      result <- as_tibble(gem)
    }

    # Aggregate pre-reform municipalities to modern GKZ
    result <- result |>
      group_by(ags) |>
      summarise(
        election_year = first(election_year), state = first(state),
        election_date = first(election_date),
        eligible_voters = gerda_sum_known(eligible_voters),
        number_voters   = gerda_sum_known(number_voters),
        valid_votes     = gerda_sum_known(valid_votes),
        invalid_votes   = gerda_sum_known(invalid_votes),
        across(any_of(count_cols), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )

    # The rows add up to the source's Land total (row 5): valid votes in
    # every year, and from 1970 also voters, invalid votes and every party.
    # 1946 is 65 valid votes short of its total here (not yet traced).
    he_tot <- function(ci) as.numeric(gsub("x", NA, raw[[cnames[ci]]][5]))
    stopifnot(he_tot(gul_col) - sum(result$valid_votes, na.rm = TRUE) ==
                if (yr == "1946") 65 else 0)
    if (yr %in% c("1970", "1974", "1978")) {
      stopifnot(sum(result$number_voters) == he_tot(voters_col),
                sum(result$invalid_votes) == he_tot(ung_col))
      for (std in unique(party_std[!is.na(party_std)])) {
        tot_p <- sum(vapply(party_cols_idx[party_std %in% std], he_tot, numeric(1)),
                     na.rm = TRUE)
        stopifnot(sum(result[[paste0(std, "_n")]], na.rm = TRUE) == tot_p)
      }
    }

  } else if (yr %in% he_single_vote) {
    ## ── Post-reform, single vote: 1982-1987 ────────────────────────────
    ung_col <- which(grepl("ung.ltig", r3, ignore.case = TRUE))[1]
    gul_col <- which(grepl("^g.ltig", r3, ignore.case = TRUE))[1]
    party_header_row <- r3
    if (is.na(ung_col)) {
      ung_col <- which(grepl("ung.ltig", r4, ignore.case = TRUE))[1]
      gul_col <- which(grepl("^g.ltig", r4, ignore.case = TRUE))[1]
      party_header_row <- r4
    }
    insgesamt_col <- which(grepl("^Insgesamt", r3))[1]
    voters_col <- insgesamt_col + 1

    df <- raw[7:nrow(raw), ]  # row 6 = state total
    gkz <- as.character(df[[cnames[2]]])
    valid_row <- grepl("^[0-9]{6}$", gkz)
    df <- df[valid_row, ]
    ags_vec <- paste0("06", gkz[valid_row])

    eligible <- as.numeric(df[[cnames[insgesamt_col]]])
    voters   <- as.numeric(df[[cnames[voters_col]]])
    invalid  <- as.numeric(df[[cnames[ung_col]]])
    valid_v  <- as.numeric(df[[cnames[gul_col]]])

    party_start <- gul_col + 1
    party_end <- nc
    for (ci in party_start:nc) {
      if (party_header_row[ci] == "") { party_end <- ci - 1; break }
    }
    party_cols_idx <- party_start:party_end
    party_names_raw <- party_header_row[party_cols_idx]
    party_std <- vapply(party_names_raw, he_map_party, character(1),
                        USE.NAMES = FALSE)

    mapped_votes <- list()
    for (i in seq_along(party_cols_idx)) {
      std <- party_std[i]
      if (!is.na(std)) {
        v <- as.numeric(gsub("x", NA, df[[cnames[party_cols_idx[i]]]]))
        if (std %in% names(mapped_votes)) {
          mapped_votes[[std]] <- mapped_votes[[std]] + ifelse(is.na(v), 0, v)
        } else {
          mapped_votes[[std]] <- v
        }
      }
    }

    result <- tibble(
      ags = ags_vec, election_year = as.integer(yr), state = "06",
      election_date = as.Date(he_dates[yr]),
      eligible_voters = eligible, number_voters = voters,
      valid_votes = valid_v, invalid_votes = invalid
    )
    for (std_name in names(mapped_votes)) {
      result[[paste0(std_name, "_n")]] <- mapped_votes[[std_name]]
    }
    count_cols <- paste0(names(mapped_votes), "_n")
    mapped_sum <- rowSums(result[count_cols], na.rm = TRUE)
    result$other_n <- pmax(valid_v - mapped_sum, 0, na.rm = TRUE)
    count_cols <- c(count_cols, "other_n")

  } else {
    ## ── Dual vote: 1991-2018 ───────────────────────────────────────────
    ls_col <- which(grepl("Landesstimmen", r3))[1]
    insgesamt_col <- which(grepl("^Insgesamt", r3))[1]
    voters_col <- insgesamt_col + 1

    df <- raw[7:nrow(raw), ]
    gkz <- as.character(df[[cnames[2]]])
    valid_row <- grepl("^[0-9]{6}$", gkz)
    df <- df[valid_row, ]
    ags_vec <- paste0("06", gkz[valid_row])

    eligible <- as.numeric(df[[cnames[insgesamt_col]]])
    voters   <- as.numeric(df[[cnames[voters_col]]])
    invalid  <- as.numeric(df[[cnames[ls_col]]])
    valid_v  <- as.numeric(df[[cnames[ls_col + 1]]])

    party_start <- ls_col + 2
    party_end <- nc
    for (ci in party_start:nc) {
      if (r4[ci] == "") { party_end <- ci - 1; break }
    }
    party_cols_idx <- party_start:party_end
    party_names_raw <- r4[party_cols_idx]
    party_std <- vapply(party_names_raw, he_map_party, character(1),
                        USE.NAMES = FALSE)

    mapped_votes <- list()
    for (i in seq_along(party_cols_idx)) {
      std <- party_std[i]
      if (!is.na(std)) {
        v <- as.numeric(gsub("x", NA, df[[cnames[party_cols_idx[i]]]]))
        if (std %in% names(mapped_votes)) {
          mapped_votes[[std]] <- mapped_votes[[std]] + ifelse(is.na(v), 0, v)
        } else {
          mapped_votes[[std]] <- v
        }
      }
    }

    result <- tibble(
      ags = ags_vec, election_year = as.integer(yr), state = "06",
      election_date = as.Date(he_dates[yr]),
      eligible_voters = eligible, number_voters = voters,
      valid_votes = valid_v, invalid_votes = invalid
    )
    for (std_name in names(mapped_votes)) {
      result[[paste0(std_name, "_n")]] <- mapped_votes[[std_name]]
    }
    count_cols <- paste0(names(mapped_votes), "_n")
    mapped_sum <- rowSums(result[count_cols], na.rm = TRUE)
    result$other_n <- pmax(valid_v - mapped_sum, 0, na.rm = TRUE)
    count_cols <- c(count_cols, "other_n")
  }

  ## ── Common: convert to shares ──────────────────────────────────────
  result <- result |>
    mutate(turnout = number_voters / eligible_voters)
  for (std_name in c(names(mapped_votes), "other")) {
    result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
  }
  result$cdu_csu <- result$cdu
  result <- result |> select(-ends_with("_n"))

  cat(nrow(result), "munis,", sum(result$eligible_voters, na.rm = TRUE), "EV\n")
  he_results[[yr]] <- result
}

## ── HE 2023: CSV ────────────────────────────────────────────────────────
cat("HE 2023 ...")
he23_csv <- list.files(file.path(raw_path, "Hessen"), pattern = "2023.*csv",
                       full.names = TRUE)
he23_raw <- read_csv2(he23_csv, skip = 1, show_col_types = FALSE,
                      col_types = cols(.default = "c"))

he23 <- he23_raw |> filter(Gebietstyp %in% c("VF", "KS"))
he23$ags <- paste0("06", substr(he23[["Gebietsschlüssel"]], 4, 9))

# Landesstimmen party columns (absolute counts, not %)
ls_cols <- names(he23)[grepl("Landesstimmen$", names(he23))]
ls_invalid_col <- names(he23)[grepl("ungültige Landesstimmen$", names(he23))][1]
ls_valid_col <- names(he23)[grepl("gültige Landesstimmen$", names(he23)) &
                            !grepl("ungültige", names(he23))][1]
ls_party_cols <- setdiff(ls_cols, c(ls_invalid_col, ls_valid_col))
ls_party_cols <- ls_party_cols[!grepl("%", ls_party_cols)]

he23_party_map <- list()
for (col in ls_party_cols) {
  pname <- gsub(" Landesstimmen$", "", col)
  std <- he_map_party(pname)
  if (!is.na(std)) he23_party_map[[col]] <- std
}

he23_result <- tibble(
  ags = he23$ags, election_year = 2023L, state = "06",
  election_date = as.Date("2023-10-08"),
  eligible_voters = as.numeric(he23[["Wahlberechtigte"]]),
  number_voters = as.numeric(he23[["Wählerinnen und Wähler"]]),
  valid_votes = as.numeric(he23[[ls_valid_col]]),
  invalid_votes = as.numeric(he23[[ls_invalid_col]])
)

for (col in names(he23_party_map)) {
  std <- he23_party_map[[col]]
  v <- as.numeric(he23[[col]])
  if (paste0(std, "_n") %in% names(he23_result)) {
    he23_result[[paste0(std, "_n")]] <- he23_result[[paste0(std, "_n")]] +
      ifelse(is.na(v), 0, v)
  } else {
    he23_result[[paste0(std, "_n")]] <- v
  }
}

he23_count_cols <- paste0(unique(unlist(he23_party_map)), "_n")
he23_mapped_sum <- rowSums(he23_result[he23_count_cols], na.rm = TRUE)
he23_result$other_n <- pmax(he23_result$valid_votes - he23_mapped_sum, 0,
                            na.rm = TRUE)

he23_result <- he23_result |>
  mutate(turnout = number_voters / eligible_voters)
for (std_name in c(unique(unlist(he23_party_map)), "other")) {
  he23_result[[std_name]] <- he23_result[[paste0(std_name, "_n")]] /
    he23_result$valid_votes
}
he23_result$cdu_csu <- he23_result$cdu
he23_result <- he23_result |> select(-ends_with("_n"))

cat(nrow(he23_result), "munis,", sum(he23_result$eligible_voters, na.rm = TRUE),
    "EV\n")
he_results[["2023"]] <- he23_result

all_states[["he"]] <- bind_rows(he_results)
cat("Hessen total:", nrow(all_states[["he"]]), "rows\n\n")


###############################################################################
####                         Saarland (10)                                 ####
###############################################################################

cat("=== SAARLAND ===\n")

sl_raw_path <- file.path(raw_path, "Saarland")

## ---------- Name → AGS mapping from 2017 CSV (has 8-digit AGS) ----------
sl_csv17 <- list.files(sl_raw_path, pattern = "2017.*\\.csv$",
                       full.names = TRUE, recursive = TRUE)
sl17_raw <- read_delim(sl_csv17, delim = ";", locale = locale(encoding = "latin1"),
                       col_types = cols(.default = "c"), show_col_types = FALSE)
sl_name2ags <- setNames(sl17_raw[[1]][nchar(sl17_raw[[1]]) == 8],
                        sl17_raw[[2]][nchar(sl17_raw[[1]]) == 8])

## Normalise: strip "/Saar" suffix used in XLSX but not in CSV
sl_normalise <- function(x) gsub("/Saar$", "", trimws(x))
sl_ags_lookup <- setNames(sl_name2ags, sl_normalise(names(sl_name2ags)))

sl_map_party <- function(pname) normalise_party(pname)

sl_dates <- c(
  "1970" = "1970-06-14", "1975" = "1975-05-04",
  "1980" = "1980-04-27", "1985" = "1985-03-10", "1990" = "1990-01-28",
  "1994" = "1994-10-16", "1999" = "1999-09-05", "2004" = "2004-09-05",
  "2009" = "2009-08-30", "2012" = "2012-03-25", "2017" = "2017-03-26",
  "2022" = "2022-03-27"
)

sl_results <- list()

## ---------- OCR: 1970 & 1975 (from scanned PDF, see 00_sl_1970_1975_ocr.py) ----------
sl_ocr_path <- here(raw_path, "Saarland", "sl_1970_1975_ocr.csv")
if (file.exists(sl_ocr_path)) {
  sl_ocr <- read.csv(sl_ocr_path, colClasses = "character")

  ## OCR corrections: Mettlach (10042114) has column misalignment in source
  ## (left-page extraction shifted WB→NV, GS→SPD, SPD→CDU; CDU value lost)
  fix_m70 <- sl_ocr$ags == "10042114" & sl_ocr$election_year == "1970"
  if (any(fix_m70)) {
    sl_ocr[fix_m70, c("eligible_voters","number_voters","invalid_votes",
                       "valid_votes","spd","cdu")] <-
      list("9036", "7667", "104", "7563", "2862", "4172")
  }
  fix_m75 <- sl_ocr$ags == "10042114" & sl_ocr$election_year == "1975"
  if (any(fix_m75)) {
    sl_ocr[fix_m75, c("eligible_voters","number_voters","invalid_votes",
                       "valid_votes","spd","cdu")] <-
      list("9234", "8448", "95", "8353", "3535", "4220")
  }

  sl_ocr_party_map <- c(
    spd = "spd", cdu = "cdu", fdp = "fdp",
    dkp = "dkp", npd = "npd", sonst = "sonst"
  )

  for (ocr_yr in c("1970", "1975")) {
    yr_data <- sl_ocr[sl_ocr$election_year == ocr_yr, ]
    if (nrow(yr_data) == 0) next

    result <- tibble(
      ags             = yr_data$ags,
      eligible_voters = as.numeric(yr_data$eligible_voters),
      number_voters   = as.numeric(yr_data$number_voters),
      invalid_votes   = as.numeric(yr_data$invalid_votes),
      valid_votes     = as.numeric(yr_data$valid_votes)
    )

    for (ocr_col in names(sl_ocr_party_map)) {
      std_name <- sl_ocr_party_map[[ocr_col]]
      votes <- as.numeric(yr_data[[ocr_col]])
      votes[is.na(votes)] <- 0
      result[[paste0(std_name, "_n")]] <- votes
      result[[std_name]] <- votes / result$valid_votes
    }

    mapped_n_cols <- paste0(unique(sl_ocr_party_map), "_n")
    mapped_n_cols <- mapped_n_cols[mapped_n_cols %in% names(result)]
    result <- result |>
      mutate(
        other_n = valid_votes - rowSums(across(all_of(mapped_n_cols)), na.rm = TRUE),
        other_n = pmax(other_n, 0, na.rm = TRUE),
        other   = other_n / valid_votes
      )

    result <- result |>
      mutate(
        election_year = as.integer(ocr_yr),
        state = "10",
        election_date = as.Date(sl_dates[ocr_yr]),
        turnout = number_voters / eligible_voters,
        cdu_csu = cdu
      ) |>
      select(-ends_with("_n"))

    cat("SL", ocr_yr, "...", nrow(result), "munis,",
        round(sum(result$eligible_voters, na.rm = TRUE)), "EV\n")
    sl_results[[ocr_yr]] <- result
  }
}

## ---------- XLSX compilation (1980-2022) ----------
sl_xlsx <- list.files(sl_raw_path, pattern = "1980.*\\.xlsx$",
                      full.names = TRUE, recursive = TRUE)
sl_raw <- read_excel(sl_xlsx, sheet = "Tabelle1", col_names = FALSE,
                     .name_repair = "minimal")

## Fill-forward Gemeinde (col 1) and filter to data rows
sl_gemeinde_raw <- as.character(sl_raw[[1]])
sl_jahr_raw     <- as.character(sl_raw[[2]])

# Data starts at row 5
sl_data <- sl_raw[5:nrow(sl_raw), ]
sl_gem_col <- sl_gemeinde_raw[5:length(sl_gemeinde_raw)]
sl_yr_col  <- sl_jahr_raw[5:length(sl_jahr_raw)]

# Fill-forward Gemeinde names
for (i in seq_along(sl_gem_col)) {
  if (is.na(sl_gem_col[i]) || sl_gem_col[i] == "") {
    if (i > 1) sl_gem_col[i] <- sl_gem_col[i - 1]
  }
}

# Keep only rows with a valid year
valid_row <- !is.na(sl_yr_col) & sl_yr_col %in% names(sl_dates)
sl_data <- sl_data[valid_row, ]
sl_gem_col <- sl_gem_col[valid_row]
sl_yr_col  <- sl_yr_col[valid_row]

# Map Gemeinde names → AGS
sl_gem_norm <- sl_normalise(sl_gem_col)
sl_ags_vec <- sl_ags_lookup[sl_gem_norm]
unmatched <- unique(sl_gem_col[is.na(sl_ags_vec)])
if (length(unmatched) > 0) {
  cat("WARNING: unmatched SL gemeinde names:", paste(unmatched, collapse = ", "), "\n")
}

# XLSX absolute-value columns: 3=EV, 4=Wähler, 6=Ungültig, 8=Gültig
# Party abs cols at even indices starting 10; % cols at odd indices
# Extract party names from header rows (row 2 has party names; row 3 is "absolut"/"%")
sl_safe_num <- function(x) {
  x <- as.character(x)
  x[x == "-" | x == "" | x == "–"] <- NA
  suppressWarnings(as.numeric(x))
}

sl_r3 <- as.character(sl_raw[2, ])
## Build party map: even-indexed cols from 10 onward with valid party names
## Exclude "Sonstige" and "Wählergruppen" (aggregate columns)
sl_xlsx_parties <- list()
for (ci in seq(10, ncol(sl_raw), by = 2)) {
  pname <- trimws(sl_r3[ci])
  if (is.na(pname) || pname == "") next
  if (grepl("^Sonstige$|^W.hlergruppen$", pname, ignore.case = TRUE)) next
  std <- normalise_party(pname)
  sl_xlsx_parties[[as.character(ci)]] <- std
}

## XLSX only has 1980+; 1970/1975 come from OCR above
sl_xlsx_years <- names(sl_dates)[!names(sl_dates) %in% c("1970", "1975")]
for (yr in sl_xlsx_years) {
  cat("SL", yr, "...")
  yr_rows <- sl_yr_col == yr
  df_yr <- sl_data[yr_rows, ]
  ags_yr <- sl_ags_vec[yr_rows]

  eligible <- sl_safe_num(df_yr[[3]])
  voters   <- sl_safe_num(df_yr[[4]])
  invalid  <- sl_safe_num(df_yr[[6]])
  valid_v  <- sl_safe_num(df_yr[[8]])

  result <- tibble(
    ags = ags_yr,
    election_year = as.integer(yr),
    state = "10",
    election_date = as.Date(sl_dates[yr]),
    eligible_voters = eligible,
    number_voters = voters,
    valid_votes = valid_v,
    invalid_votes = invalid
  )

  # All party votes from mapped columns
  mapped_sum <- rep(0, nrow(result))
  party_names_seen <- c()
  for (ci_str in names(sl_xlsx_parties)) {
    ci <- as.integer(ci_str)
    std <- sl_xlsx_parties[[ci_str]]
    v <- sl_safe_num(df_yr[[ci]])
    col_n <- paste0(std, "_n")
    if (col_n %in% names(result)) {
      result[[col_n]] <- result[[col_n]] + ifelse(is.na(v), 0, v)
    } else {
      result[[col_n]] <- v
    }
    mapped_sum <- mapped_sum + ifelse(is.na(v), 0, v)
    party_names_seen <- c(party_names_seen, std)
  }
  party_names_seen <- unique(party_names_seen)
  result$other_n <- pmax(valid_v - mapped_sum, 0, na.rm = TRUE)

  # Drop rows with no AGS (shouldn't happen)
  gerda_require_mapped(result, "ags", paste0("state_raw_result_", unique(result$state), "_", unique(result$election_year)))
  result <- result |> filter(!is.na(ags))

  # Shares
  result <- result |> mutate(turnout = number_voters / eligible_voters)
  for (std_name in c(party_names_seen, "other")) {
    result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
  }
  result$cdu_csu <- result$cdu
  result <- result |> select(-ends_with("_n"))

  cat(nrow(result), "munis,", round(sum(result$eligible_voters, na.rm = TRUE)), "EV\n")
  sl_results[[yr]] <- result
}

all_states[["sl"]] <- bind_rows(sl_results)
cat("Saarland total:", nrow(all_states[["sl"]]), "rows\n\n")


###############################################################################
####                         Hamburg (02)                                   ####
###############################################################################

cat("=== HAMBURG ===\n")

hh_raw_path <- file.path(raw_path, "Hamburg")

hh_map_party <- function(pname) {
  p <- trimws(pname)
  # Strip numeric code prefix (e.g. "021 CDU" → "CDU")
  p <- gsub("^[0-9]+ ", "", p)
  # Strip " - Gesamtstimmen" suffix
  p <- gsub(" - Gesamtstimmen$", "", p, ignore.case = TRUE)
  p <- trimws(p)
  normalise_party(p)
}

hh_safe_num <- function(x) {
  x <- as.character(x)
  x[x == "-" | x == "" | x == "\u2013"] <- NA
  suppressWarnings(as.numeric(x))
}

hh_results <- list()

## ---------- Compilation XLSX (1966-2008, 14 elections) ----------
hh_comp <- list.files(hh_raw_path, pattern = "1966.*\\.xlsx$",
                      full.names = TRUE, recursive = TRUE)
hh_raw <- read_excel(hh_comp, sheet = "Tabelle1", col_names = FALSE,
                     .name_repair = "minimal")

# Headers in row 1
hh_headers <- as.character(hh_raw[1, ])
stichtag <- as.character(hh_raw[[1]])
# Valid election dates (exclude header row)
hh_dates_raw <- unique(stichtag[!is.na(stichtag) & stichtag != "Stichtag"])

# Map stichtag → ISO date and election_year
hh_parse_date <- function(d) {
  parts <- strsplit(d, "\\.")[[1]]
  as.Date(paste(parts[3], parts[2], parts[1], sep = "-"))
}

# Identify party columns (12+)
hh_party_cols <- 12:ncol(hh_raw)
hh_party_names <- hh_headers[hh_party_cols]
hh_party_std <- vapply(hh_party_names, hh_map_party, character(1), USE.NAMES = FALSE)

for (dt in hh_dates_raw) {
  iso_date <- hh_parse_date(dt)
  yr <- as.integer(format(iso_date, "%Y"))

  # Handle two 1982 elections: use month to distinguish
  if (yr == 1982) {
    month <- as.integer(format(iso_date, "%m"))
    yr_key <- if (month <= 6) "1982a" else "1982b"
  } else {
    yr_key <- as.character(yr)
  }

  cat("HH", yr_key, "...")

  # Select ALL rows for this date (including Briefwahl with EV=0)
  rows <- which(stichtag == dt)
  ev_all <- hh_safe_num(hh_raw[[7]][rows])

  # EV: sum only non-Briefwahl rows (EV > 0); votes: sum ALL rows
  eligible  <- sum(ev_all[ev_all > 0], na.rm = TRUE)
  voters    <- sum(hh_safe_num(hh_raw[[8]][rows]), na.rm = TRUE)
  invalid   <- sum(hh_safe_num(hh_raw[[10]][rows]), na.rm = TRUE)
  valid_v   <- sum(hh_safe_num(hh_raw[[11]][rows]), na.rm = TRUE)

  # Party votes (sum ALL rows including Briefwahl)
  mapped_votes <- list()
  for (i in seq_along(hh_party_cols)) {
    std <- hh_party_std[i]
    if (!is.na(std)) {
      v <- sum(hh_safe_num(hh_raw[[hh_party_cols[i]]][rows]), na.rm = TRUE)
      if (std %in% names(mapped_votes)) {
        mapped_votes[[std]] <- mapped_votes[[std]] + v
      } else {
        mapped_votes[[std]] <- v
      }
    }
  }

  mapped_sum <- sum(unlist(mapped_votes), na.rm = TRUE)
  other_v <- max(valid_v - mapped_sum, 0)

  result <- tibble(
    ags = "02000000",
    election_year = yr,
    state = "02",
    election_date = iso_date,
    eligible_voters = eligible,
    number_voters = voters,
    valid_votes = valid_v,
    invalid_votes = invalid,
    turnout = voters / eligible
  )
  for (std_name in names(mapped_votes)) {
    result[[std_name]] <- mapped_votes[[std_name]] / valid_v
  }
  result$other <- other_v / valid_v
  result$cdu_csu <- result$cdu

  cat("EV=", eligible, "valid=", valid_v, "\n")
  hh_results[[yr_key]] <- result
}

## ---------- 2011 (XLS, Gesamtstimmen) ----------
cat("HH 2011 ...")
hh_f11 <- list.files(hh_raw_path, pattern = "2011.*\\.xls$",
                     full.names = TRUE, recursive = TRUE)
hh_raw11 <- read_excel(hh_f11, col_names = FALSE, .name_repair = "minimal")
# Header in row 3, data from row 4
hh_h11 <- as.character(hh_raw11[3, ])
hh_data11 <- hh_raw11[4:nrow(hh_raw11), ]

# EV from non-Briefwahl rows only; votes from ALL rows
ev11_all <- hh_safe_num(hh_data11[[5]])
eligible11 <- sum(ev11_all[ev11_all > 0], na.rm = TRUE)
voters11   <- sum(hh_safe_num(hh_data11[[6]]), na.rm = TRUE)
invalid11  <- sum(hh_safe_num(hh_data11[[9]]), na.rm = TRUE)
valid11    <- sum(hh_safe_num(hh_data11[[11]]), na.rm = TRUE)

# Find Gesamtstimmen columns
gesamt_cols11 <- which(grepl("Gesamtstimmen", hh_h11))
gesamt_names11 <- hh_h11[gesamt_cols11]
gesamt_std11 <- vapply(gesamt_names11, hh_map_party, character(1), USE.NAMES = FALSE)

mapped_votes11 <- list()
for (i in seq_along(gesamt_cols11)) {
  std <- gesamt_std11[i]
  if (!is.na(std)) {
    v <- sum(hh_safe_num(hh_data11[[gesamt_cols11[i]]]), na.rm = TRUE)
    if (std %in% names(mapped_votes11)) {
      mapped_votes11[[std]] <- mapped_votes11[[std]] + v
    } else {
      mapped_votes11[[std]] <- v
    }
  }
}
mapped_sum11 <- sum(unlist(mapped_votes11), na.rm = TRUE)
other11 <- max(valid11 - mapped_sum11, 0)

result11 <- tibble(
  ags = "02000000", election_year = 2011L, state = "02",
  election_date = as.Date("2011-02-20"),
  eligible_voters = eligible11, number_voters = voters11,
  valid_votes = valid11, invalid_votes = invalid11,
  turnout = voters11 / eligible11
)
for (std_name in names(mapped_votes11)) {
  result11[[std_name]] <- mapped_votes11[[std_name]] / valid11
}
result11$other <- other11 / valid11
result11$cdu_csu <- result11$cdu
cat("EV=", eligible11, "valid=", valid11, "\n")
hh_results[["2011"]] <- result11

## ---------- 2015 (XLSX, Gesamtstimmen) ----------
cat("HH 2015 ...")
hh_f15 <- list.files(hh_raw_path, pattern = "2015.*\\.xlsx$",
                     full.names = TRUE, recursive = TRUE)
hh_raw15 <- read_excel(hh_f15, col_names = FALSE, .name_repair = "minimal")
# Header in row 4, data from row 5
hh_h15 <- as.character(hh_raw15[4, ])
hh_data15 <- hh_raw15[5:nrow(hh_raw15), ]

# EV from non-Briefwahl rows only; votes from ALL rows
ev15_all <- hh_safe_num(hh_data15[[5]])
eligible15 <- sum(ev15_all[ev15_all > 0], na.rm = TRUE)
voters15   <- sum(hh_safe_num(hh_data15[[6]]), na.rm = TRUE)
invalid15  <- sum(hh_safe_num(hh_data15[[9]]), na.rm = TRUE)
valid15    <- sum(hh_safe_num(hh_data15[[11]]), na.rm = TRUE)

gesamt_cols15 <- which(grepl("Gesamtstimmen", hh_h15))
gesamt_names15 <- hh_h15[gesamt_cols15]
gesamt_std15 <- vapply(gesamt_names15, hh_map_party, character(1), USE.NAMES = FALSE)

mapped_votes15 <- list()
for (i in seq_along(gesamt_cols15)) {
  std <- gesamt_std15[i]
  if (!is.na(std)) {
    v <- sum(hh_safe_num(hh_data15[[gesamt_cols15[i]]]), na.rm = TRUE)
    if (std %in% names(mapped_votes15)) {
      mapped_votes15[[std]] <- mapped_votes15[[std]] + v
    } else {
      mapped_votes15[[std]] <- v
    }
  }
}
mapped_sum15 <- sum(unlist(mapped_votes15), na.rm = TRUE)
other15 <- max(valid15 - mapped_sum15, 0)

result15 <- tibble(
  ags = "02000000", election_year = 2015L, state = "02",
  election_date = as.Date("2015-02-15"),
  eligible_voters = eligible15, number_voters = voters15,
  valid_votes = valid15, invalid_votes = invalid15,
  turnout = voters15 / eligible15
)
for (std_name in names(mapped_votes15)) {
  result15[[std_name]] <- mapped_votes15[[std_name]] / valid15
}
result15$other <- other15 / valid15
result15$cdu_csu <- result15$cdu
cat("EV=", eligible15, "valid=", valid15, "\n")
hh_results[["2015"]] <- result15

## ---------- 2020 (XLSX, Landesliste Gesamtstimmen) ----------
## NOTE: The original Hamburg_2020_Bürgerschaft.xlsx contained Wahlkreislistenstimmen
## (district list votes). Seat allocation uses Landesstimmen, so we use the
## Landesliste file instead, consistent with 2011/2015/2025.
cat("HH 2020 ...")
hh_f20 <- list.files(hh_raw_path, pattern = "2020.*Landesliste.*\\.xlsx$",
                     full.names = TRUE, recursive = TRUE)
hh_raw20 <- read_excel(hh_f20, col_names = FALSE, .name_repair = "minimal")
# Header in row 3, data from row 4
hh_h20 <- as.character(hh_raw20[3, ])
hh_data20 <- hh_raw20[4:nrow(hh_raw20), ]

# EV from non-Briefwahl rows only; votes from ALL rows
# 2020 Landesliste layout: col 6=EV, col 7=voters, col 10=invalid, col 12=valid Gesamtstimmen
ev20_all <- hh_safe_num(hh_data20[[6]])
eligible20 <- sum(ev20_all[ev20_all > 0], na.rm = TRUE)
voters20   <- sum(hh_safe_num(hh_data20[[7]]), na.rm = TRUE)
invalid20  <- sum(hh_safe_num(hh_data20[[10]]), na.rm = TRUE)
valid20    <- sum(hh_safe_num(hh_data20[[12]]), na.rm = TRUE)

# Filter for Gesamtstimmen columns only (4 cols per party: Gesamt/Listen/Person/HR)
gesamt_cols20 <- which(grepl("Gesamtstimmen", hh_h20))
gesamt_names20 <- hh_h20[gesamt_cols20]
gesamt_std20 <- vapply(gesamt_names20, hh_map_party, character(1), USE.NAMES = FALSE)

mapped_votes20 <- list()
for (i in seq_along(gesamt_cols20)) {
  std <- gesamt_std20[i]
  if (!is.na(std)) {
    v <- sum(hh_safe_num(hh_data20[[gesamt_cols20[i]]]), na.rm = TRUE)
    if (std %in% names(mapped_votes20)) {
      mapped_votes20[[std]] <- mapped_votes20[[std]] + v
    } else {
      mapped_votes20[[std]] <- v
    }
  }
}
mapped_sum20 <- sum(unlist(mapped_votes20), na.rm = TRUE)
other20 <- max(valid20 - mapped_sum20, 0)

result20 <- tibble(
  ags = "02000000", election_year = 2020L, state = "02",
  election_date = as.Date("2020-02-23"),
  eligible_voters = eligible20, number_voters = voters20,
  valid_votes = valid20, invalid_votes = invalid20,
  turnout = voters20 / eligible20
)
for (std_name in names(mapped_votes20)) {
  result20[[std_name]] <- mapped_votes20[[std_name]] / valid20
}
result20$other <- other20 / valid20
result20$cdu_csu <- result20$cdu
cat("EV=", eligible20, "valid=", valid20, "\n")
hh_results[["2020"]] <- result20

## ---------- 2025 (XLSX, city-wide Landesliste Gesamtstimmen) ----------
## Source: BUE2025_e01_Landesliste.xlsx from Statistik Nord
## Simple vertical layout: Merkmal (col 1), 2025 absolute (col 2), 2025 % (col 3)
## Rows: Wahlberechtigte, Wählende, ungültige/gültige Stimmzettel, gültige Stimmen,
##        then party names (SPD, CDU, ...) with Gesamtstimmen
cat("HH 2025 ...")
hh_f25 <- list.files(hh_raw_path, pattern = "2025.*Landesliste.*\\.xlsx$",
                     full.names = TRUE, recursive = TRUE)
if (length(hh_f25) == 0) hh_f25 <- list.files(hh_raw_path, pattern = "2025.*e01.*\\.xlsx$",
                                                full.names = TRUE, recursive = TRUE)
hh_raw25 <- read_excel(hh_f25[1], col_names = FALSE, .name_repair = "minimal")
hh_labels25 <- trimws(as.character(hh_raw25[[1]]))
hh_vals25   <- as.character(hh_raw25[[2]])

# Extract metadata by matching labels
hh_ev25 <- function(pattern) {
  idx <- grep(pattern, hh_labels25, ignore.case = TRUE)
  if (length(idx) > 0) return(hh_safe_num(hh_vals25[idx[1]]))
  NA_real_
}
eligible25 <- hh_ev25("^Wahlberechtigte$")
voters25   <- hh_ev25("^W.hlende")
invalid25  <- hh_ev25("ung.ltige Stimmzettel")
valid25    <- hh_ev25("^g.ltige Stimmen\\b")

# Party rows: between "gültige Stimmen für" and the copyright line
party_start <- grep("g.ltige Stimmen f.r", hh_labels25, ignore.case = TRUE)
party_end   <- grep("^©|^Andere|^$", hh_labels25)
party_end   <- min(party_end[party_end > party_start]) - 1

mapped_votes25 <- list()
for (ri in (party_start + 1):party_end) {
  pname <- hh_labels25[ri]
  pval  <- hh_safe_num(hh_vals25[ri])
  if (is.na(pname) || pname == "" || is.na(pval)) next
  if (grepl("^darunter|^davon", pname, ignore.case = TRUE)) next
  std <- hh_map_party(pname)
  if (!is.na(std)) {
    if (std %in% names(mapped_votes25)) {
      mapped_votes25[[std]] <- mapped_votes25[[std]] + pval
    } else {
      mapped_votes25[[std]] <- pval
    }
  }
}
mapped_sum25 <- sum(unlist(mapped_votes25), na.rm = TRUE)
other25 <- max(valid25 - mapped_sum25, 0)

result25 <- tibble(
  ags = "02000000", election_year = 2025L, state = "02",
  election_date = as.Date("2025-03-02"),
  eligible_voters = eligible25, number_voters = voters25,
  valid_votes = valid25, invalid_votes = invalid25,
  turnout = voters25 / eligible25
)
for (std_name in names(mapped_votes25)) {
  result25[[std_name]] <- mapped_votes25[[std_name]] / valid25
}
result25$other <- other25 / valid25
result25$cdu_csu <- result25$cdu
cat("EV=", eligible25, "valid=", valid25, "\n")
hh_results[["2025"]] <- result25

all_states[["hh"]] <- bind_rows(hh_results)
cat("Hamburg total:", nrow(all_states[["hh"]]), "rows\n\n")


###############################################################################
####                    Nordrhein-Westfalen (05)                           ####
###############################################################################

cat("=== NORDRHEIN-WESTFALEN ===\n")

nrw_raw_path <- file.path(raw_path, "Nordrhein-Westfalen")

nrw_map_party <- function(pname) normalise_party(pname)

nrw_safe_num <- function(x) {
  x <- as.character(x)
  x[x == "x" | x == "-" | x == "" | x == "–" | x == "."] <- NA
  suppressWarnings(as.numeric(x))
}

## Election years and dates (extracted from row 7 of each file)
nrw_dates <- c(
  "1975" = "1975-05-04", "1980" = "1980-05-11", "1985" = "1985-05-12",
  "1990" = "1990-05-13", "1995" = "1995-05-14", "2000" = "2000-05-14",
  "2005" = "2005-05-22", "2010" = "2010-05-09", "2012" = "2012-05-13",
  "2017" = "2017-05-14", "2022" = "2022-05-15"
)

nrw_results <- list()

## ---------- OCR: pre-1975 (Kreis level, from scanned PDFs, see 00_nrw_pre1975_extract.py) ----------
nrw_pre75_path <- here(raw_path, "Nordrhein-Westfalen", "nrw_pre1975_kreis.csv")
nrw_pre75_dates <- c("1947" = "1947-04-20", "1950" = "1950-06-18", "1954" = "1954-06-27", "1958" = "1958-07-06", "1962" = "1962-07-08", "1966" = "1966-07-10", "1970" = "1970-06-14")

if (file.exists(nrw_pre75_path)) {
  nrw_pre75 <- read.csv(nrw_pre75_path, colClasses = "character")

  ## 1966/1970 use the verified derived transcription below.
  nrw_pre75 <- nrw_pre75[!nrw_pre75$election_year %in% c("1966", "1970"), ]

  nrw_pre75_party_map <- c(
    cdu = "cdu", spd = "spd", fdp = "fdp",
    dkp = "dkp", npd = "npd", zentrum = "zentrum", uap = "uap", fsu = "fsu",
    dg = "dg", dfu = "dfu", gdp = "gdp", parteilose = "parteilose",
    bdd = "bdd", dp = "dp", drp = "drp", dsu = "dsu",
    bhe = "bhe", kpd = "kpd",
    rsf = "rsf", srp = "srp", csab = "csab", unabhaengige = "unabhaengige",
    rwvp = "rwvp"
  )

  for (ocr_yr in unique(nrw_pre75$election_year)) {
    yr_data <- nrw_pre75[nrw_pre75$election_year == ocr_yr, ]
    if (nrow(yr_data) == 0) next

    ## Synthetic AGS: 050xx000 (RB "0" unused in NRW, so no collision)
    ags_syn <- paste0("050", sprintf("%02d", seq_len(nrow(yr_data))), "000")

    result <- tibble(
      ags             = ags_syn,
      eligible_voters = as.numeric(yr_data$eligible_voters),
      number_voters   = as.numeric(yr_data$number_voters),
      invalid_votes   = as.numeric(yr_data$invalid_votes),
      valid_votes     = as.numeric(yr_data$valid_votes)
    )

    ## Clamp negative invalid_votes to NA (OCR artefacts)
    result$invalid_votes[result$invalid_votes < 0] <- NA_real_

    for (ocr_col in names(nrw_pre75_party_map)) {
      std_name <- nrw_pre75_party_map[[ocr_col]]
      if (ocr_col %in% names(yr_data)) {
        votes <- as.numeric(yr_data[[ocr_col]])
        votes[is.na(votes)] <- 0
      } else {
        votes <- rep(0, nrow(yr_data))
      }
      result[[paste0(std_name, "_n")]] <- votes
      result[[std_name]] <- votes / result$valid_votes
    }

    mapped_n_cols <- paste0(unique(nrw_pre75_party_map), "_n")
    mapped_n_cols <- mapped_n_cols[mapped_n_cols %in% names(result)]
    result <- result |>
      mutate(
        other_n = valid_votes - rowSums(across(all_of(mapped_n_cols)), na.rm = TRUE),
        other_n = pmax(other_n, 0, na.rm = TRUE),
        other   = other_n / valid_votes
      )

    result <- result |>
      mutate(
        election_year = as.integer(ocr_yr),
        state = "05",
        election_date = as.Date(nrw_pre75_dates[ocr_yr]),
        turnout = number_voters / eligible_voters,
        cdu_csu = cdu
      ) |>
      select(-ends_with("_n"))

    cat("NRW", ocr_yr, "(Kreis) ...", nrow(result), "Kreise,",
        round(sum(result$valid_votes, na.rm = TRUE)), "VV\n")
    nrw_results[[ocr_yr]] <- result
  }
}

## Source-verified Table 2 totals, including postal votes; no OCR estimates.
source("code/state_elections/nrw_verified.R")
nrw_results <- c(nrw_results, gerda_nrw_verified_results())

## ---------- XLSX: 1975-2022 (municipality level) ----------
for (yr in names(nrw_dates)) {
  cat("NRW", yr, "...")

  ## Find the file: old format = single file, new format = Wahlbeteiligung
  if (as.integer(yr) <= 2005) {
    nrw_file <- list.files(nrw_raw_path,
      pattern = paste0(yr, "_Landtagswahl\\.xlsx$"),
      full.names = TRUE, recursive = TRUE)
  } else {
    nrw_file <- list.files(nrw_raw_path,
      pattern = paste0(yr, "_Landtagswahl_Wahlbeteiligung\\.xlsx$"),
      full.names = TRUE, recursive = TRUE)
  }

  nrw_raw <- read_excel(nrw_file, col_names = FALSE, .name_repair = "minimal")

  ## Header structure: row 5 = party names, row 7 = election date, row 8+ = data
  r5 <- as.character(nrw_raw[5, ])
  nrw_data <- nrw_raw[8:nrow(nrw_raw), ]

  ## Column layout (same for both formats):
  ## Col 1 = AGS, Col 2 = Name, Col 3 = Wahlberechtigte (EV),
  ## Col 4 = Wähler, Col 5 = Gültige Stimmen / Zweitstimmen Insgesamt
  ## Cols 6+ = Party vote counts
  ags_raw <- as.character(nrw_data[[1]])
  ags_nchar <- nchar(ags_raw)

  ## Keep only municipality-level rows:
  ## - 8-digit: municipalities within Kreise
  ## - 5-digit: kreisfreie Städte (pad to 8 digits with "000")
  ## Exclude: 2-digit (state), 3-digit (Regierungsbezirk), 5-digit Kreise
  ## Kreise have 8-digit sub-entries; kreisfreie Städte do NOT.
  ## Identify 5-digit entries that are kreisfreie Städte (no 8-digit sub-rows)
  is_5digit <- ags_nchar == 5 & !is.na(ags_raw)
  is_8digit <- ags_nchar == 8 & !is.na(ags_raw)

  # A 5-digit AGS is kreisfrei if no 8-digit entry starts with it
  ags_5 <- ags_raw[is_5digit]
  ags_8_prefixes <- unique(substr(ags_raw[is_8digit], 1, 5))
  kreisfrei_5 <- ags_5[!ags_5 %in% ags_8_prefixes]

  keep <- (is_8digit) | (is_5digit & ags_raw %in% kreisfrei_5)
  nrw_data <- nrw_data[keep, ]
  ags_kept <- ags_raw[keep]

  # Pad 5-digit kreisfreie Städte to 8 digits
  ags_vec <- ifelse(nchar(ags_kept) == 5, paste0(ags_kept, "000"), ags_kept)

  eligible <- nrw_safe_num(nrw_data[[3]])
  voters   <- nrw_safe_num(nrw_data[[4]])
  valid_v  <- nrw_safe_num(nrw_data[[5]])
  invalid  <- voters - valid_v  # No separate invalid column

  ## Drop rows with no data ("-" entries due to Städteregion Aachen reform)
  ## Pre-2010: 05334xxx entries have "-"; 2010+: 05313/05354xxx have "-"
  has_data <- !is.na(eligible)
  nrw_data <- nrw_data[has_data, ]
  ags_vec  <- ags_vec[has_data]
  eligible <- eligible[has_data]
  voters   <- voters[has_data]
  valid_v  <- valid_v[has_data]
  invalid  <- invalid[has_data]

  ## Map party columns (col 6 onwards, skip "Insgesamt" and "Sonstige"/"Sonstige Parteien")
  party_start <- 6
  party_end <- ncol(nrw_raw)
  party_cols_idx <- party_start:party_end
  party_names_raw <- r5[party_cols_idx]

  ## Map each party column to standard name (skip aggregates)
  party_std <- vapply(party_names_raw, function(pn) {
    if (is.na(pn) || pn == "") return(NA_character_)
    if (grepl("^Insgesamt$|^Sonstige|^Summe", trimws(pn), ignore.case = TRUE)) return(NA_character_)
    nrw_map_party(pn)
  }, character(1), USE.NAMES = FALSE)

  mapped_votes <- list()
  for (i in seq_along(party_cols_idx)) {
    std <- party_std[i]
    if (!is.na(std)) {
      v <- nrw_safe_num(nrw_data[[party_cols_idx[i]]])
      if (std %in% names(mapped_votes)) {
        mapped_votes[[std]] <- mapped_votes[[std]] + ifelse(is.na(v), 0, v)
      } else {
        mapped_votes[[std]] <- v
      }
    }
  }

  result <- tibble(
    ags = ags_vec,
    election_year = as.integer(yr),
    state = "05",
    election_date = as.Date(nrw_dates[yr]),
    eligible_voters = eligible,
    number_voters = voters,
    valid_votes = valid_v,
    invalid_votes = invalid
  )

  for (std_name in names(mapped_votes)) {
    result[[paste0(std_name, "_n")]] <- mapped_votes[[std_name]]
  }
  count_cols <- paste0(names(mapped_votes), "_n")
  mapped_sum <- rowSums(result[count_cols], na.rm = TRUE)
  result$other_n <- pmax(valid_v - mapped_sum, 0, na.rm = TRUE)

  # Aggregate duplicate AGS (shouldn't happen but safety check)
  count_cols_all <- c(count_cols, "other_n")
  if (any(duplicated(result$ags))) {
    result <- result |>
      group_by(ags) |>
      summarise(
        election_year = first(election_year), state = first(state),
        election_date = first(election_date),
        eligible_voters = sum(eligible_voters, na.rm = TRUE),
        number_voters   = sum(number_voters, na.rm = TRUE),
        valid_votes     = sum(valid_votes, na.rm = TRUE),
        invalid_votes   = sum(invalid_votes, na.rm = TRUE),
        across(any_of(count_cols_all), ~ sum(.x, na.rm = TRUE)),
        .groups = "drop"
      )
  }

  # Shares
  result <- result |> mutate(turnout = number_voters / eligible_voters)
  for (std_name in c(names(mapped_votes), "other")) {
    result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
  }
  result$cdu_csu <- result$cdu
  result <- result |> select(-ends_with("_n"))

  cat(nrow(result), "munis,", round(sum(result$eligible_voters, na.rm = TRUE)), "EV\n")
  nrw_results[[yr]] <- result
}

all_states[["nrw"]] <- bind_rows(nrw_results)
cat("NRW total:", nrow(all_states[["nrw"]]), "rows\n\n")


###############################################################################
####                       Niedersachsen (03)                              ####
###############################################################################

cat("=== NIEDERSACHSEN ===\n")

ni_raw_path <- file.path(raw_path, "Niedersachsen")

ni_map_party <- function(pname) normalise_party(pname)

## NI ZS party column mapping (vals index → party name)
## Header: cols 5-8 = CDU, SPD, GRÜNE, FDP; col 9 = Sonstige (aggregate, skip);
## cols 10-52 = individual parties under Sonstige
ni_zs_party_map <- c(
  "4" = "CDU", "5" = "SPD", "6" = "GRÜNE", "7" = "FDP",
  # Col 9 (vals[8]) = Sonstige aggregate — skip
  "9" = "AfD", "10" = "BüSo", "11" = "Bündnis C",
  "12" = "Bündnis Grundeinkommen", "13" = "DDP", "14" = "Deutsche Mitte",
  "15" = "dieBasis", "16" = "DIE FRAUEN", "17" = "DIE FREIHEIT",
  "18" = "Die Friesen", "19" = "DIE HAIE", "20" = "Die Humanisten",
  "21" = "Die Linke", "22" = "Die PARTEI", "23" = "Die Weissen",
  "24" = "DKP", "25" = "DP", "26" = "Einzelbewerber", "27" = "FAMILIE",
  "28" = "Freie Wähler", "29" = "Gesundheitsforschung", "30" = "GRAUE",
  "31" = "DIE GRAUEN", "32" = "LKR", "33" = "MDU", "34" = "NEIN",
  "35" = "NPD", "36" = "ÖDP", "37" = "PBC", "38" = "PIRATEN",
  "39" = "REP", "40" = "RRP", "41" = "Schill", "42" = "SGV",
  "43" = "sonstige", "44" = "Team Todenhöfer", "45" = "SFP",
  "46" = "STATT Partei", "47" = "Tierschutzpartei", "48" = "Volksabstimmung",
  "49" = "V-Partei³", "50" = "VOLT", "51" = "ZENTRUM"
)

## Helper: classify NI entities and return indices to keep
## Keeps: Mitgliedsgemeinde (indented 6d), Einheitsgemeinde (non-indented 6d, suffix<400),
##        kreisfreie Städte (3d, no 6d sub-entries)
## Skips: Samtgemeinde (6d, suffix>=400), Kreise (3d with sub-entries),
##        state/region aggregates (1d)
ni_keep_entities <- function(entities, codes, code_lengths, is_indented) {
  codes_6d <- codes[code_lengths == 6]
  prefixes_3d <- unique(substr(codes_6d, 1, 3))
  codes_3d <- codes[code_lengths == 3]
  kreisfrei_3d <- codes_3d[!codes_3d %in% prefixes_3d]

  keep <- rep(FALSE, length(entities))
  for (i in seq_along(entities)) {
    cl <- code_lengths[i]
    c <- codes[i]
    if (cl == 6) {
      suffix <- as.numeric(substr(c, 4, 6))
      if (is_indented[i]) keep[i] <- TRUE
      else if (suffix < 400) keep[i] <- TRUE
    } else if (cl == 3 && c %in% kreisfrei_3d) {
      keep[i] <- TRUE
    }
  }
  keep
}

## Helper: construct 8-digit AGS from NI code
ni_make_ags <- function(code) {
  if (nchar(code) == 3) paste0("03", code, "000") else paste0("03", code)
}

## ---- Individual ZS files (1998-2022, all use 2021 Gebietsstand) ----
## All files are SpreadsheetML XML with identical column layout:
## Col 2=EV, 3=Wähler, 4=Gültige, 5=CDU, 6=SPD, 7=GRÜNE, 8=FDP,
## 9=Sonstige, 10=AfD, ..., 22=Die Linke (fixed positions across all years)

ni_parse_zs <- function(filepath) {
  lines <- readLines(filepath, warn = FALSE)

  entity_idx <- grep('MergeAcross="51"', lines)

  entities <- sapply(entity_idx, function(i) {
    m <- regmatches(lines[i], gregexpr("<Data[^>]*>([^<]*)</Data>", lines[i]))[[1]]
    if (length(m) == 0) return("")
    sub("<Data[^>]*>", "", sub("</Data>", "", m[1]))
  })

  codes <- sub("\\s+.*", "", trimws(entities))
  code_lengths <- nchar(codes)
  is_indented <- grepl("^\\s", entities)
  keep <- ni_keep_entities(entities, codes, code_lengths, is_indented)

  ## Samtgemeinde -> its member Gemeinden, by document order: a Samtgemeinde row
  ## (6-digit, not indented, suffix >= 400) is followed by its indented members.
  ## The Samtgemeinde row is NOT just their sum: postal votes in Niedersachsen
  ## are counted at Samtgemeinde level, so the row also carries a Briefwahl
  ## residual that belongs to no single member. Dropping the row therefore
  ## deleted those votes outright -- 167,833 voters (4.6%) in 2022, growing with
  ## the postal share (969 in 1998). The residual is returned here and
  ## distributed over the members below.
  sg_members <- list()
  cur_sg <- NA_character_
  for (i in seq_along(codes)) {
    if (code_lengths[i] == 6 && !is_indented[i] &&
        !is.na(suppressWarnings(as.numeric(substr(codes[i], 4, 6)))) &&
        as.numeric(substr(codes[i], 4, 6)) >= 400) {
      cur_sg <- codes[i]
      sg_members[[cur_sg]] <- character(0)
    } else if (code_lengths[i] == 6 && is_indented[i] && !is.na(cur_sg)) {
      sg_members[[cur_sg]] <- c(sg_members[[cur_sg]], codes[i])
    } else if (!is_indented[i]) {
      cur_sg <- NA_character_
    }
  }

  extract_row_values <- function(eidx) {
    search_end <- min(eidx + 10, length(lines))
    hit <- grep("Anzahl</Data>", lines[(eidx + 1):search_end])
    if (length(hit) == 0) return(rep(NA_real_, 51))
    anzahl_line <- eidx + hit[1]
    row_end <- anzahl_line - 1 +
      grep("</Row>", lines[anzahl_line:min(anzahl_line + 60, length(lines))])[1]
    row_block <- paste(lines[anzahl_line:row_end], collapse = "")
    m <- regmatches(row_block, gregexpr("<Data[^>]*>([^<]*)</Data>", row_block))[[1]]
    vals <- sub("<Data[^>]*>", "", sub("</Data>", "", m))
    vals <- vals[-1]
    suppressWarnings(as.numeric(vals))
  }

  results <- vector("list", sum(keep))
  j <- 0
  for (i in which(keep)) {
    j <- j + 1
    vals <- extract_row_values(entity_idx[i])
    ags <- ni_make_ags(codes[i])
    row_data <- tibble(
      ags = ags,
      eligible_voters = vals[1], number_voters = vals[2], valid_votes = vals[3]
    )
    ## Extract all party columns from ni_zs_party_map
    for (vi in names(ni_zs_party_map)) {
      idx <- as.integer(vi)
      pname <- ni_zs_party_map[vi]
      std <- normalise_party(pname)
      col_n <- paste0(std, "_n")
      v <- if (idx <= length(vals)) vals[idx] else NA_real_
      if (col_n %in% names(row_data)) {
        row_data[[col_n]] <- row_data[[col_n]] + ifelse(is.na(v), 0, v)
      } else {
        row_data[[col_n]] <- v
      }
    }
    results[[j]] <- row_data
  }
  out <- bind_rows(results)

  ## --- Samtgemeinde Briefwahl residual = SG row minus the sum of its members --
  value_cols <- setdiff(names(out), "ags")
  pool_rows <- list()
  member_map <- list()
  for (sg in names(sg_members)) {
    mem <- sg_members[[sg]]
    if (!length(mem)) next
    i_sg <- which(codes == sg & !is_indented)[1]
    if (is.na(i_sg)) next
    v_sg <- extract_row_values(entity_idx[i_sg])
    row_sg <- tibble(ags = ni_make_ags(sg),
                     eligible_voters = v_sg[1], number_voters = v_sg[2],
                     valid_votes = v_sg[3])
    for (vi in names(ni_zs_party_map)) {
      idx <- as.integer(vi)
      col_n <- paste0(normalise_party(ni_zs_party_map[vi]), "_n")
      v <- if (idx <= length(v_sg)) v_sg[idx] else NA_real_
      row_sg[[col_n]] <- if (col_n %in% names(row_sg))
        row_sg[[col_n]] + ifelse(is.na(v), 0, v) else v
    }
    mem_ags <- vapply(mem, ni_make_ags, character(1), USE.NAMES = FALSE)
    sub <- out[out$ags %in% mem_ags, , drop = FALSE]
    resid <- row_sg
    for (cl in value_cols) {
      if (!cl %in% names(resid)) next
      resid[[cl]] <- sum(row_sg[[cl]], na.rm = TRUE) - sum(sub[[cl]], na.rm = TRUE)
    }
    resid$pool_code <- sg
    member_map[[sg]] <- mem_ags
    pool_rows[[sg]] <- resid
  }
  attr(out, "ni_pool") <- if (length(pool_rows)) bind_rows(pool_rows) else NULL
  attr(out, "ni_members") <- member_map
  out
}

ni_zs_dates <- c(
  "1998" = "1998-03-01", "2003" = "2003-02-02", "2008" = "2008-01-27",
  "2013" = "2013-01-20", "2017" = "2017-10-15", "2022" = "2022-10-09"
)

ni_results <- list()

## Gemeinden the source counts inside a neighbour: every cell of their row is
## "-". Only NI 2017 has any (checked 1998-2022): Beierstedt and Gevensleben in
## Samtgemeinde Heeseberg. The source does not name the receiver, but the SG's
## 3,108 electors are exactly Jerxheim (1,766) + Söllingen (1,342), and
## Jerxheim's electorate is 942 in 2013 and 881 in 2022 -- both donors are in
## Jerxheim. Kept as NA rows and flagged like RP 2026 (flag_pooled); the pairs
## are written to data/state_elections/metadata/ni_pooled_municipalities.csv.
ni_pooled <- tibble::tribble(
  ~election_year, ~donor_ags, ~donor_name, ~receiver_ags, ~receiver_name, ~reason,
  2017L, "03154002", "Beierstedt", "03154012", "Jerxheim", "receiver inferred from Samtgemeinde electorate",
  2017L, "03154006", "Gevensleben", "03154012", "Jerxheim", "receiver inferred from Samtgemeinde electorate"
)

for (yr in names(ni_zs_dates)) {
  cat("NI", yr, "...")
  zs_file <- list.files(ni_raw_path, pattern = paste0(yr, ".*_ZS[.]xml$"),
                        full.names = TRUE, recursive = TRUE)
  df <- ni_parse_zs(zs_file)

  ## The pinned donors must be exactly the rows the source leaves empty, so a
  ## re-issued file that fills them (or empties others) stops the run.
  ni_pin <- ni_pooled[ni_pooled$election_year == as.integer(yr), ]
  ni_empty <- df$ags[is.na(df$eligible_voters) & is.na(df$valid_votes)]
  if (!setequal(ni_empty, ni_pin$donor_ags)) {
    stop("NI ", yr, ": rows without counts (", paste(ni_empty, collapse = ", "),
         ") differ from the pinned pooled donors (",
         paste(ni_pin$donor_ags, collapse = ", "), ")")
  }

  ## Distribute the Samtgemeinde Briefwahl residual over the member Gemeinden
  ## (weighted by eligible voters, as elsewhere in this script). Only the vote
  ## counts move: the residual's own tiny eligible-voter component is left
  ## alone, because a postal voter is already in their Gemeinde's electorate.
  ni_pool <- attr(df, "ni_pool")
  ni_members <- attr(df, "ni_members")
  if (!is.null(ni_pool) && nrow(ni_pool) > 0) {
    ## Invalid votes travel with the pool (voters - valid, as below), so that
    ## each receiver keeps voters = valid + invalid and valid = its party votes.
    df$invalid_votes <- df$number_voters - df$valid_votes
    ni_pool$invalid_votes <- ni_pool$number_voters - ni_pool$valid_votes
    stopifnot(all(ni_pool$invalid_votes >= 0, na.rm = TRUE))
    alloc_cols <- c("number_voters", "valid_votes", "invalid_votes",
                    grep("_n$", names(df), value = TRUE))
    df <- allocate_pooled_counts(as.data.frame(df), as.data.frame(ni_pool),
                                 alloc_cols, label = paste("NI", yr, "Samtgemeinde-Briefwahl"),
                                 members = ni_members)
    df <- tibble::as_tibble(df)
  }

  df$invalid_votes <- df$number_voters - df$valid_votes

  ## Identify all _n party columns
  n_cols <- grep("_n$", names(df), value = TRUE)
  mapped_sum <- rowSums(df[n_cols], na.rm = TRUE)
  df$other_n <- pmax(df$valid_votes - mapped_sum, 0, na.rm = TRUE)
  n_cols <- c(n_cols, "other_n")

  ## Build result with meta + shares
  result <- tibble(
    ags = df$ags, election_year = as.integer(yr), state = "03",
    election_date = as.Date(ni_zs_dates[yr]),
    eligible_voters = df$eligible_voters, number_voters = df$number_voters,
    valid_votes = df$valid_votes, invalid_votes = df$invalid_votes,
    turnout = df$number_voters / df$eligible_voters
  )
  for (col_n in n_cols) {
    share_name <- sub("_n$", "", col_n)
    result[[share_name]] <- df[[col_n]] / df$valid_votes
  }
  result$cdu_csu <- result$cdu
  result$flag_pooled <- as.integer(result$ags %in% c(ni_pin$donor_ags, ni_pin$receiver_ags))

  cat(nrow(result), "munis,", sum(result$eligible_voters, na.rm = TRUE), "EV\n")
  ni_results[[yr]] <- result
}
fwrite(ni_pooled, "data/state_elections/metadata/ni_pooled_municipalities.csv")

## ---- Compilation file (1974-1994, historical Gebietsstand) ----
## SpreadsheetML with 10 data columns: EV, Wähler, Gültige, CDU, SPD, FDP, GRÜNE,
## Sonstige, ödp, ABG. Entity blocks: name → "Stimmen" → data rows → "Anteile".
## 1974-1986: single vote (no I/II). 1990-1994: I=Erststimme, II=Zweitstimme.
## We use II for 1990+; 1998 rows are skipped (use individual file instead).

ni_comp_dates <- c(
  "1974" = "1974-06-09", "1978" = "1978-06-04", "1982" = "1982-03-21",
  "1986" = "1986-06-15", "1990" = "1990-05-13", "1994" = "1994-03-13"
)

ni_comp_file <- list.files(ni_raw_path, pattern = "1974-1998.*_ES[.]xml$",
                           full.names = TRUE, recursive = TRUE)
ni_comp_lines <- readLines(ni_comp_file, warn = FALSE)

# Find all MergeAcross="10" rows (entity names, Stimmen, Anteile labels)
ni_comp_merge_idx <- grep('MergeAcross="10"', ni_comp_lines)
ni_comp_merge_text <- sapply(ni_comp_merge_idx, function(i) {
  m <- regmatches(ni_comp_lines[i],
                  gregexpr("<Data[^>]*>([^<]*)</Data>", ni_comp_lines[i]))[[1]]
  if (length(m) == 0) return("")
  sub("<Data[^>]*>", "", sub("</Data>", "", m[1]))
})

ni_comp_is_geo <- !grepl("Stimmen|Anteile", ni_comp_merge_text)
ni_comp_geo_idx <- ni_comp_merge_idx[ni_comp_is_geo]
ni_comp_geo_names <- ni_comp_merge_text[ni_comp_is_geo]
ni_comp_stim_idx <- ni_comp_merge_idx[grepl("Stimmen", ni_comp_merge_text)]
ni_comp_antl_idx <- ni_comp_merge_idx[grepl("Anteile", ni_comp_merge_text)]

ni_comp_codes <- sub("\\s+.*", "", trimws(ni_comp_geo_names))
ni_comp_code_lens <- nchar(ni_comp_codes)
ni_comp_indented <- grepl("^\\s", ni_comp_geo_names)
ni_comp_keep <- ni_keep_entities(ni_comp_geo_names, ni_comp_codes,
                                 ni_comp_code_lens, ni_comp_indented)

cat("NI compilation: keeping", sum(ni_comp_keep), "of",
    length(ni_comp_geo_names), "entities\n")

for (ki in which(ni_comp_keep)) {
  ags <- ni_make_ags(ni_comp_codes[ki])
  stim_line <- ni_comp_stim_idx[ki]
  antl_line <- ni_comp_antl_idx[ki]

  block <- ni_comp_lines[(stim_line + 1):(antl_line - 1)]
  row_starts <- grep("<Row>", block)

  prev_i_data <- NULL
  for (rs in row_starts) {
    data_line <- stim_line + rs
    row_end <- data_line - 1 +
      grep("</Row>", ni_comp_lines[data_line:min(data_line + 20,
           length(ni_comp_lines))])[1]
    if (is.na(row_end)) next
    row_block <- paste(ni_comp_lines[data_line:row_end], collapse = "")
    m <- regmatches(row_block,
                    gregexpr("<Data[^>]*>([^<]*)</Data>", row_block))[[1]]
    vals_raw <- sub("<Data[^>]*>", "", sub("</Data>", "", m))
    label <- trimws(vals_raw[1])
    vals_raw <- vals_raw[-1]
    suppressWarnings(vals <- as.numeric(vals_raw))

    if (grepl("^LW", label)) {
      date_part <- sub("^LW\\s+", "", sub("\\s+I$", "", label))
      date_parts <- strsplit(trimws(date_part), "\\.")[[1]]
      if (length(date_parts) != 3) next
      year_2d <- as.integer(date_parts[3])
      year <- if (year_2d >= 70) 1900 + year_2d else 2000 + year_2d
      if (year == 1998) next

      if (year < 1990) {
        # Single vote: cols = EV, Wähler, Gültige, CDU, SPD, FDP, GRÜNE,
        # Sonstige(agg), ödp, ABG
        valid_v <- vals[3]
        odp_v <- if (length(vals) >= 9) vals[9] else NA_real_
        abg_v <- if (length(vals) >= 10) vals[10] else NA_real_
        mapped_sum <- sum(vals[4:7], na.rm = TRUE) +
          sum(c(odp_v, abg_v), na.rm = TRUE)
        other_n <- max(valid_v - mapped_sum, 0, na.rm = TRUE)
        result <- tibble(
          ags = ags, election_year = as.integer(year), state = "03",
          election_date = as.Date(ni_comp_dates[as.character(year)]),
          eligible_voters = vals[1], number_voters = vals[2],
          valid_votes = valid_v, invalid_votes = vals[2] - valid_v,
          turnout = vals[2] / vals[1],
          cdu = vals[4] / valid_v, spd = vals[5] / valid_v,
          fdp = vals[6] / valid_v,
          gruene = if (!is.na(vals[7])) vals[7] / valid_v else NA_real_,
          odp = if (!is.na(odp_v)) odp_v / valid_v else NA_real_,
          other = other_n / valid_v
        )
        result$cdu_csu <- result$cdu
        ni_results[[paste0(year, "_", ags)]] <- result
      } else {
        prev_i_data <- list(ev = vals[1], voters = vals[2], year = year)
      }
    } else if (label == "II" && !is.null(prev_i_data)) {
      year <- prev_i_data$year
      if (year == 1998) { prev_i_data <- NULL; next }
      # II row: vals[1:2] = NA (empty EV/Wähler), vals[3]=Gültige, vals[4:7]=parties
      valid_v <- vals[3]
      odp_v <- if (length(vals) >= 9) vals[9] else NA_real_
      abg_v <- if (length(vals) >= 10) vals[10] else NA_real_
      mapped_sum <- sum(vals[4:7], na.rm = TRUE) +
        sum(c(odp_v, abg_v), na.rm = TRUE)
      other_n <- max(valid_v - mapped_sum, 0, na.rm = TRUE)
      result <- tibble(
        ags = ags, election_year = as.integer(year), state = "03",
        election_date = as.Date(ni_comp_dates[as.character(year)]),
        eligible_voters = prev_i_data$ev,
        number_voters = prev_i_data$voters,
        valid_votes = valid_v,
        invalid_votes = prev_i_data$voters - valid_v,
        turnout = prev_i_data$voters / prev_i_data$ev,
        cdu = vals[4] / valid_v, spd = vals[5] / valid_v,
        fdp = vals[6] / valid_v, gruene = vals[7] / valid_v,
        odp = if (!is.na(odp_v)) odp_v / valid_v else NA_real_,
        other = other_n / valid_v
      )
      result$cdu_csu <- result$cdu
      ni_results[[paste0(year, "_", ags)]] <- result
      prev_i_data <- NULL
    }
  }
}

all_states[["ni"]] <- bind_rows(ni_results)

## Remove Samtgemeinde Sottrum aggregate row (03357406)
## SG-level votes are separate from member Gemeinden; this AGS doesn't exist
## in any crosswalk year and cannot be harmonized.
sg_mask <- all_states[["ni"]]$ags == "03357406"
if (any(sg_mask)) {
  cat("  Removing", sum(sg_mask), "SG Sottrum rows (03357406)\n")
  all_states[["ni"]] <- all_states[["ni"]][!sg_mask, ]
}

cat("Niedersachsen total:", nrow(all_states[["ni"]]), "rows\n\n")


###############################################################################
####                          Berlin (11)                                  ####
###############################################################################

cat("=== BERLIN ===\n")

be_raw_path <- file.path(raw_path, "Berlin")

## "Die Urbane." (2026) is the party that the 2021 and 2023 files call "du."
be_map_party <- function(pname) normalise_party(sub("^Die Urbane\\.?$", "du.", pname))

be_dates <- c(
  "1990" = "1990-12-02", "1995" = "1995-10-22", "1999" = "1999-10-10",
  "2001" = "2001-10-21", "2006" = "2006-09-17", "2011" = "2011-09-18",
  "2016" = "2016-09-18", "2021" = "2021-09-26", "2023" = "2023-02-12",
  "2026" = "2026-09-20"
)

be_results <- list()
be_files <- list.files(be_raw_path, pattern = "\\.(xlsx|xls)$", full.names = TRUE)
be_files <- be_files[grepl("AGH|1990_AGH", basename(be_files)) &
                       !grepl("1992", basename(be_files))]

for (f in sort(be_files)) {
  yr <- regmatches(basename(f), regexpr("[0-9]{4}", basename(f)))
  cat("BE", yr, "...")

  sheets <- excel_sheets(f)
  sheet <- if ("AGH_W2" %in% sheets) "AGH_W2" else "Zweitstimme"
  raw <- suppressWarnings(read_excel(f, sheet = sheet))
  cols <- names(raw)

  ev_col      <- grep("Wahlberechtigte.*insgesamt", cols, value = TRUE)[1]
  voter_col   <- grep("^W.hler$|^W.hlende$", cols, value = TRUE)[1]
  valid_col   <- grep("G.ltige Stimmen", cols, value = TRUE)[1]
  invalid_col <- grep("Ung.ltige Stimmen", cols, value = TRUE)[1]

  # Briefwahl rows have EV = 0; include them for votes but not EV
  wba_col <- grep("Wahlbezirksart", cols, value = TRUE)[1]
  if (!is.na(wba_col)) {
    is_brief <- grepl("Brief|^B$", as.character(raw[[wba_col]]))
  } else {
    is_brief <- rep(FALSE, nrow(raw))
  }

  ev_vals  <- as.numeric(raw[[ev_col]])
  eligible <- sum(ev_vals[!is_brief & ev_vals > 0], na.rm = TRUE)
  voters   <- sum(as.numeric(raw[[voter_col]]), na.rm = TRUE)
  valid_v  <- sum(as.numeric(raw[[valid_col]]), na.rm = TRUE)
  invalid  <- sum(as.numeric(raw[[invalid_col]]), na.rm = TRUE)

  # Party columns: everything after the last voting meta column
  meta_positions <- na.omit(match(c(ev_col, voter_col, valid_col, invalid_col), cols))
  skip_cols <- grep("Wahlberechtigte A|W.hler B|W.hlende B", cols)
  party_col_indices <- setdiff((max(meta_positions) + 1):length(cols), skip_cols)
  party_col_names <- cols[party_col_indices]

  ## Skip aggregate columns (Sonstige, Summe, Insgesamt)
  party_col_names <- party_col_names[
    !grepl("^Sonstige$|^Summe$|^Insgesamt$|^Übrige$", party_col_names, ignore.case = TRUE)
  ]

  mapped_votes <- list()
  for (pc in party_col_names) {
    std <- be_map_party(pc)
    v <- sum(as.numeric(raw[[pc]]), na.rm = TRUE)
    if (std %in% names(mapped_votes)) {
      mapped_votes[[std]] <- mapped_votes[[std]] + v
    } else {
      mapped_votes[[std]] <- v
    }
  }

  mapped_sum <- sum(unlist(mapped_votes), na.rm = TRUE)
  other_v <- max(valid_v - mapped_sum, 0)

  result <- tibble(
    ags = "11000000", election_year = as.integer(yr), state = "11",
    election_date = as.Date(be_dates[yr]),
    eligible_voters = eligible, number_voters = voters,
    valid_votes = valid_v, invalid_votes = invalid,
    turnout = voters / eligible
  )
  for (std_name in names(mapped_votes)) {
    result[[std_name]] <- mapped_votes[[std_name]] / valid_v
  }
  result$other <- other_v / valid_v
  result$cdu_csu <- result$cdu

  cat(nrow(result), "row, EV=", eligible, "\n")
  be_results[[yr]] <- result
}

all_states[["be"]] <- bind_rows(be_results)
cat("Berlin total:", nrow(all_states[["be"]]), "rows\n\n")


###############################################################################
####  Bremen (HB, state 04)  — 6 elections: 1999-2023, 2 municipalities   ####
###############################################################################
##
## Bremen has 2 municipalities: Stadt Bremen (04011000) and Bremerhaven (04012000).
## Multiple format eras:
##  - 2015 & 2019: CSV files, 5-vote Kumulieren/Panaschieren system.
##       Separate files for Bremen and BHV. Party votes in Dx_SUMME_LISTE_KANDIDATEN.
##       valid_votes = D2 column = total Personenstimmen.
##  - 1999, 2003, 2007: XLS files with single-vote system. Combined Bremen+BHV in
##       one file, split by "WAHLBEREICH BREMERHAVEN" marker row. OT-level data
##       aggregated per municipality.
##  - 2023: XLSX summary files (one per municipality). German number format (dots as
##       thousands separators). Explicit "Gültige Stimmen" row for valid votes.
##  - Pre-1995 files are BIFF format (unreadable). 2011 only available as PDF.
##
## NOTE: Since 2011, Bremen uses a 5-vote system where valid_votes = total
## Personenstimmen, which greatly exceeds the number of voters (5× ballots).

hb_map_party <- function(pname) {
  p <- trimws(pname)
  ## Skip meta rows and aggregate labels
  if (grepl("^Wahlberechtigte|^W.hler|^Ung.ltige|^G.ltige|^Wahl zur|^Stimmen|^Enderg",
            p, ignore.case = TRUE)) return(NA_character_)
  normalise_party(p)
}

hb_german_num <- function(x) {
  x <- as.character(x)
  x <- gsub("[.]", "", x)   # remove thousands separator
  x <- gsub(",", ".", x)     # convert decimal comma to point
  suppressWarnings(as.numeric(x))
}

hb_safe_num <- function(x) suppressWarnings(as.numeric(as.character(x)))

hb_raw_path <- "data/state_elections/raw/Landtagswahlen/Bremen"
hb_results <- list()

## ---- 1946-1995 converted XLSX (percentages, no cell headers) ----
## Source: Converted BIFF→XLSX files. Data is vote share percentages at Ortsteil
## level. Column headers are stored as graphical objects, not cell values.
## We use hardcoded party column assignments derived from the drawing XML.
## Strategy: extract aggregate "Stadt Bremen" and "Bremerhaven" summary rows,
## which already contain city-level totals (EV absolute, turnout %, party %).
## The files give no counts of voters or ballots. For 1947-1995 they come from
## the Statistisches Landesamt Bremen's table by Wahlbereich (Statistische
## Mitteilungen 123, Tabelle 4; raw/Landtagswahlen/Bremen/StaLA_Wahlbereiche_1947-2019/),
## transcribed to data/state_elections/metadata/bremen_official_counts_1947_1995.csv.
## 1946 (Stadt Bremen only, not in that table) keeps electorate x printed
## turnout, with valid_votes and invalid_votes NA.

hb_pre99_config <- list(
  "1946" = list(
    date = "1946-10-13",
    party_names = c("spd", "cdu", "bdv", "kpd", "unabhangige"),
    main_pattern = "1946\\.xlsx$", bhv_pattern = NULL
  ),
  "1947" = list(
    date = "1947-10-12",
    party_names = c("spd", "cdu", "bdv", "kpd", "fdp", "dp", "rsf", "unabhangige"),
    main_pattern = "1947\\.xlsx$", bhv_pattern = NULL
  ),
  "1951" = list(
    date = "1951-10-07",
    party_names = c("spd", "cdu", "fdp", "kpd", "dp", "bhe", "fsu", "srp", "wahlergemeinschaft"),
    main_pattern = "1951\\.xlsx$", bhv_pattern = NULL
  ),
  "1955" = list(
    date = "1955-10-09",
    party_names = c("spd", "cdu", "fdp", "dp", "kpd", "other"),
    main_pattern = "1955\\.xlsx$", bhv_pattern = NULL
  ),
  "1959" = list(
    date = "1959-10-11",
    party_names = c("spd", "cdu", "fdp", "dp", "drp", "other"),
    main_pattern = "1959\\.xlsx$", bhv_pattern = NULL
  ),
  "1963" = list(
    date = "1963-09-29",
    party_names = c("spd", "cdu", "fdp", "dp", "dfu", "gdp"),
    main_pattern = "1963\\.xlsx$", bhv_pattern = NULL
  ),
  "1967" = list(
    date = "1967-10-01",
    party_names = c("spd", "cdu", "fdp", "dp", "dfu", "npd"),
    main_pattern = "1967\\.xlsx$", bhv_pattern = NULL
  ),
  "1971" = list(
    date = "1971-10-10",
    party_names = c("spd", "cdu", "fdp", "npd", "dkp"),
    main_pattern = "1971\\.xlsx$", bhv_pattern = NULL
  ),
  "1975" = list(
    date = "1975-09-28",   # Statistische Mitteilungen 123, Tabelle 4 (was 1975-10-12)
    party_names = c("spd", "cdu", "fdp", "dkp", "npd", "other"),
    main_pattern = "1975\\.xlsx$", bhv_pattern = NULL
  ),
  "1979" = list(
    date = "1979-10-07",
    party_names = c("spd", "cdu", "fdp", "gruene", "gruene", "dkp", "other"),
    main_pattern = "1979\\.xlsx$", bhv_pattern = NULL
  ),
  "1983" = list(
    date = "1983-09-25",
    party_names = c("spd", "cdu", "fdp", "gruene", "gruene", "other"),
    main_pattern = "1983\\.xlsx$", bhv_pattern = NULL
  ),
  "1987" = list(
    date = "1987-09-13",
    party_names = c("spd", "cdu", "gruene", "fdp", "liste_d", "other"),
    main_pattern = "1987\\.xlsx$", bhv_pattern = NULL
  ),
  "1991" = list(
    date = "1991-09-29",
    party_names = c("spd", "cdu", "gruene", "fdp", "dvu", "rep", "other"),
    main_pattern = "1991\\.xlsx$", bhv_pattern = NULL
  ),
  "1995" = list(
    date = "1995-05-14",
    ## "Sonstige" (col 9) includes DVU+AfB as subcategories ("darunter").
    ## Mark "other" as _sonstige_incl to compute: other = Sonstige - DVU - AfB
    party_names = c("spd", "cdu", "gruene", "fdp", "_sonstige_incl", "dvu", "afb"),
    main_pattern = "1995_02\\.xlsx$",   # Stadt Bremen total is in _02 file
    bhv_pattern = "1995 BHV\\.xlsx$"
  )
)

hb_official <- read.csv("data/state_elections/metadata/bremen_official_counts_1947_1995.csv",
                        colClasses = c(ags = "character", election_date = "character"))
hb_official_used <- character(0)
## Replace electorate x printed turnout by the official counts. The source's own
## electorate and printed turnout must agree with the table (pinned exceptions:
## source_eligible_voters, source_turnout), so a changed source file stops here.
hb_apply_official <- function(res, src_ev, src_to) {
  off <- hb_official[hb_official$ags == res$ags &
                       hb_official$election_year == res$election_year, ]
  if (nrow(off) == 0) return(res)
  stopifnot(nrow(off) == 1,
            off$number_voters == off$invalid_votes + off$valid_votes,
            as.Date(off$election_date) == res$election_date)
  ev_src <- if (is.na(off$source_eligible_voters)) off$eligible_voters else off$source_eligible_voters
  if (!isTRUE(src_ev == ev_src))
    stop(sprintf("Bremen %s %d: source electorate %s, expected %s",
                 res$ags, res$election_year, src_ev, ev_src))
  to_off <- 100 * off$number_voters / off$eligible_voters
  to_ok <- if (is.na(off$source_turnout)) any(abs(src_to - round(to_off, 1:2)) < 1e-6) else
    abs(src_to - off$source_turnout) < 1e-6
  if (!isTRUE(to_ok))
    stop(sprintf("Bremen %s %d: source turnout %s, official %.3f",
                 res$ags, res$election_year, src_to, to_off))
  res$eligible_voters <- off$eligible_voters
  res$number_voters   <- off$number_voters
  res$invalid_votes   <- off$invalid_votes
  res$valid_votes     <- off$valid_votes
  res$turnout         <- off$number_voters / off$eligible_voters
  hb_official_used <<- c(hb_official_used, paste(res$ags, res$election_year))
  res
}

for (yr in names(hb_pre99_config)) {
  cfg <- hb_pre99_config[[yr]]
  cat("HB", yr, "...")

  ## --- Helper to extract aggregate row from an xlsx ---
  hb_extract_aggregate <- function(fpath, search_pattern) {
    raw <- read_excel(fpath, col_names = FALSE, .name_repair = "minimal")
    labels <- as.character(raw[[2]])
    # Find matching aggregate row
    idx <- grep(search_pattern, labels, ignore.case = TRUE)
    if (length(idx) == 0) return(NULL)
    # Use the LAST match (city total is usually after subtotals)
    row_idx <- idx[length(idx)]
    vals <- as.character(raw[row_idx, ])
    return(vals)
  }

  ## --- Read Stadt Bremen aggregate ---
  hb_main <- list.files(hb_raw_path, pattern = cfg$main_pattern, full.names = TRUE)
  if (length(hb_main) == 0) { cat("SKIP (no file)\n"); next }

  hb_row <- hb_extract_aggregate(hb_main[1], "Stadt Bremen")
  if (is.null(hb_row)) { cat("SKIP (no aggregate row)\n"); next }

  hb_ev <- hb_safe_num(gsub(" ", "", hb_row[3]))    # EV (may have space in number)
  hb_to <- hb_safe_num(gsub(",", ".", hb_row[4]))    # Turnout %
  hb_voters <- round(hb_ev * hb_to / 100)

  result_hb <- tibble(
    ags = "04011000", election_year = as.integer(yr), state = "04",
    election_date = as.Date(cfg$date),
    eligible_voters = hb_ev, number_voters = hb_voters,
    valid_votes = NA_real_, invalid_votes = NA_real_,
    turnout = hb_to / 100
  )

  # Extract party percentages from cols 5+
  sonstige_incl_pct <- 0
  for (pi in seq_along(cfg$party_names)) {
    col_idx <- 4 + pi
    pname <- cfg$party_names[pi]
    pval <- hb_safe_num(gsub(",", ".", gsub(" ", "", hb_row[col_idx])))
    if (pname == "_sonstige_incl") {
      # "Sonstige" that includes subcategories (e.g. DVU+AfB in 1995)
      sonstige_incl_pct <- ifelse(is.na(pval), 0, pval)
      next
    }
    if (is.na(pval) || pval == 0 || pname == "other") {
      if (pname == "other") result_hb$other <- ifelse(is.na(pval), 0, pval / 100)
      next
    }
    if (pname %in% names(result_hb)) {
      result_hb[[pname]] <- result_hb[[pname]] + pval / 100
    } else {
      result_hb[[pname]] <- pval / 100
    }
  }
  # If _sonstige_incl was used, compute other = sonstige - named subcategories
  if (sonstige_incl_pct > 0) {
    named_sub_pct <- sum(sapply(cfg$party_names, function(p) {
      if (p %in% c("_sonstige_incl", "other") || !p %in% names(result_hb)) return(0)
      # Only count subcategories that come AFTER _sonstige_incl in the config
      si_pos <- which(cfg$party_names == "_sonstige_incl")
      p_pos <- which(cfg$party_names == p)
      if (any(p_pos > si_pos)) return(result_hb[[p]][1] * 100) else return(0)
    }))
    result_hb$other <- max(sonstige_incl_pct - named_sub_pct, 0) / 100
  }
  # Official counts replacing a misprinted share (gerda_state_share_corrections()),
  # applied before the residual `other` and only while the source prints the
  # pinned value.
  hb_corr <- gerda_state_share_corrections()
  hb_corr <- hb_corr[hb_corr$state == "04" & hb_corr$ags == "04011000" &
                       hb_corr$election_year == as.integer(yr), ]
  for (ci in seq_len(nrow(hb_corr))) {
    p <- hb_corr$party[ci]
    stopifnot(p %in% names(result_hb),
              isTRUE(abs(result_hb[[p]] - hb_corr$source_share[ci]) < 1e-9))
    result_hb[[p]] <- hb_corr$votes[ci] / hb_corr$valid_votes[ci]
    cat(sprintf(" [%s corrected: %.4f -> %.4f]", p, hb_corr$source_share[ci], result_hb[[p]]))
  }
  # Compute "other" if not explicitly provided
  if (!"other" %in% names(result_hb)) {
    existing_pcols <- intersect(cfg$party_names[!cfg$party_names %in% c("other", "_sonstige_incl")], names(result_hb))
    party_sum <- if (length(existing_pcols) > 0) sum(unlist(result_hb[existing_pcols]), na.rm = TRUE) else 0
    result_hb$other <- max(1 - party_sum, 0)
  }
  result_hb$cdu_csu <- result_hb$cdu
  result_hb <- hb_apply_official(result_hb, hb_ev, hb_to)
  cat(sprintf(" HB:EV=%.0f", hb_ev))
  hb_results[[paste0(yr, "_04011000")]] <- result_hb

  ## --- Read Bremerhaven aggregate ---
  if (!is.null(cfg$bhv_pattern)) {
    bhv_file <- list.files(hb_raw_path, pattern = cfg$bhv_pattern, full.names = TRUE)
    bhv_row <- if (length(bhv_file) > 0) {
      hb_extract_aggregate(bhv_file[1], "Stadt Bremerhaven|Bremerhaven")
    } else NULL
  } else {
    # BHV is in the main file (1947-1991)
    bhv_row <- hb_extract_aggregate(hb_main[1], "Bremerhaven")
  }

  if (!is.null(bhv_row) && yr != "1946") {
    bhv_ev <- hb_safe_num(gsub(" ", "", bhv_row[3]))
    bhv_to <- hb_safe_num(gsub(",", ".", bhv_row[4]))
    bhv_voters <- round(bhv_ev * bhv_to / 100)

    result_bhv <- tibble(
      ags = "04012000", election_year = as.integer(yr), state = "04",
      election_date = as.Date(cfg$date),
      eligible_voters = bhv_ev, number_voters = bhv_voters,
      valid_votes = NA_real_, invalid_votes = NA_real_,
      turnout = bhv_to / 100
    )

    sonstige_incl_pct_bhv <- 0
    for (pi in seq_along(cfg$party_names)) {
      col_idx <- 4 + pi
      pname <- cfg$party_names[pi]
      pval <- hb_safe_num(gsub(",", ".", gsub(" ", "", bhv_row[col_idx])))
      if (pname == "_sonstige_incl") {
        sonstige_incl_pct_bhv <- ifelse(is.na(pval), 0, pval)
        next
      }
      if (is.na(pval) || pval == 0 || pname == "other") {
        if (pname == "other") result_bhv$other <- ifelse(is.na(pval), 0, pval / 100)
        next
      }
      if (pname %in% names(result_bhv)) {
        result_bhv[[pname]] <- result_bhv[[pname]] + pval / 100
      } else {
        result_bhv[[pname]] <- pval / 100
      }
    }
    if (sonstige_incl_pct_bhv > 0) {
      named_sub_pct_bhv <- sum(sapply(cfg$party_names, function(p) {
        if (p %in% c("_sonstige_incl", "other") || !p %in% names(result_bhv)) return(0)
        si_pos <- which(cfg$party_names == "_sonstige_incl")
        p_pos <- which(cfg$party_names == p)
        if (any(p_pos > si_pos)) return(result_bhv[[p]][1] * 100) else return(0)
      }))
      result_bhv$other <- max(sonstige_incl_pct_bhv - named_sub_pct_bhv, 0) / 100
    }
    if (!"other" %in% names(result_bhv)) {
      existing_pcols_bhv <- intersect(cfg$party_names[!cfg$party_names %in% c("other", "_sonstige_incl")], names(result_bhv))
    party_sum <- if (length(existing_pcols_bhv) > 0) sum(unlist(result_bhv[existing_pcols_bhv]), na.rm = TRUE) else 0
      result_bhv$other <- max(1 - party_sum, 0)
    }
    result_bhv$cdu_csu <- result_bhv$cdu
    result_bhv <- hb_apply_official(result_bhv, bhv_ev, bhv_to)
    cat(sprintf(" BHV:EV=%.0f", bhv_ev))
    hb_results[[paste0(yr, "_04012000")]] <- result_bhv
  }
  cat("\n")
}
stopifnot(setequal(hb_official_used, paste(hb_official$ags, hb_official$election_year)),
          !anyDuplicated(hb_official_used))
cat(sprintf("HB 1947-1995: official counts for %d rows\n", length(hb_official_used)))

## ---- 2015 & 2019 CSV (5-vote Kumulieren) ----
hb_csv_party_map <- list(
  "2015" = c(D1="spd", D2="gruene", D3="cdu", D4="linke_pds",
             D5=NA, D6="fdp", D7=NA, D9="afd", D10=NA, D11=NA),
  "2019" = c(D1="spd", D2="cdu", D3="gruene", D4="linke_pds",
             D5="fdp", D6="afd", D7=NA, D8=NA, D9=NA, D10=NA,
             D11=NA, D12=NA, D13=NA, D14=NA, D15=NA, D16=NA)
)
hb_csv_dates <- c("2015" = "2015-05-10", "2019" = "2019-05-26")

for (yr in c("2015", "2019")) {
  cat("HB", yr, "...")
  party_map <- hb_csv_party_map[[yr]]
  hb_file <- list.files(hb_raw_path, pattern = paste0(yr, "[.]csv$"), full.names = TRUE)
  bhv_file <- list.files(hb_raw_path, pattern = paste0(yr, ".*BHV[.]csv$"), full.names = TRUE)

  for (muni in list(
    list(file = hb_file, ags = "04011000", name = "Bremen"),
    list(file = bhv_file, ags = "04012000", name = "BHV"))) {

    df <- read.csv2(muni$file, fileEncoding = "latin1", stringsAsFactors = FALSE)
    eligible <- sum(hb_safe_num(df$A), na.rm = TRUE)
    voters  <- sum(hb_safe_num(df$B), na.rm = TRUE)
    invalid <- sum(hb_safe_num(df$C), na.rm = TRUE)
    total_stimmen <- sum(hb_safe_num(df$D2), na.rm = TRUE)   # D2 = total Personenstimmen

    mapped_votes <- list()
    slk_cols <- grep("_SUMME_LISTE_KANDIDATEN$", names(df), value = TRUE)
    for (dc in slk_cols) {
      d_code <- sub("_SUMME_LISTE_KANDIDATEN$", "", dc)
      if (d_code %in% names(party_map) && !is.na(party_map[d_code])) {
        std <- party_map[d_code]
        v <- sum(hb_safe_num(df[[dc]]), na.rm = TRUE)
        if (std %in% names(mapped_votes)) mapped_votes[[std]] <- mapped_votes[[std]] + v
        else mapped_votes[[std]] <- v
      }
    }

    mapped_sum <- sum(unlist(mapped_votes), na.rm = TRUE)
    other_v <- max(total_stimmen - mapped_sum, 0)

    result <- tibble(
      ags = muni$ags, election_year = as.integer(yr), state = "04",
      election_date = as.Date(hb_csv_dates[yr]),
      eligible_voters = eligible, number_voters = voters,
      valid_votes = total_stimmen, invalid_votes = invalid,
      turnout = voters / eligible    )
    for (s in names(mapped_votes)) result[[s]] <- mapped_votes[[s]] / total_stimmen
    result$other <- other_v / total_stimmen
    result$cdu_csu <- result$cdu
    cat(sprintf(" %s:EV=%.0f", muni$name, eligible))
    hb_results[[paste0(yr, "_", muni$ags)]] <- result
  }
  cat("\n")
}

## ---- 2011 (5-vote system, data from official Faltblatt PDF) ----
## Source: Statistisches Landesamt Bremen, Faltblatt Bürgerschaft 2011
## No downloadable file available; wahlen-bremen.de returned 503.
## Data extracted from PDF: EV, voters, invalid, gültige Stimmen (Gesamtstimmen),
## and per-party Gesamtstimmen shares (L+P combined).
## Amtsblatt: Bremen EV=408435, Wähler=232883, ungültig=7262, gültig=225621,
##            gültige Stimmen=1115686
##            Bremerhaven EV=85732, Wähler=41240, ungültig=1877, gültig=39363,
##            gültige Stimmen=193669
cat("HB 2011 ...")

hb_2011_data <- list(
  list(ags = "04011000", ev = 408435, voters = 232883, invalid = 7262,
       valid_stimmen = 1115686,
       parties = c(spd = 0.393, cdu = 0.204, gruene = 0.226,
                   linke_pds = 0.058, fdp = 0.022, biw = 0.031)),
  list(ags = "04012000", ev = 85732, voters = 41240, invalid = 1877,
       valid_stimmen = 193669,
       parties = c(spd = 0.343, cdu = 0.201, gruene = 0.218,
                   linke_pds = 0.046, fdp = 0.031, biw = 0.071))
)

for (muni in hb_2011_data) {
  result <- tibble(
    ags = muni$ags, election_year = 2011L, state = "04",
    election_date = as.Date("2011-05-22"),
    eligible_voters = muni$ev, number_voters = muni$voters,
    valid_votes = muni$valid_stimmen, invalid_votes = muni$invalid,
    turnout = muni$voters / muni$ev
  )
  party_sum <- 0
  for (pn in names(muni$parties)) {
    result[[pn]] <- muni$parties[pn]
    party_sum <- party_sum + muni$parties[pn]
  }
  result$other <- max(1 - party_sum, 0)
  result$cdu_csu <- result$cdu
  cat(sprintf(" %s:EV=%.0f", muni$ags, muni$ev))
  hb_results[[paste0("2011_", muni$ags)]] <- result
}
cat("\n")

## ---- 1999, 2003, 2007 XLS (single vote, combined Bremen+BHV) ----
## Per-year column layout configs (columns differ by year)
hb_xls_config <- list(
  "2007" = list(
    date = "2007-05-13",
    data_start = 11,    # first OT data row
    code_col = 1,       # column with 3-digit OT codes
    ev_col = 7, voter_col = 8, invalid_col = 11, valid_col = 12,
    party_abs_start = 13, party_abs_step = 2,   # absolute votes at 13, 15, 17, ...
    hdr_row = 6,
    party_labels = c("SPD", "CDU", "GRÜNE", "FDP", "DVU", "Deutschland",
                     "Die Konservativen", "BIW", "Die Weissen", "Die Linke.",
                     "REP", "DIE FRAUEN", "PBC")
  ),
  "2003" = list(
    date = "2003-05-25",
    data_start = 9,
    code_col = 1,
    ev_col = 6, voter_col = 7, invalid_col = 10, valid_col = 11,
    party_abs_start = 12, party_abs_step = 2,
    hdr_row = 4,
    party_labels = c("SPD", "CDU", "GRÜNE", "DVU", "B.H.V.", "BBW", "DP", "GRAUE",
                     "DIE FRAUEN", "FDP", "PBC", "PDS", "Schill", "SAV")
  ),
  "1999" = list(
    date = "1999-06-06",
    data_start = 8,
    code_col = 2,       # 1999: col 1 = sequential nr, col 2 = OT code
    ev_col = 7, voter_col = 8, invalid_col = 11, valid_col = 12,
    party_abs_start = 13, party_abs_step = 2,
    hdr_row = 6,
    party_labels = c("SPD", "CDU", "GRÜNE", "AFB", "DVU", "F.D.P.", "NPD",
                     "NATURGESETZ", "PDS")
  )
)
## Every list is read (D1..Dn, as printed in the header row, which is checked).
## Until October 2026 only SPD/CDU/GRÜNE/FDP/PDS-LINKE were, so DVU, NPD, REP and
## BIW sat in `other` and far_right was 0 in Bremen 1999-2007.
## Bremerhaven 2007: the source holds the result of May 2007. The final result,
## after the Wahlpruefung St 1/07 (two Wahlbezirke recounted, Wahlbezirk 132/02
## repeated on 6 July 2008), was announced by the Landeswahlausschuss on
## 10 July 2008 (press release in raw/Landtagswahlen/Bremen/LWL_2008-07-10/) and
## is pinned in data/state_elections/metadata/bremen_result_corrections.csv,
## keyed on the source's values, so a changed source file stops here.
hb_result_corr <- read.csv("data/state_elections/metadata/bremen_result_corrections.csv",
                           colClasses = c(ags = "character", field = "character"))
hb_result_corr_used <- 0L

for (yr in c("2007", "2003", "1999")) {
  cat("HB", yr, "...")
  cfg <- hb_xls_config[[yr]]
  f <- list.files(hb_raw_path, pattern = paste0(yr, "[.]xls$"), full.names = TRUE)
  raw <- read_excel(f, col_names = FALSE, .name_repair = "minimal")

  ## Each Wahlbereich is read from the source's own total row ("Wahlbereich
  ## Bremen - Deutsche": the Bürgerschaft is elected by Germans only, EU
  ## citizens vote for the Stadtbürgerschaft alone; "Wahlbereich Bremerhaven"),
  ## and the two must add up to its "Land Bremen" row. Until October 2026 the
  ## Ortsteil rows were summed instead: 2003 prints Strom, Borgfeld, Oberneuland
  ## and Blockland twice (+11,374 valid votes, CDU +0.7 points), and the 1999
  ## Bremerhaven Ortsteile do not add up to the Wahlbereich (48,872 valid votes
  ## against 45,888).
  party_cols_hb <- cfg$party_abs_start + cfg$party_abs_step * (seq_along(cfg$party_labels) - 1)
  hdr_hb <- trimws(gsub("\\s+", " ", as.character(unlist(raw[cfg$hdr_row, party_cols_hb]))))
  stopifnot(identical(hdr_hb, unname(cfg$party_labels)))
  std_hb <- vapply(cfg$party_labels, normalise_party, character(1))
  stopifnot(!anyDuplicated(std_hb))

  hb_label <- apply(raw[, 1:5], 1, function(r) {
    r <- trimws(as.character(r)); r <- r[!is.na(r) & grepl("[A-Za-z]", r)]
    if (length(r)) r[1] else NA_character_
  })
  hb_total_row <- function(pattern) {
    i <- which(grepl(pattern, hb_label, ignore.case = TRUE) &
                 !is.na(hb_safe_num(raw[[cfg$valid_col]])))
    stopifnot(length(i) >= 1)
    raw[i[1], ]
  }
  hb_counts <- function(row) {
    c(eligible = hb_safe_num(row[[cfg$ev_col]]), voters = hb_safe_num(row[[cfg$voter_col]]),
      invalid = hb_safe_num(row[[cfg$invalid_col]]), valid = hb_safe_num(row[[cfg$valid_col]]),
      setNames(vapply(party_cols_hb, function(j) hb_safe_num(row[[j]]), numeric(1)), std_hb))
  }
  hb_rows <- list(
    list(row = hb_total_row("^Wahlbereich Bremen - Deutsche"), ags = "04011000", name = "Bremen"),
    list(row = hb_total_row("^Wahlbereich Bremerhaven( insgesamt)?$"), ags = "04012000", name = "BHV"))
  na0 <- function(x) { x[is.na(x)] <- 0; x }   # "-": the list did not stand there
  land <- na0(hb_counts(hb_total_row("^Land Bremen")))
  both <- na0(hb_counts(hb_rows[[1]]$row)) + na0(hb_counts(hb_rows[[2]]$row))
  stopifnot(all(land == both))

  for (muni in hb_rows) {
    x <- hb_counts(muni$row)
    corr <- hb_result_corr[hb_result_corr$ags == muni$ags &
                             hb_result_corr$election_year == as.integer(yr), ]
    if (nrow(corr)) {
      stopifnot(all(corr$field %in% names(x)), !anyDuplicated(corr$field))
      off <- corr$field[is.na(x[corr$field]) | x[corr$field] != corr$source_value]
      if (length(off))
        stop(sprintf("Bremen %s %s: source no longer prints the pinned value of %s",
                     muni$ags, yr, paste(off, collapse = ", ")))
      x[corr$field] <- corr$corrected_value
      hb_result_corr_used <- hb_result_corr_used + nrow(corr)
      cat(" [final result after the Wahlpruefung]")
    }
    eligible <- x[["eligible"]]; voters <- x[["voters"]]
    invalid <- x[["invalid"]]; valid_v <- x[["valid"]]

    ## A list that did not stand in this Wahlbereich ("-") is NA, not 0.
    mapped_votes <- as.list(x[std_hb])
    stopifnot(sum(unlist(mapped_votes), na.rm = TRUE) == valid_v)

    mapped_sum <- sum(unlist(mapped_votes), na.rm = TRUE)
    other_v <- max(valid_v - mapped_sum, 0)

    result <- tibble(
      ags = muni$ags, election_year = as.integer(yr), state = "04",
      election_date = as.Date(cfg$date),
      eligible_voters = eligible, number_voters = voters,
      valid_votes = valid_v, invalid_votes = invalid,
      turnout = voters / eligible    )
    for (s in names(mapped_votes)) result[[s]] <- mapped_votes[[s]] / valid_v
    result$other <- other_v / valid_v
    result$cdu_csu <- result$cdu
    cat(sprintf(" %s:EV=%.0f", muni$name, eligible))
    hb_results[[paste0(yr, "_", muni$ags)]] <- result
  }
  cat("\n")
}
stopifnot(hb_result_corr_used == nrow(hb_result_corr))

## ---- 2023 XLSX (city-level summary, German number format) ----
cat("HB 2023 ...")
for (muni in list(
  list(pattern = "2023[.]xlsx$",       ags = "04011000", name = "Bremen"),
  list(pattern = "2023.*BHV[.]xlsx$",  ags = "04012000", name = "BHV"))) {

  f23 <- list.files(hb_raw_path, pattern = muni$pattern, full.names = TRUE)
  if (length(f23) == 0) next
  raw23 <- read_excel(f23, col_names = FALSE, .name_repair = "minimal")

  labels <- as.character(raw23[[1]])
  values <- hb_german_num(as.character(raw23[[2]]))

  ev_row      <- grep("Wahlberechtigte",  labels, ignore.case = TRUE)[1]
  voter_row   <- grep("hler",             labels, ignore.case = TRUE)[1]
  invalid_row <- grep("Ung.ltige",        labels, ignore.case = TRUE)[1]
  valid_row   <- grep("G.ltige Stimmen",  labels, ignore.case = TRUE)[1]

  eligible <- values[ev_row]
  voters   <- values[voter_row]
  invalid  <- values[invalid_row]
  valid_v  <- values[valid_row]   # explicit "Gültige Stimmen" row

  # Map party rows (skip meta rows)
  mapped_votes <- list()
  meta_pat <- "Wahlberechtigte|hler|Ung.ltige|G.ltige|Wahl zur|Stimmen tabel|Enderg"
  for (i in seq_along(labels)) {
    if (is.na(labels[i]) || is.na(values[i])) next
    std <- hb_map_party(labels[i])
    if (!is.na(std)) {
      if (std %in% names(mapped_votes)) mapped_votes[[std]] <- mapped_votes[[std]] + values[i]
      else mapped_votes[[std]] <- values[i]
    }
  }

  mapped_sum <- sum(unlist(mapped_votes), na.rm = TRUE)
  other_v <- max(valid_v - mapped_sum, 0)

  result <- tibble(
    ags = muni$ags, election_year = 2023L, state = "04",
    election_date = as.Date("2023-05-14"),
    eligible_voters = eligible, number_voters = voters,
    valid_votes = valid_v, invalid_votes = invalid,
    turnout = voters / eligible  )
  for (s in names(mapped_votes)) result[[s]] <- mapped_votes[[s]] / valid_v
  result$other <- other_v / valid_v
  result$cdu_csu <- result$cdu
  cat(sprintf(" %s:EV=%.0f", muni$name, eligible))
  hb_results[[paste0("2023_", muni$ags)]] <- result
}
cat("\n")

all_states[["hb"]] <- standardise(bind_rows(hb_results))
cat("Bremen total:", nrow(all_states[["hb"]]), "rows\n\n")


###############################################################################
####  Schleswig-Holstein (SH, state 01)  — 8 elections: 1983-2022         ####
###############################################################################
##
## Files from 1996 onward are at Wahlbezirk (ballot district) level → aggregate to municipality.
## The "Statistische Kennziffer" (col 1) encodes: digits 1-2 = Kreis within SH,
## digits 3-5 = Gemeinde, digits 6-8 = Wahlbezirk. Standard 8-digit AGS =
## "01" + 3-digit Kreis (zero-padded) + 3-digit Gemeinde.
##
## Format eras:
##  - 2012, 2017, 2022: XLSX/XLS with 3 header rows (title, names, codes).
##       Column codes row (row 3) has A/B/E/F codes. Use F columns (Zweitstimmen).
##  - 2000, 2005, 2009: XLS with NO header rows. Data starts at row 1.
##       Column positions known from Infodat documentation.
##  - 1996: XLSX, no header rows. Only Erststimmen (no Zweitstimmen split).
##  - 1983: Verified municipality transcription; single vote, no postal votes.
##
## NOTE: 2012 codes are sometimes 7 digits (missing leading 0 for kreisfreie
## Städte). Left-padded to 8 digits before processing.

sh_map_party <- function(pname) {
  p <- trimws(pname)
  p <- gsub("-\n", "", p)
  p <- gsub("\n", " ", p)
  p <- gsub("\\s*(Erst|Zweit)stimmen$", "", p, ignore.case = TRUE)
  p <- trimws(p)
  normalise_party(p)
}

sh_safe_num <- function(x) suppressWarnings(as.numeric(as.character(x)))

sh_make_ags <- function(code8) {
  kz <- as.integer(substr(code8, 1, 2))
  gm <- substr(code8, 3, 5)
  paste0("01", sprintf("%03d", kz), gm)
}

sh_raw_path <- "data/state_elections/raw/Landtagswahlen/Schleswig-Holstein"
sh_results <- list()

## ---- 2012, 2017, 2022: header rows 1-3, data from row 4, F cols = ZS ----
sh_new_config <- list(
  "2012" = list(file = "Schleswig-Holstein_2012_Landtag.xls",
                date = "2012-05-06"),
  "2017" = list(file = "Schleswig-Holstein_2017_Landtag.xlsx",
                date = "2017-05-07"),
  "2022" = list(file = "Schleswig-Holstein_2022_Landtag.xlsx",
                date = "2022-05-08")
)

for (yr in c("2012", "2017", "2022")) {
  cat("SH", yr, "...")
  cfg <- sh_new_config[[yr]]
  f <- file.path(sh_raw_path, cfg$file)
  raw <- read_excel(f, sheet = 1, col_names = FALSE, .name_repair = "minimal")

  # Row 2 = header names, Row 3 = column codes (A1, B, F, F1...)
  code_row <- sapply(1:ncol(raw), function(j) as.character(raw[[j]][3]))
  name_row <- sapply(1:ncol(raw), function(j) {
    v <- as.character(raw[[j]][2])
    if (is.na(v)) "" else gsub("-\n", "", gsub("\n", " ", v))
  })

  col_A  <- which(code_row == "A")[1]     # eligible voters total
  col_B  <- which(code_row == "B")[1]     # total voters
  col_E  <- which(code_row == "E")[1]     # invalid Zweitstimmen
  col_F  <- which(code_row == "F")[1]     # valid Zweitstimmen total
  col_A2 <- which(code_row == "A2")[1]    # Wahlschein holders
  f_cols <- which(grepl("^F[0-9]+$", code_row))

  party_map <- list()
  for (j in f_cols) {
    std <- sh_map_party(name_row[j])
    if (!is.na(std)) party_map[[as.character(j)]] <- std
  }

  data <- raw[4:nrow(raw), ]
  raw_codes <- as.character(data[[1]])
  raw_codes <- ifelse(!is.na(raw_codes) & nchar(raw_codes) == 7,
                      paste0("0", raw_codes), raw_codes)
  valid_rows <- !is.na(raw_codes) & grepl("^[0-9]{8}$", raw_codes)
  data <- data[valid_rows, ]
  raw_codes <- raw_codes[valid_rows]
  ags8 <- sh_make_ags(raw_codes)

  agg <- tibble(
    ags = ags8,
    eligible = sh_safe_num(data[[col_A]]),
    voters   = sh_safe_num(data[[col_B]]),
    invalid  = sh_safe_num(data[[col_E]]),
    valid_v  = sh_safe_num(data[[col_F]]),
    a2       = sh_safe_num(data[[col_A2]]),
    amt      = trimws(as.character(data[[5]])),   # Ämterschlüssel
    lwk      = trimws(as.character(data[[7]]))    # Landtagswahlkreis
  )
  party_names <- c()
  for (jc in names(party_map)) {
    j <- as.integer(jc)
    agg[[party_map[[jc]]]] <- sh_safe_num(data[[j]])
    party_names <- c(party_names, party_map[[jc]])
  }
  party_names <- unique(party_names)

  ## Briefwahl: the source books postal Wahlbezirke on pseudo-Gemeinde codes
  ## >= 900, each with the Amt (Ämterschlüssel) and Landtagswahlkreis it
  ## serves; a kreisfreie Stadt's own postal districts carry no Amt. Each pool
  ## (Kreis x Amt x Wahlkreis) goes to that Amt's Gemeinde parts in the
  ## Wahlkreis, weighted by their Wahlschein holders (A2), through
  ## allocate_pooled_counts() since October 2026. Before, the pools went to the
  ## whole Kreis by eligible voters, unrounded and unflagged, and voters were
  ## capped at the electorate.
  agg$kreis <- substr(agg$ags, 3, 5)
  is_brief_wbz <- as.integer(substr(agg$ags, 6, 8)) >= 900
  vote_cols_sh <- c("voters", "invalid", "valid_v", party_names)
  agg_muni <- agg[!is_brief_wbz, ] |>
    group_by(ags) |>
    summarise(
      eligible = sum(eligible, na.rm = TRUE),
      voters   = sum(voters, na.rm = TRUE),
      invalid  = sum(invalid, na.rm = TRUE),
      valid_v  = sum(valid_v, na.rm = TRUE),
      across(all_of(party_names), ~ sum(.x, na.rm = TRUE)),
      .groups = "drop"
    )
  if (any(is_brief_wbz)) {
    bw <- agg[is_brief_wbz, ]
    bw$pool_code <- paste(bw$kreis, coalesce(bw$amt, "-"), bw$lwk)
    sh_pool <- bw |>
      group_by(pool_code, kreis, amt, lwk) |>
      summarise(across(all_of(vote_cols_sh), ~ sum(.x, na.rm = TRUE)), .groups = "drop")
    parts <- agg[!is_brief_wbz, ] |>
      group_by(ags, kreis, amt, lwk) |>
      summarise(a2 = sum(a2, na.rm = TRUE), ev = sum(eligible, na.rm = TRUE),
                .groups = "drop")
    sh_members <- lapply(seq_len(nrow(sh_pool)), function(k) {
      p <- sh_pool[k, ]
      m <- parts[parts$kreis == p$kreis &
                   (if (is.na(p$amt)) TRUE else parts$amt %in% p$amt), ]
      if (any(m$lwk == p$lwk)) m <- m[m$lwk == p$lwk, ]
      if (!nrow(m)) stop("SH ", yr, ": postal pool ", p$pool_code, " has no member Gemeinde")
      w <- if (sum(m$a2) > 0) m$a2 else m$ev
      tapply(w, m$ags, sum)
    })
    names(sh_members) <- sh_pool$pool_code
    sh_members <- lapply(sh_members, function(m) setNames(as.numeric(m), names(m)))
    std <- c(eligible_voters = "eligible", number_voters = "voters",
             invalid_votes = "invalid", valid_votes = "valid_v")
    agg_muni <- agg_muni |> rename(all_of(std))
    sh_pool <- sh_pool |> rename(all_of(std[-1]))
    agg_muni <- tibble::as_tibble(allocate_pooled_counts(
      as.data.frame(agg_muni), as.data.frame(sh_pool),
      c("number_voters", "invalid_votes", "valid_votes", party_names),
      label = paste("SH", yr, "Amt-Briefwahl"), members = sh_members,
      weight_label = "Wahlschein holders (A2) of the Gemeinde part in the Wahlkreis")) |>
      rename(all_of(setNames(names(std), std)))
  }

  for (i in 1:nrow(agg_muni)) {
    r <- agg_muni[i, ]
    mapped_sum <- sum(sapply(party_names, function(p) r[[p]]), na.rm = TRUE)
    other_v <- max(r$valid_v - mapped_sum, 0)
    result <- tibble(
      ags = r$ags, election_year = as.integer(yr), state = "01",
      election_date = as.Date(cfg$date),
      eligible_voters = r$eligible, number_voters = r$voters,
      valid_votes = r$valid_v, invalid_votes = r$invalid,
      turnout = r$voters / r$eligible    )
    for (p in party_names) result[[p]] <- r[[p]] / r$valid_v
    result$other <- other_v / r$valid_v
    result$cdu_csu <- result$cdu
    sh_results[[paste0(yr, "_", r$ags)]] <- result
  }
  cat(sprintf(" %d munis, EV=%.0f\n", nrow(agg_muni), sum(agg_muni$eligible)))
}

## ---- 2000, 2005, 2009: no headers, data from row 1, ZS positions from docs ----
## Every Zweitstimmen list (fields F1..Fn of the Statistikamt Nord
## Datensatzinformation next to each file) is read, with the short names printed
## there. Until October 2026 only CDU/SPD/FDP/GRÜNE/PDS-LINKE were, so SSW (about
## 4 %) and NPD sat in `other` and far_right was 0. The lists must add up to the
## valid Zweitstimmen of every Wahlbezirk (checked below).
sh_old_config <- list(
  "2009" = list(
    file = "Schleswig-Holstein_2009_Landtag.xls",
    date = "2009-09-27",
    ev_col = 16, voter_col = 20,
    zs_inv = 36, zs_val = 37,
    party_cols = c(
      "38" = "CDU", "39" = "SPD", "40" = "FDP", "41" = "GRÜNE", "42" = "SSW",
      "43" = "NPD", "44" = "FAMILIE", "45" = "DIE LINKE", "46" = "FW-SH",
      "47" = "IPD", "48" = "PIRATEN", "49" = "RRP", "50" = "RENTNER"
    )
  ),
  "2005" = list(
    file = "Schleswig-Holstein_2005_Landtagswahl.xls",
    date = "2005-02-20",
    ev_col = 16, voter_col = 20,
    zs_inv = 32, zs_val = 33,
    party_cols = c(
      "34" = "SPD", "35" = "CDU", "36" = "FDP", "37" = "GRÜNE", "38" = "SSW",
      "39" = "PDS", "40" = "NPD", "41" = "GRAUE", "42" = "PBC", "43" = "DKP",
      "44" = "DSP", "45" = "FAMILIE", "46" = "Offensive D"
    )
  ),
  "2000" = list(
    file = "Schleswig-Holstein_2000_Landtagswahl.xls",
    date = "2000-02-27",
    ev_col = 16, voter_col = 20,
    zs_inv = 36, zs_val = 37,
    party_cols = c(
      "38" = "SPD", "39" = "CDU", "40" = "GRÜNE", "41" = "F.D.P.", "42" = "SSW",
      "43" = "PBC", "44" = "GRAUE", "45" = "DIE FRAUEN", "46" = "NPD",
      "47" = "PDS", "48" = "STATT Partei"
    )
  )
)
## Short names normalise_party() would map wrongly: FW-SH is the Freie Wähler
## list; RENTNER (Rentner-Partei-Deutschland) is not RRP (Rentnerinnen und
## Rentner Partei), which also stood in 2009 and keeps `rentner`.
sh_old_std <- c("FW-SH" = "freie_wahler", "RENTNER" = "rentner_partei_deutschland")

for (yr in c("2009", "2005", "2000")) {
  cat("SH", yr, "...")
  cfg <- sh_old_config[[yr]]
  f <- file.path(sh_raw_path, cfg$file)
  raw <- read_excel(f, sheet = 1, col_names = FALSE, .name_repair = "minimal")

  raw_codes <- as.character(raw[[1]])
  raw_codes <- ifelse(!is.na(raw_codes) & nchar(raw_codes) == 7,
                      paste0("0", raw_codes), raw_codes)
  valid_rows <- !is.na(raw_codes) & grepl("^[0-9]{8}$", raw_codes)
  data <- raw[valid_rows, ]
  raw_codes <- raw_codes[valid_rows]
  ags8 <- sh_make_ags(raw_codes)

  agg <- tibble(
    ags = ags8,
    eligible = sh_safe_num(data[[cfg$ev_col]]),
    voters   = sh_safe_num(data[[cfg$voter_col]]),
    invalid  = sh_safe_num(data[[cfg$zs_inv]]),
    valid_v  = sh_safe_num(data[[cfg$zs_val]])
  )

  party_names <- c()
  for (jc in names(cfg$party_cols)) {
    lab <- cfg$party_cols[[jc]]
    std <- if (lab %in% names(sh_old_std)) sh_old_std[[lab]] else normalise_party(lab)
    stopifnot(!std %in% party_names)
    agg[[std]] <- sh_safe_num(data[[as.integer(jc)]])
    party_names <- c(party_names, std)
  }
  ## The lists must exhaust the valid Zweitstimmen: a shifted field position
  ## would break this in every Wahlbezirk.
  sh_list_sum <- rowSums(as.data.frame(agg[party_names]), na.rm = TRUE)
  stopifnot(isTRUE(all.equal(sh_list_sum, agg$valid_v, check.attributes = FALSE)))

  agg_muni <- agg |>
    group_by(ags) |>
    summarise(
      eligible = sum(eligible, na.rm = TRUE),
      voters   = sum(voters, na.rm = TRUE),
      invalid  = sum(invalid, na.rm = TRUE),
      valid_v  = sum(valid_v, na.rm = TRUE),
      across(all_of(party_names), ~ sum(.x, na.rm = TRUE)),
      .groups = "drop"
    )

  for (i in 1:nrow(agg_muni)) {
    r <- agg_muni[i, ]
    mapped_sum <- sum(sapply(party_names, function(p) r[[p]]), na.rm = TRUE)
    other_v <- max(r$valid_v - mapped_sum, 0)
    result <- tibble(
      ags = r$ags, election_year = as.integer(yr), state = "01",
      election_date = as.Date(cfg$date),
      eligible_voters = r$eligible, number_voters = r$voters,
      valid_votes = r$valid_v, invalid_votes = r$invalid,
      turnout = r$voters / r$eligible    )
    for (p in party_names) result[[p]] <- r[[p]] / r$valid_v
    result$other <- other_v / r$valid_v
    result$cdu_csu <- result$cdu
    sh_results[[paste0(yr, "_", r$ags)]] <- result
  }
  cat(sprintf(" %d munis, EV=%.0f\n", nrow(agg_muni), sum(agg_muni$eligible)))
}

## ---- 1996: only Erststimmen (no Zweitstimmen split) ----
cat("SH 1996 ...")
f96 <- file.path(sh_raw_path, "Schleswig-Holstein_1996_Landtagswahl_Infodat.xlsx")
raw96 <- read_excel(f96, sheet = 1, col_names = FALSE, .name_repair = "minimal")

raw_codes <- as.character(raw96[[1]])
raw_codes <- ifelse(!is.na(raw_codes) & nchar(raw_codes) == 7,
                    paste0("0", raw_codes), raw_codes)
valid_rows <- !is.na(raw_codes) & grepl("^[0-9]{8}$", raw_codes)
data96 <- raw96[valid_rows, ]
raw_codes <- raw_codes[valid_rows]
ags8 <- sh_make_ags(raw_codes)

# 1996: col 16=EV, col 20=voters, col 21=invalid, col 22=valid Erststimmen
# Parties: 23=SPD, 24=CDU, 25=DVU, 26=F.D.P., 27=GRÜNE, 28=SSW, 29+=others
party_96 <- list("23" = "spd", "24" = "cdu", "25" = "dvu", "26" = "fdp",
                 "27" = "gruene", "28" = "ssw")

agg96 <- tibble(
  ags = ags8,
  eligible = sh_safe_num(data96[[16]]),
  voters   = sh_safe_num(data96[[20]]),
  invalid  = sh_safe_num(data96[[21]]),
  valid_v  = sh_safe_num(data96[[22]])
)

pnames96 <- c()
for (jc in names(party_96)) {
  std <- party_96[[jc]]
  if (!is.na(std)) {
    agg96[[std]] <- sh_safe_num(data96[[as.integer(jc)]])
    pnames96 <- c(pnames96, std)
  }
}
pnames96 <- unique(pnames96)

agg_muni96 <- agg96 |>
  group_by(ags) |>
  summarise(
    eligible = sum(eligible, na.rm = TRUE),
    voters   = sum(voters, na.rm = TRUE),
    invalid  = sum(invalid, na.rm = TRUE),
    valid_v  = sum(valid_v, na.rm = TRUE),
    across(all_of(pnames96), ~ sum(.x, na.rm = TRUE)),
    .groups = "drop"
  )

for (i in 1:nrow(agg_muni96)) {
  r <- agg_muni96[i, ]
  mapped_sum <- sum(sapply(pnames96, function(p) r[[p]]), na.rm = TRUE)
  other_v <- max(r$valid_v - mapped_sum, 0)
  result <- tibble(
    ags = r$ags, election_year = 1996L, state = "01",
    election_date = as.Date("1996-03-24"),
    eligible_voters = r$eligible, number_voters = r$voters,
    valid_votes = r$valid_v, invalid_votes = r$invalid,
    turnout = r$voters / r$eligible  )
  for (p in pnames96) result[[p]] <- r[[p]] / r$valid_v
  result$other <- other_v / r$valid_v
  result$cdu_csu <- result$cdu
  sh_results[[paste0("1996_", r$ags)]] <- result
}
cat(sprintf(" %d munis, EV=%.0f\n", nrow(agg_muni96), sum(agg_muni96$eligible)))

## ---- 1983: verified source transcription, in-person votes only ----
cat("SH 1983 ...")
source(here::here("code/state_elections/sh_1983_verified.R"))
result83 <- gerda_sh_1983_verified()
for (i in seq_len(nrow(result83))) {
  r <- result83[i, ]
  sh_results[[paste0("1983_", r$ags)]] <- r
}
cat(sprintf(" %d munis, VV=%.0f (in-person only; turnout unavailable)\n",
            nrow(result83), sum(result83$valid_votes)))

all_states[["sh"]] <- standardise(bind_rows(sh_results))
cat("Schleswig-Holstein total:", nrow(all_states[["sh"]]), "rows\n\n")

###############################################################################
####                         BAYERN (09)                                   ####
###############################################################################
## 19 elections: 1946-1990 (12 elections from "Selbst recherchiert" files),
##               1994-2013 (5 elections from Landesamt "Stimmabgabe" files),
##               2018, 2023 (from Stimmbezirk-level files)
##
## Data sources:
##   1946-1990: Individual XLSX per year with Ergebnis (party votes, Gesamt-
##              stimmen = Erst+Zweit) and Wahlbeteiligung (EV, voters).
##              Consistent 16-col layout: AGS, name, valid_total, CSU, SPD,
##              FW, GRUENE, FDP, sonstige (Gesamtstimmen cols 3-9).
##   1994-2023: Landesamt "Stimmabgabe" files: party-level Gesamtstimmen
##              broken by Urnenwahl/Briefwahl. Gesamtstimmen rows used.
##              "Art d Wahl" file provides voter counts (all 19 years).
##              EV not available for 1994-2013 (set to NA).
##   2018/2023: Stimmbezirk XLSX with EV (A), voters (B), Erst+Zweitstimmen.
##              Aggregated to Gemeinde via AGS extracted from 13-digit key.
##              Kreisfreie Staedte identified by X6X Kreis pattern.
##
## Note: Bavaria uses CSU instead of CDU. cdu_csu = csu for all BY rows.
##
## IMPORTANT: BY uses Gesamtstimmen (Erst+Zweit summed) as the basis for
## proportional seat allocation and the 5% threshold. Unlike Bundestagswahlen,
## Erststimmen of losing candidates are NOT discarded — they count toward party
## totals. Therefore valid_votes = gültige_Erst + gültige_Zweit, and
## invalid_votes = ungültige_Erst + ungültige_Zweit. Since each voter casts
## 2 ballots: valid_votes + invalid_votes = number_voters × 2 (for 1950+).
## Exception: 1946 was single-ballot (no Erst/Zweit split in source data).

cat("=== BAYERN ===\n")

by_raw_path <- file.path(raw_path, "Bayern")
by_sr_path  <- file.path(by_raw_path, "Selbst recherchiert")
by_la_path  <- file.path(by_raw_path, "Vom Statistischen Landesamt bekommen")

by_safe_num <- function(x) {
  x <- as.character(x)
  x[x == "-" | x == "x" | x == "" | x == "\u2013" | x == "."] <- NA
  suppressWarnings(as.numeric(x))
}

by_map_party <- function(pname) {
  p <- trimws(pname)
  p <- gsub("-\n", "", p)
  ## Fix UTF-8 mojibake from Bayern 2018 XLSX (Latin-1 double-encoded)
  p <- gsub("\u00c3\u0084|\u00c3\u201e", "\u00c4", p)   # Ã„ or Ã„ → Ä
  p <- gsub("\u00c3\u0096|\u00c3\u2013", "\u00d6", p)   # Ã– → Ö
  p <- gsub("\u00c3\u009c|\u00c3\u0153", "\u00dc", p)   # Ãœ → Ü
  p <- gsub("\u00c3\u00a4", "\u00e4", p)                 # Ã¤ → ä
  p <- gsub("\u00c3\u00b6", "\u00f6", p)                 # Ã¶ → ö
  p <- gsub("\u00c3\u00bc", "\u00fc", p)                 # Ã¼ → ü
  p <- gsub("\u00c3\u009f|\u00c3\u0178", "\u00df", p)   # ÃŸ → ß
  normalise_party(p)
}

by_results <- list()

## Election dates for all 19 Bavarian state elections
by_dates <- c(
  "1946" = "1946-12-01", "1950" = "1950-11-26", "1954" = "1954-11-28",
  "1958" = "1958-11-23", "1962" = "1962-11-25", "1966" = "1966-11-20",
  "1970" = "1970-11-22", "1974" = "1974-10-27", "1978" = "1978-10-15",
  "1982" = "1982-10-10", "1986" = "1986-10-12", "1990" = "1990-10-14",
  "1994" = "1994-09-25", "1998" = "1998-09-13", "2003" = "2003-09-21",
  "2008" = "2008-09-28", "2013" = "2013-09-15", "2018" = "2018-10-14",
  "2023" = "2023-10-08"
)

## ---------------------------------------------------------------------------
## Phase 1: 1946-1990  (Selbst recherchiert: Ergebnis + Wahlbeteiligung XLSX)
## ---------------------------------------------------------------------------
## Each year has two files per subdirectory BY_LTW_YYYY/:
##   *_Ergebnis.xlsx:        8 header rows, data from row 9
##     Col 1=AGS, 2=name, 3=Gesamtstimmen total,
##     4=CSU, 5=SPD, 6=FW, 7=GRUENE, 8=FDP, 9=sonstige (Gesamtstimmen)
##     Cols 10-16 repeat for Erststimmen (not used).
##   *_Wahlbeteiligung.xlsx: 5 header rows, data from row 6
##     Col 1=AGS, 2=name, 3=Wahlberechtigte, 4=Waehler, 5=Wahlbeteiligung(%)

## Every Wahlvorschlag (December 2026). The "Selbst recherchiert" files name
## only CSU, SPD, FW, GRÜNE and FDP and book every other list as "sonstige",
## so the Bayernpartei, the BHE, the NPD, the REP, the ÖDP and the rest sat in
## `other` before 1994. Each list is now read per Gemeinde from
##   1946-1982: GENESIS-Online Bayern, table 14311-005r (Landtagswahl:
##               Gemeinden, Gesamtstimmen nach Wahlvorschlägen), one
##               "Daten-CSV" per election, folder "GENESIS 14311-005r";
##   1986, 1990: the Landesamt file "LTW_WV_Art d Stimmabgabe_1986 - 1990"
##               (Gesamtstimmen, the "Insgesamt" column of each list);
## and mapped with by_map_list(): the pins below for the lists of 1946-1982
## that by_map_party() does not know, by_map_party() otherwise, as for
## 1994-2013. Eligible voters, voters and valid votes still come from the files
## above. The lists must add up to those valid votes in every Gemeinde, and
## CSU, SPD, FDP, FW and GRÜNE must equal the old figures; the run stops
## otherwise.
##
## Pins: the KPD (banned 1956) and the KPD founded in 1970 both go to `kpd`, as
## in Hessen 1974 and Baden-Württemberg 1976; the 1950 joint list of the
## Deutsche Gemeinschaft and the BHE to `dg_bhe`, as in Baden-Württemberg
## 1952; the GB/BHE (1954, 1958) to `gb_bhe` and the GDP (1962, 1966) to `gdp`,
## as in the other states. BSP, CBV and IWP keep the names they have in 1986.
by_genesis_pins <- c(
  "Kommunistische Partei Deutschlands (KPD) (verboten am 17.08.1956)" = "kpd",
  "Kommunistische Partei Deutschlands (KPD) (gegründet am 28.02.1970)" = "kpd",
  "Wirtschaftliche Aufbau-Vereinigung (WAV)" = "wav",
  "Dt. Gemeinschaftsblock der Heimatvertriebenen u. Entrechteten (BHE-DG)" = "dg_bhe",
  "Block der Heimatvertriebenen" = "block_der_heimatvertriebenen",
  "Der Deutsche Block" = "deutscher_block",
  "Königspartei" = "koenigspartei",
  "Unpolitische Bäuerliche Notgemeinschaft-Hilfe für den Bayerischen Wald" = "baeuerliche_notgemeinschaft",
  "Vereinigung wirtschaftlich und politisch Entrechteter" = "vereinigung_entrechteter",
  "Wahlblock d.Kriegsgesch.-Heimatvertrieb.-Entrecht." = "wahlblock_kriegsgeschaedigte",
  "Gesamtdeutscher Block/Block der Heimatvertriebenen und Entrechteten" = "gb_bhe",
  "Bund der Deutschen Partei für Einheit, Frieden und Freiheit (BdD)" = "bdd",
  "Vaterländische Union (VU)" = "vu",
  "Bayerischer Rechtsblock (BRbl)" = "bayerischer_rechtsblock",
  "Deutsche Gemeinschaft (DG)" = "dg",
  "Deutsche Partei (DP)" = "dp",
  "Deutsche Reichs-Partei (DRP)" = "drp",
  "Gesamtdeutsche Partei (DP-BHE) (GDP)" = "gdp",
  "Deutsche Friedens-Union (DFU)" = "dfu",
  "Parteifreie Wählerschaft (Pfr.)" = "parteifreie_waehlerschaft",
  "Niederbayerischer Bauern- und Mittelstandsbund" = "niederbayerischer_bauernbund",
  "Europäische Föderalistische Partei Bayerns" = "efp",
  "Bayerische Staatspartei (BSP)" = "bayerische_staatspartei_bsp",
  "Aktionsgemeinschaft Unabhängiger Deutscher (AUD)" = "aud",
  "Europäische Arbeiterpartei (EAP)" = "eap",
  "Kommunistischer Bund Westdeutschland (KBW)" = "kbw",
  "Christliche Bayerische Volkspartei (C.B.V.)" = "christliche_bayerische_volkspartei_c_b_v",
  "Bund Westdeutscher Kommunisten (BWK)" = "bwk",
  "Internationale Weltfriedens Partei (IWP)" = "internationale_weltfriedens_partei_iwp"
)
## In 18 Gemeinde-years GENESIS's lists miss its own valid votes (column 3,
## equal to the "Selbst recherchiert" figure) by one or two votes, the
## differences cancelling within the Kreis: probably rounding where the
## Landesamt recast the results onto today's boundaries. Kept as published and
## pinned here as lists minus valid votes: a shortfall stays in `other`, an
## excess leaves the shares adding up to slightly more than 1. Any other
## difference, or a pinned one that changes, stops the run.
by_genesis_offsets <- c(
  "1950 09477128" = -1, "1950 09477129" =  1, "1950 09477135" = -1,  # Kulmbach, Kupferberg, Ludwigschorgast
  "1950 09477142" =  1, "1950 09571130" =  2, "1950 09571174" = -2,  # Neudrossenfeld, Colmberg, Leutershausen
  "1950 09780117" = -1, "1950 09780144" =  1,                        # Buchenberg, Weitnau
  "1954 09173147" = -2, "1954 09185143" =  1, "1954 09185163" = -1,  # Wolfratshausen, Langenmosen, Königsmoos
  "1954 09375153" =  1, "1954 09375190" = -1, "1954 09477129" = -1,  # Holzheim a.Forst, Regenstauf, Kupferberg
  "1954 09477135" =  1, "1954 09577122" =  2,                        # Ludwigschorgast, Dittenheim
  "1970 09377157" = -1, "1970 09479136" =  1                         # Waldershof, Marktredwitz
)
by_map_list <- function(pname) {
  pin <- by_genesis_pins[trimws(pname)]
  if (!is.na(pin)) return(unname(pin))
  by_map_party(pname)
}
by_full_lists <- list()
by_sa8690 <- read_excel(file.path(by_la_path, "LTW_WV_Art d Stimmabgabe_1986 - 1990.xlsx"),
                        col_names = FALSE, col_types = "text", .name_repair = "minimal")
by_r4 <- as.character(by_sa8690[4, ])
by_r6 <- as.character(by_sa8690[6, ])
by_dc <- which(grepl("[0-9]{2}[.][0-9]{2}[.][0-9]{4}", by_r4, perl = TRUE))
by_pp <- which(!is.na(by_r6) & seq_along(by_r6) >= by_dc[1])
stopifnot(length(by_dc) == 2L, all(as.character(by_sa8690[8, ])[by_pp] == "Insgesamt"))
by_g   <- which(as.character(by_sa8690[[3]]) == "Gesamtstimmen")
by_ags <- as.character(by_sa8690[[1]])[by_g - 1]
stopifnot(all(grepl("^09[0-9]{6}$", by_ags)), !anyDuplicated(by_ags))
for (by_i in seq_along(by_dc)) {
  by_end  <- if (by_i < length(by_dc)) by_dc[by_i + 1] - 1 else ncol(by_sa8690)
  by_cols <- by_pp[by_pp >= by_dc[by_i] & by_pp <= by_end]
  by_votes <- lapply(by_cols, function(j) by_safe_num(as.character(by_sa8690[[j]])[by_g]))
  names(by_votes) <- by_r6[by_cols]
  by_full_lists[[sub(".*([0-9]{4})$", "\\1", by_r4[by_dc[by_i]])]] <-
    list(ags = by_ags, votes = by_votes)
}
## 1946-1982 from GENESIS. Each file: five title lines ("Stichtag: dd.mm.yyyy"
## on line 5), the measure on line 6 (column 3 = valid votes), the list names
## on line 7, units from line 9 ("-" = none). Gemeinden have 8-digit codes;
## the kreisfreie Städte appear only as 5-digit Kreis rows and get "000".
## Units without a single vote (gemeindefreie Gebiete) are left out, as in the
## Landesamt file. Lists with no vote in the year are dropped.
by_gen_path <- file.path(by_raw_path, "GENESIS 14311-005r")
for (by_yr in c("1946", "1950", "1954", "1958", "1962", "1966",
                "1970", "1974", "1978", "1982")) {
  by_l <- readLines(file.path(by_gen_path, paste0("LTW", by_yr, "_GEMEIN.csv")),
                    warn = FALSE)
  by_l <- sub("\r$", "", iconv(by_l, "latin1", "UTF-8"))
  stopifnot(by_l[1] == "Tabelle: 14311-005r",
            startsWith(by_l[4], "Art der Stimme (Landtagswahl): Gesamtstimmen;"),
            startsWith(by_l[5], paste0("Stichtag: ",
                                       format(as.Date(by_dates[[by_yr]]), "%d.%m.%Y"), ";")),
            startsWith(by_l[6], ";;Gültige Stimmen insgesamt;"))
  by_lab  <- strsplit(by_l[7], ";", fixed = TRUE)[[1]]
  by_rows <- strsplit(by_l[grepl("^[0-9]{2,8};", by_l)], ";", fixed = TRUE)
  stopifnot(all(lengths(by_rows) == length(by_lab)))
  by_code <- vapply(by_rows, `[`, "", 1)
  by_c8   <- by_code[nchar(by_code) == 8]
  by_krfr <- by_code[nchar(by_code) == 5 & !by_code %in% substr(by_c8, 1, 5)]
  by_keep <- which(by_code %in% c(by_c8, by_krfr))
  by_ags  <- ifelse(nchar(by_code[by_keep]) == 5, paste0(by_code[by_keep], "000"), by_code[by_keep])
  by_tot  <- by_safe_num(vapply(by_rows[by_keep], `[`, "", 3))
  by_has  <- !is.na(by_tot)
  stopifnot(length(by_ags) == 2099L, !anyDuplicated(by_ags), all(grepl("^09[0-9]{6}$", by_ags)))
  by_votes <- lapply(4:length(by_lab), function(j)
    by_safe_num(vapply(by_rows[by_keep], `[`, "", j))[by_has])
  names(by_votes) <- by_lab[4:length(by_lab)]
  by_votes <- by_votes[vapply(by_votes, function(v) any(!is.na(v) & v > 0), TRUE)]
  by_sum <- Reduce(`+`, lapply(by_votes, function(v) ifelse(is.na(v), 0, v)))
  by_pin <- by_genesis_offsets[paste(by_yr, by_ags[by_has])]
  by_pin[is.na(by_pin)] <- 0
  stopifnot(all(names(by_genesis_offsets)[startsWith(names(by_genesis_offsets), by_yr)] %in%
                  paste(by_yr, by_ags[by_has])))
  if (any(by_sum - by_tot[by_has] != by_pin))
    stop("BY ", by_yr, " GENESIS: lists minus valid votes differ from the pins in ",
         sum(by_sum - by_tot[by_has] != by_pin), " units")
  by_unmapped <- names(by_votes)[is.na(by_genesis_pins[names(by_votes)]) &
    is.na(vapply(names(by_votes), normalise_party, character(1), fallback = FALSE))]
  if (length(by_unmapped))
    stop("BY ", by_yr, " GENESIS: no mapping for ", paste(by_unmapped, collapse = "; "))
  by_full_lists[[by_yr]] <- list(ags = by_ags[by_has], votes = by_votes)
}
stopifnot(setequal(names(by_full_lists),
                   c("1946", "1950", "1954", "1958", "1962", "1966",
                     "1970", "1974", "1978", "1982", "1986", "1990")))
rm(by_l, by_lab, by_rows, by_code, by_c8, by_krfr, by_keep, by_tot, by_has,
   by_sum, by_pin, by_unmapped, by_yr)
rm(by_sa8690, by_r4, by_r6, by_dc, by_pp, by_g, by_ags, by_i, by_end, by_cols, by_votes)

by_early_years <- c("1946", "1950", "1954", "1958", "1962", "1966",
                     "1970", "1974", "1978", "1982", "1986", "1990")

for (yr in by_early_years) {
  cat("BY", yr, "...")
  yr_dir <- file.path(by_sr_path, paste0("BY_LTW_", yr))

  ## -- Read Ergebnis (party votes) --
  erg_file <- list.files(yr_dir, pattern = "Ergebnis", full.names = TRUE)
  erg_raw  <- read_excel(erg_file, col_names = FALSE, .name_repair = "minimal")

  ## -- Read Wahlbeteiligung (EV, voters) --
  wb_file <- list.files(yr_dir, pattern = "Wahlbeteiligung", full.names = TRUE)
  wb_raw  <- read_excel(wb_file, col_names = FALSE, .name_repair = "minimal")

  ## -- Filter to municipality rows (8-digit AGS starting with "09") --
  ags_erg <- as.character(erg_raw[[1]])
  keep_erg <- grepl("^09[0-9]{6}$", ags_erg)
  erg_data <- erg_raw[keep_erg, ]
  ags_vec  <- ags_erg[keep_erg]

  ags_wb <- as.character(wb_raw[[1]])
  keep_wb <- grepl("^09[0-9]{6}$", ags_wb)
  wb_data <- wb_raw[keep_wb, ]

  ## -- Extract vote counts (Gesamtstimmen = cols 3-9) --
  ## Col 3=total, 4=CSU, 5=SPD, 6=FW, 7=GRÜNE, 8=FDP, 9=sonstige(aggregate)
  valid_v <- by_safe_num(erg_data[[3]])
  csu_v   <- by_safe_num(erg_data[[4]])
  spd_v   <- by_safe_num(erg_data[[5]])
  fw_v    <- by_safe_num(erg_data[[6]])
  gru_v   <- by_safe_num(erg_data[[7]])
  fdp_v   <- by_safe_num(erg_data[[8]])

  ## -- Extract EV and voters from Wahlbeteiligung --
  eligible <- by_safe_num(wb_data[[3]])
  voters   <- by_safe_num(wb_data[[4]])

  ## Safety: Wahlbeteiligung AGS must match Ergebnis AGS
  ags_wb_vec <- ags_wb[keep_wb]
  stopifnot(all(ags_vec == ags_wb_vec))

  ## -- Build mapped votes --
  mapped_sum <- rowSums(cbind(
    ifelse(is.na(csu_v), 0, csu_v),
    ifelse(is.na(spd_v), 0, spd_v),
    ifelse(is.na(fw_v), 0, fw_v),
    ifelse(is.na(gru_v), 0, gru_v),
    ifelse(is.na(fdp_v), 0, fdp_v)
  ))
  other_v <- pmax(valid_v - mapped_sum, 0, na.rm = TRUE)
  ## BY uses Gesamtstimmen (Erst+Zweit combined); each voter casts 2 ballots
  ## (except 1946 which was single-ballot). invalid = total_ballots - valid.
  if (yr == "1946") {
    invalid_v <- voters - valid_v          # single ballot: 1 vote per voter
  } else {
    invalid_v <- voters * 2L - valid_v     # dual ballot: 2 votes per voter
  }

  result <- tibble(
    ags            = ags_vec,
    election_year  = as.integer(yr),
    state          = "09",
    election_date  = as.Date(by_dates[yr]),
    eligible_voters = eligible,
    number_voters  = voters,
    valid_votes    = valid_v,
    invalid_votes  = invalid_v,
    turnout        = voters / eligible,
    csu            = csu_v / valid_v,
    spd            = spd_v / valid_v,
    freie_wahler   = ifelse(is.na(fw_v), NA_real_, fw_v / valid_v),
    gruene         = ifelse(is.na(gru_v), NA_real_, gru_v / valid_v),
    fdp            = fdp_v / valid_v,
    other          = other_v / valid_v,
    cdu_csu        = csu_v / valid_v
  )

  ## -- Every list, where a full source exists (see by_full_lists above) --
  if (yr %in% names(by_full_lists)) {
    fl <- by_full_lists[[yr]]
    m  <- match(ags_vec, fl$ags)
    ## Units the full source leaves out (gemeindefreie Gebiete) cast no votes
    stopifnot(all(is.na(valid_v[is.na(m)])), all(!is.na(valid_v[!is.na(m)])))
    ## ... and every unit with votes in the full source is a Gemeinde here
    stopifnot(all(fl$ags %in% ags_vec))
    z  <- function(v) ifelse(is.na(v), 0, v)
    lv <- lapply(fl$votes, function(v) v[m])
    tot <- Reduce(`+`, lapply(lv, z))
    off <- by_genesis_offsets[paste(yr, ags_vec)]
    off[is.na(off)] <- 0
    bad <- which(!is.na(m) & tot - valid_v != off)
    if (length(bad))
      stop("BY ", yr, ": the lists do not add up to the valid votes in ",
           length(bad), " Gemeinden, e.g. ", ags_vec[bad[1]])
    std <- vapply(names(lv), by_map_list, character(1))
    full <- list()
    for (k in seq_along(lv)) {
      s <- std[[k]]
      full[[s]] <- if (is.null(full[[s]])) lv[[k]] else
        ifelse(is.na(full[[s]]) & is.na(lv[[k]]), NA_real_, z(full[[s]]) + z(lv[[k]]))
    }
    old <- list(csu = csu_v, spd = spd_v, fdp = fdp_v, freie_wahler = fw_v, gruene = gru_v)
    for (s in names(old)) {
      new_s <- if (is.null(full[[s]])) rep(0, length(ags_vec)) else z(full[[s]])
      if (any(z(old[[s]]) != new_s))
        stop("BY ", yr, ": ", s, " differs between the two sources in ",
             sum(z(old[[s]]) != new_s), " Gemeinden")
    }
    result <- result |>
      select(-any_of(c("csu", "spd", "freie_wahler", "gruene", "fdp", "other", "cdu_csu")))
    for (s in names(full)) result[[s]] <- full[[s]] / valid_v
    result$other   <- pmax(valid_v - tot, 0, na.rm = TRUE) / valid_v
    result$cdu_csu <- result$csu
    cat("(", length(lv), "lists) ")
  }

  cat(nrow(result), "munis\n")
  by_results[[yr]] <- result
}

## ---------------------------------------------------------------------------
## Phase 2: 1994-2013  (Landesamt Stimmabgabe + Art d Wahl)
## ---------------------------------------------------------------------------
## Stimmabgabe files contain Gesamtstimmen by party (Insgesamt/Urnenwahl/
## Briefwahl triplets). Each file holds 1-2 elections.
## Structure: rows alternate AGS-row (col3=Erststimmen) / col3=Gesamtstimmen.
## We keep Gesamtstimmen rows. Party names in row 6, "Insgesamt" cols = first
## of each 3-column triplet.
##
## Art d Wahl file: voter counts (Abstimmvermerk + Wahlscheine + Briefwahl)
## for all 19 elections, 3 cols per year starting at col 3.

## -- Read Art d Wahl (voter counts for all years) --
aw_file <- file.path(by_la_path, "Bayern_LTW_ Art d Wahl_1946 - 2023.xlsx")
aw_raw  <- read_excel(aw_file, col_names = FALSE, .name_repair = "minimal")

## Row 4 has election dates; map each to a column offset
aw_r4    <- as.character(aw_raw[4, ])
aw_date_cols <- which(grepl("[0-9]{2}[.][0-9]{2}[.][0-9]{4}", aw_r4, perl = TRUE))
aw_dates_str <- aw_r4[aw_date_cols]

## Map date strings to election years
aw_date_to_year <- function(ds) {
  as.integer(sub(".*([0-9]{4})$", "\\1", ds))
}
aw_year_map <- setNames(aw_date_cols,
                         as.character(sapply(aw_dates_str, aw_date_to_year)))

## Data rows start at row 7; AGS in col 1
aw_ags <- as.character(aw_raw[[1]])
aw_muni <- grepl("^09[0-9]{6}$", aw_ags)
aw_data <- aw_raw[aw_muni, ]
aw_ags_vec <- aw_ags[aw_muni]

## Function to get voters for a given year from Art d Wahl
by_get_voters <- function(year_char) {
  start_col <- aw_year_map[year_char]
  v1 <- by_safe_num(aw_data[[start_col]])      # Abstimmvermerk
  v2 <- by_safe_num(aw_data[[start_col + 1]])   # Wahlscheine
  v3 <- by_safe_num(aw_data[[start_col + 2]])   # Briefwahl
  rowSums(cbind(
    ifelse(is.na(v1), 0, v1),
    ifelse(is.na(v2), 0, v2),
    ifelse(is.na(v3), 0, v3)
  ))
}

## -- Stimmabgabe files: parse party votes --
stimmabgabe_files <- list(
  list(file = "LTW_WV_Art d Stimmabgabe_1994 -1998.xlsx",
       years = c("1994", "1998")),
  list(file = "LTW_WV_Art d Stimmabgabe_2003 - 2008.xlsx",
       years = c("2003", "2008")),
  list(file = "LTW_WV_Art d Stimmabgabe_2013 - 2018.xlsx",
       years = c("2013"))
)

for (sa_info in stimmabgabe_files) {
  sa_file <- file.path(by_la_path, sa_info$file)
  sa_raw  <- read_excel(sa_file, col_names = FALSE, .name_repair = "minimal")

  ## Find election date positions in row 4
  sa_r4 <- as.character(sa_raw[4, ])
  sa_date_cols <- which(grepl("[0-9]{2}[.][0-9]{2}[.][0-9]{4}", sa_r4, perl = TRUE))
  sa_date_vals <- sa_r4[sa_date_cols]
  sa_date_years <- as.character(sapply(sa_date_vals, aw_date_to_year))

  ## Party names in row 6
  sa_r6 <- as.character(sa_raw[6, ])
  sa_party_positions <- which(!is.na(sa_r6) &
                                seq_along(sa_r6) >= sa_date_cols[1])

  ## AGS in col 1, vote type in col 3
  sa_ags  <- as.character(sa_raw[[1]])
  sa_col3 <- as.character(sa_raw[[3]])

  ## Filter: keep Gesamtstimmen rows only
  gesamt_rows <- which(sa_col3 == "Gesamtstimmen")

  ## The AGS for each Gesamtstimmen row is in the preceding row
  erst_rows <- gesamt_rows - 1
  ags_vec <- sa_ags[erst_rows]
  keep_muni <- grepl("^09[0-9]{6}$", ags_vec)

  gesamt_data <- sa_raw[gesamt_rows[keep_muni], ]
  ags_vec     <- ags_vec[keep_muni]

  ## Process each target election year in this file
  for (yr in sa_info$years) {
    ## Find which date column corresponds to this year
    yi <- which(sa_date_years == yr)
    if (length(yi) == 0) next

    cat("BY", yr, "(Stimmabgabe) ...")

    ## Determine party columns for this election year
    col_start <- sa_date_cols[yi]
    col_end   <- if (yi < length(sa_date_cols)) sa_date_cols[yi + 1] - 1 else ncol(sa_raw)

    ## Find party names within this column range
    yr_party_pos <- sa_party_positions[sa_party_positions >= col_start &
                                         sa_party_positions <= col_end]
    yr_party_names <- sa_r6[yr_party_pos]

    ## Map parties; each party has 3 cols, we want the first (Insgesamt)
    mapped_votes <- list()
    for (pi in seq_along(yr_party_pos)) {
      pname <- yr_party_names[pi]
      std   <- by_map_party(pname)
      col_idx <- yr_party_pos[pi]  # "Insgesamt" column
      v <- by_safe_num(gesamt_data[[col_idx]])

      if (!is.na(std)) {
        if (std %in% names(mapped_votes)) {
          mapped_votes[[std]] <- mapped_votes[[std]] + ifelse(is.na(v), 0, v)
        } else {
          mapped_votes[[std]] <- v
        }
      }
    }

    ## Valid votes = sum of all party votes (including unmapped ones)
    all_party_cols <- yr_party_pos
    valid_v <- rep(0, nrow(gesamt_data))
    for (col_idx in all_party_cols) {
      v <- by_safe_num(gesamt_data[[col_idx]])
      valid_v <- valid_v + ifelse(is.na(v), 0, v)
    }

    ## Voters from Art d Wahl
    voters_aw <- by_get_voters(yr)
    ## Match AGS between Art d Wahl and Stimmabgabe
    aw_match <- match(ags_vec, aw_ags_vec)
    voters <- voters_aw[aw_match]

    ## Mapped sum for "other" calculation
    mapped_sum <- rep(0, nrow(gesamt_data))
    for (std_name in names(mapped_votes)) {
      mapped_sum <- mapped_sum + ifelse(is.na(mapped_votes[[std_name]]), 0,
                                        mapped_votes[[std_name]])
    }
    other_v <- pmax(valid_v - mapped_sum, 0, na.rm = TRUE)

    ## BY Gesamtstimmen: dual ballot, invalid = 2*voters - valid
    result <- tibble(
      ags            = ags_vec,
      election_year  = as.integer(yr),
      state          = "09",
      election_date  = as.Date(by_dates[yr]),
      eligible_voters = NA_real_,
      number_voters  = voters,
      valid_votes    = valid_v,
      invalid_votes  = voters * 2L - valid_v,
      turnout        = NA_real_
    )

    ## Add party shares
    for (std_name in names(mapped_votes)) {
      result[[std_name]] <- mapped_votes[[std_name]] / valid_v
    }
    result$other   <- other_v / valid_v
    result$cdu_csu <- result$csu

    cat(nrow(result), "munis\n")
    by_results[[yr]] <- result
  }
}

## ---------------------------------------------------------------------------
## Phase 3: 2018 & 2023  (Stimmbezirk-level files, aggregated to Gemeinde)
## ---------------------------------------------------------------------------
## Data at Stimmbezirk level with 13-digit key: SK(3)+Kreis(3)+Gem(3)+StBez(4).
## AGS = "09" + Kreis(3) + Gem(3).
## Kreisfreie Staedte (Kreis pattern X6X) -> Gem forced to "000".
## Landkreise (X7X+) -> Gem used as-is.
##
## Columns (2018 CSV-Rohdaten / 2023 Rohdaten):
##   Col 1 = Schluessel, Col 2 = Art (0=Urne, 3=Brief)
##   Cols 3-6: A1,A2,A3,A (eligible voters; A=total)
##   Cols 7-10: B1,B2,B3,B (voters; B=total)
##   Erst party cols, D/C/E (valid/invalid/total Erst)
##   Zweit party cols, D/C/E (valid/invalid/total Zweit)
##
## 2018: Erst cols 11-28, D=29,C=30,E=31; Zweit 32-49, D=50,C=51,E=52
## 2023: Erst cols 11-25, valid=26,invalid=27,total=28;
##        Zweit cols 29-43, valid=44,invalid=45,total=46

by_stbez_info <- list(
  "2018" = list(
    file  = file.path(by_sr_path, "Bayern_2018_Landtagswahl.xlsx"),
    sheet = "CSV-Rohdaten StBez Ergebnisse",
    erst_party = 11:28, erst_valid = 29, erst_invalid = 30,
    zweit_party = 32:49, zweit_valid = 50, zweit_invalid = 51,
    eligible_col = 6, voters_col = 10
  ),
  "2023" = list(
    file  = file.path(by_sr_path, "Bayern_2023_Landtagswahl.xlsx"),
    sheet = "Rohdaten StBez Ergebnisse",
    erst_party = 11:25, erst_valid = 26, erst_invalid = 27,
    zweit_party = 29:43, zweit_valid = 44, zweit_invalid = 45,
    eligible_col = 6, voters_col = 10
  )
)

for (yr in c("2018", "2023")) {
  cat("BY", yr, "(Stimmbezirk) ...")
  info <- by_stbez_info[[yr]]

  stb_raw <- read_excel(info$file, sheet = info$sheet,
                         col_names = FALSE, .name_repair = "minimal")

  ## Row 1 = headers, data from row 2
  hdr <- as.character(stb_raw[1, ])
  stb_data <- stb_raw[-1, ]

  ## Extract key and remove surrounding quotes
  keys <- as.character(stb_data[[1]])
  keys <- gsub("'", "", keys)

  ## Extract AGS from 13-digit key
  kreis_code <- substr(keys, 4, 6)
  gem_code   <- substr(keys, 7, 9)
  ## Kreisfreie Staedte: second digit of Kreis is "6" -> Gem = "000"
  is_kreisfrei <- grepl("^.6.$", kreis_code)
  gem_code[is_kreisfrei] <- "000"
  ags_vec <- paste0("09", kreis_code, gem_code)

  ## Eligible voters (A) and voters (B)
  eligible <- by_safe_num(stb_data[[info$eligible_col]])
  voters   <- by_safe_num(stb_data[[info$voters_col]])

  ## Valid/invalid votes: sum Erst + Zweit
  valid_erst    <- by_safe_num(stb_data[[info$erst_valid]])
  invalid_erst  <- by_safe_num(stb_data[[info$erst_invalid]])
  valid_zweit   <- by_safe_num(stb_data[[info$zweit_valid]])
  invalid_zweit <- by_safe_num(stb_data[[info$zweit_invalid]])
  valid_v   <- ifelse(is.na(valid_erst), 0, valid_erst) +
               ifelse(is.na(valid_zweit), 0, valid_zweit)
  invalid_v <- ifelse(is.na(invalid_erst), 0, invalid_erst) +
               ifelse(is.na(invalid_zweit), 0, invalid_zweit)

  ## Party votes: sum Erst + Zweit for each party position
  ## Clean party names from Erst headers (remove prefix for 2023)
  n_parties <- length(info$erst_party)
  erst_hdr  <- hdr[info$erst_party]
  clean_hdr <- gsub("^Erststimmen\\s+", "", erst_hdr)

  ## Map each party
  mapped_votes <- list()
  for (pi in 1:n_parties) {
    pname <- clean_hdr[pi]
    std   <- by_map_party(pname)
    v_erst  <- by_safe_num(stb_data[[info$erst_party[pi]]])
    v_zweit <- by_safe_num(stb_data[[info$zweit_party[pi]]])
    v <- ifelse(is.na(v_erst), 0, v_erst) + ifelse(is.na(v_zweit), 0, v_zweit)

    if (!is.na(std)) {
      if (std %in% names(mapped_votes)) {
        mapped_votes[[std]] <- mapped_votes[[std]] + v
      } else {
        mapped_votes[[std]] <- v
      }
    }
  }

  ## Aggregate to Gemeinde level
  agg_df <- tibble(
    ags     = ags_vec,
    eligible = eligible,
    voters  = voters,
    valid_v = valid_v,
    invalid = invalid_v
  )
  for (std_name in names(mapped_votes)) {
    agg_df[[std_name]] <- mapped_votes[[std_name]]
  }

  std_names <- names(mapped_votes)
  agg_muni <- agg_df |>
    group_by(ags) |>
    summarise(
      eligible = sum(eligible, na.rm = TRUE),
      voters   = sum(voters, na.rm = TRUE),
      valid_v  = sum(valid_v, na.rm = TRUE),
      invalid  = sum(invalid, na.rm = TRUE),
      across(all_of(std_names), ~ sum(.x, na.rm = TRUE)),
      .groups = "drop"
    )

  ## Compute shares
  mapped_sum <- rowSums(agg_muni[std_names], na.rm = TRUE)
  other_v <- pmax(agg_muni$valid_v - mapped_sum, 0, na.rm = TRUE)

  result <- tibble(
    ags            = agg_muni$ags,
    election_year  = as.integer(yr),
    state          = "09",
    election_date  = as.Date(by_dates[yr]),
    eligible_voters = agg_muni$eligible,
    number_voters  = agg_muni$voters,
    valid_votes    = agg_muni$valid_v,
    invalid_votes  = agg_muni$invalid,
    turnout        = agg_muni$voters / agg_muni$eligible
  )
  for (std_name in std_names) {
    result[[std_name]] <- agg_muni[[std_name]] / agg_muni$valid_v
  }
  result$other   <- other_v / agg_muni$valid_v
  result$cdu_csu <- result$csu

  cat(nrow(result), "munis\n")
  by_results[[yr]] <- result
}

all_states[["by"]] <- standardise(bind_rows(by_results))
cat("Bayern total:", nrow(all_states[["by"]]), "rows\n\n")


###############################################################################
####                      Rheinland-Pfalz (07)                             ####
###############################################################################

cat("=== RHEINLAND-PFALZ ===\n")

rp_raw_path <- file.path(raw_path, "Rheinland-Pfalz")

rp_safe_num <- function(x) {
  x <- as.character(x)
  x[x == "-" | x == "" | x == "\u2013"] <- NA
  suppressWarnings(as.numeric(x))
}

rp_results <- list()

## ---------- 1979-2016 from LW_RLP_1979_2021.xlsx ----------
## Source: Landeswahlleiter RLP, municipality-level Landesstimmen 1979-2021
## Format: 12-digit AGS (col 1), name (col 2), Stichtag (col 3)
##   - Party headers in row 3, sub-headers in row 4
##   - Landesstimmen in even columns (4,6,...,106); WKS in odd (5,7,...,107)
##   - Gesamtsumme LS in col 106 = valid_votes
##   - Forward-fill needed: AGS appears only on first row of each municipality block
##   - No eligible_voters/number_voters/invalid_votes in this file
##   - We process 1979-2016 here; 2021 uses LW_2021_GESAMT.xlsx (has turnout data)
## Note on WKS: RLP only had single vote before 1991; WKS=0 for 1979/1983/1987

rp_multi_xlsx <- file.path(rp_raw_path, "LW_RLP_1979_2021.xlsx")
rp_multi_raw <- read_excel(rp_multi_xlsx, col_names = FALSE, .name_repair = "minimal")

## --- Parse Landesstimme party columns from row 3 ---
## Even columns (4,6,8,...,104) are Landesstimmen
rp_m_header <- as.character(rp_multi_raw[3, ])
rp_m_parties <- list()
for (ci in seq(4, 104, by = 2)) {
  pname <- trimws(rp_m_header[ci])
  if (is.na(pname) || pname == "" || pname == "Gesamtsumme") next
  # Skip individual WKS-only candidates (names with commas or "parteilos/parteiunabhängig")
  if (grepl(",", pname) || grepl("^partei(los|unabh)", pname, ignore.case = TRUE) ||
      grepl("^SIGGI", pname, ignore.case = TRUE)) next
  std <- normalise_party(pname)
  ## "DA" in this file is the Wählergemeinschaft Deutsche Allianz – Heimatbündnis
  ## Rheinland-Pfalz (1991 only, 0.2 %), close to the DLVH's forerunner Deutsche
  ## Allianz – Vereinigte Rechte; the official result table lists it as DLVH. It
  ## is not the Demokratischer Aufbruch that `da` holds in Sachsen 1990.
  if (identical(pname, "DA")) std <- "deutsche_liga"
  rp_m_parties[[as.character(ci)]] <- std
}
cat("  1979-2016 file: mapped", length(rp_m_parties), "Landesstimme party columns\n")

## --- Extract data rows (row 5 onward; rows 1-4 are title/headers) ---
rp_m_ags12 <- as.character(rp_multi_raw[[1]])[5:nrow(rp_multi_raw)]
rp_m_names <- as.character(rp_multi_raw[[2]])[5:nrow(rp_multi_raw)]
rp_m_dates <- as.character(rp_multi_raw[[3]])[5:nrow(rp_multi_raw)]
rp_m_data  <- rp_multi_raw[5:nrow(rp_multi_raw), ]

## --- Forward-fill AGS and name ---
for (i in seq_along(rp_m_ags12)) {
  if (is.na(rp_m_ags12[i]) || rp_m_ags12[i] == "NA") {
    if (i > 1) {
      rp_m_ags12[i] <- rp_m_ags12[i - 1]
      rp_m_names[i] <- rp_m_names[i - 1]
    }
  }
}

## --- Convert 12-digit AGS to 8-digit ---
## Format: first 5 digits (state+kreis) + last 3 digits (gemeinde)
rp_m_ags8 <- paste0(substr(rp_m_ags12, 1, 5), substr(rp_m_ags12, 10, 12))

## --- Parse election dates ---
rp_m_iso_dates <- as.Date(rp_m_dates, format = "%d.%m.%Y")
rp_m_years <- as.integer(format(rp_m_iso_dates, "%Y"))

## --- Gesamtsumme LS (col 106) = valid_votes ---
rp_m_valid <- rp_safe_num(rp_m_data[[106]])

## --- Process each election year (1979-2016 only) ---
rp_target_years <- c(1979L, 1983L, 1987L, 1991L, 1996L, 2001L, 2006L, 2011L, 2016L)

for (yr in rp_target_years) {
  yr_mask <- rp_m_years == yr & !is.na(rp_m_years)
  cat("  RP", yr, ":", sum(yr_mask), "rows\n")

  yr_ags   <- rp_m_ags8[yr_mask]
  yr_date  <- rp_m_iso_dates[yr_mask][1]
  yr_valid <- rp_m_valid[yr_mask]
  yr_data  <- rp_m_data[yr_mask, ]

  result <- tibble(
    ags             = yr_ags,
    election_year   = yr,
    state           = "07",
    election_date   = yr_date,
    eligible_voters = NA_real_,
    number_voters   = NA_real_,
    valid_votes     = yr_valid,
    invalid_votes   = NA_real_
  )

  ## --- Extract party vote counts ---
  mapped_sum <- rep(0, nrow(result))
  party_names_seen <- c()
  for (ci_str in names(rp_m_parties)) {
    ci  <- as.integer(ci_str)
    std <- rp_m_parties[[ci_str]]
    v   <- rp_safe_num(yr_data[[ci]])
    col_n <- paste0(std, "_n")
    if (col_n %in% names(result)) {
      result[[col_n]] <- ifelse(is.na(result[[col_n]]), 0, result[[col_n]]) +
                         ifelse(is.na(v), 0, v)
    } else {
      result[[col_n]] <- ifelse(is.na(v), 0, v)
    }
    mapped_sum <- mapped_sum + ifelse(is.na(v), 0, v)
    party_names_seen <- c(party_names_seen, std)
  }
  party_names_seen <- unique(party_names_seen)
  result$other_n <- pmax(yr_valid - mapped_sum, 0, na.rm = TRUE)

  gerda_require_mapped(result, "ags", paste0("state_raw_result_", unique(result$state), "_", unique(result$election_year)))
  result <- result |> filter(!is.na(ags))

  ## --- Convert to vote shares ---
  result <- result |> mutate(turnout = NA_real_)
  for (std_name in c(party_names_seen, "other")) {
    result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
  }
  result$cdu_csu <- result$cdu
  result <- result |> select(-ends_with("_n"))

  rp_results[[as.character(yr)]] <- result
}

## ---------- 2021 from LW_2021_GESAMT.xlsx ----------
## 2021 election from official state statistics office
## Source: LW_2021_GESAMT.xlsx, sheet "LW_GESAMT_daten20210329_1228"
## Format: 13-digit ID, GUW rows (G=Gesamt, U=Urnenwahl, W=Briefwahl)
##   - Municipality rows: pos 9-11 != "000" AND pos 12-13 == "00" AND prefix != "000"
##   - Kreisfreie Städte: prefix "000" with "Kreisfreie Stadt" in name
##   - AGS = "07" + substr(ID, 4, 6) + substr(ID, 9, 11)
## Landesstimme (Zweitstimme) in cols 50-85; Erststimme in cols 14-49

rp_xlsx <- file.path(rp_raw_path, "LW_2021_GESAMT.xlsx")
rp_raw <- read_excel(rp_xlsx, sheet = "LW_GESAMT_daten20210329_1228",
                     col_names = FALSE, .name_repair = "minimal")

## --- Parse Landesstimme party columns from header (row 1) ---
## Landesstimme party counts are in even columns 54, 56, ..., 84
rp_header <- as.character(rp_raw[1, ])
rp_parties <- list()
for (ci in seq(54, 84, by = 2)) {
  pname <- trimws(rp_header[ci])
  if (is.na(pname) || pname == "" || pname == "%") next
  if (grepl("^Gesamtsumme$|^Sonstige$|^Insgesamt$|^Gültige$|^ungültige$", pname, ignore.case = TRUE)) next
  std <- normalise_party(pname)
  rp_parties[[as.character(ci)]] <- std
}
cat("  Mapped", length(rp_parties), "Landesstimme party columns\n")

## --- Extract data rows (row 2 onward, row 1 is header) ---
rp_ids   <- as.character(rp_raw[[1]])[2:nrow(rp_raw)]
rp_names <- as.character(rp_raw[[3]])[2:nrow(rp_raw)]
rp_guw   <- as.character(rp_raw[[4]])[2:nrow(rp_raw)]
rp_data  <- rp_raw[2:nrow(rp_raw), ]

## --- Filter to G (Gesamt) rows only ---
g_mask  <- rp_guw == "G"
rp_ids   <- rp_ids[g_mask]
rp_names <- rp_names[g_mask]
rp_data  <- rp_data[g_mask, ]

## --- Select municipality-level rows ---
## Municipalities: pos 9-11 != "000" AND pos 12-13 == "00" AND prefix != "000"
muni_mask <- substr(rp_ids, 9, 11) != "000" &
             substr(rp_ids, 12, 13) == "00" &
             substr(rp_ids, 1, 3) != "000"
## Kreisfreie Städte: prefix "000", name contains "Kreisfreie Stadt"
kfs_mask <- substr(rp_ids, 1, 3) == "000" &
            grepl("Kreisfreie Stadt", rp_names)
row_mask <- muni_mask | kfs_mask

rp_ids   <- rp_ids[row_mask]
rp_names <- rp_names[row_mask]
rp_data  <- rp_data[row_mask, ]

cat("  Selected", sum(muni_mask[row_mask | TRUE][1:length(row_mask)]), "municipality +",
    sum(kfs_mask[row_mask | TRUE][1:length(row_mask)]), "kreisfreie Stadt rows\n")

## --- Compute AGS ---
rp_ags <- paste0("07", substr(rp_ids, 4, 6), substr(rp_ids, 9, 11))

## --- Extract vote metadata (Landesstimme) ---
eligible_v <- rp_safe_num(rp_data[[6]])   # Wahlberechtigte
voters     <- rp_safe_num(rp_data[[10]])  # Wähler
invalid_v  <- rp_safe_num(rp_data[[50]])  # ungültige Zweitstimmen
valid_v    <- rp_safe_num(rp_data[[52]])  # Gültige Zweitstimmen

result <- tibble(
  ags             = rp_ags,
  election_year   = 2021L,
  state           = "07",
  election_date   = as.Date("2021-03-14"),
  eligible_voters = eligible_v,
  number_voters   = voters,
  valid_votes     = valid_v,
  invalid_votes   = invalid_v
)

## --- Extract party vote counts ---
mapped_sum <- rep(0, nrow(result))
party_names_seen <- c()
for (ci_str in names(rp_parties)) {
  ci  <- as.integer(ci_str)
  std <- rp_parties[[ci_str]]
  v   <- rp_safe_num(rp_data[[ci]])
  col_n <- paste0(std, "_n")
  if (col_n %in% names(result)) {
    result[[col_n]] <- ifelse(is.na(result[[col_n]]), 0, result[[col_n]]) +
                       ifelse(is.na(v), 0, v)
  } else {
    result[[col_n]] <- ifelse(is.na(v), 0, v)
  }
  mapped_sum <- mapped_sum + ifelse(is.na(v), 0, v)
  party_names_seen <- c(party_names_seen, std)
}
party_names_seen <- unique(party_names_seen)
result$other_n <- pmax(valid_v - mapped_sum, 0, na.rm = TRUE)

gerda_require_mapped(result, "ags", paste0("state_raw_result_", unique(result$state), "_", unique(result$election_year)))
result <- result |> filter(!is.na(ags))

## --- Convert to vote shares ---
result <- result |> mutate(turnout = ifelse(eligible_voters > 0, number_voters / eligible_voters, NA_real_))
for (std_name in c(party_names_seen, "other")) {
  result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
}
result$cdu_csu <- result$cdu
result <- result |> select(-ends_with("_n"))

cat("  RP 2021:", nrow(result), "munis\n")
rp_results[["2021"]] <- result

## ---------- 2026 from LW_2026_Endergebnis_Stimmbezirksebene.xlsx ----------
## Endgültiges Ergebnis (Landeswahlausschuss 02.04.2026), wahlen.rlp.de. Same
## 13-digit key as 2021: Bezirk(1) WK(2) Kreis(3) VG(2) Gemeinde(3) Stadtteil(2),
## AGS = "07" + Kreis + Gemeinde. Use the XLSX, NOT the CSV twin published next
## to it: the CSV writes every key of 11+ digits in Excel scientific notation
## ("1,01132E+12"), which destroys the VG and Gemeinde digits.
## Gemeinde units are Stimmbezirkskennzeichen GD (Ortsgemeinde), VF
## (verbandsfreie Gemeinde) and KS (kreisfreie Stadt), each once, GUW = G
## (Urne + Brief). Together they sum exactly to the Land row, postal votes
## included.
##
## POOLED MUNICIPALITIES: 58 small Ortsgemeinden have no counts of their own
## (§ 57 II LWO, § 10 III LWahlG -- too few voters to count separately). Their
## electorate and ballots are booked inside a neighbouring Gemeinde of the same
## Verbandsgemeinde (40 receivers, flagged "+" in "Zusammenlegung Aufnahme").
## They are KEPT AS PUBLISHED: donor rows carry NA counts, receiving rows carry
## the pooled unit. A donor has no electorate in the source, so any split would
## need an outside population series. The donor -> receiver map is written to
## data/state_elections/metadata/rp_2026_pooled_municipalities.csv.

rp26_xlsx <- file.path(rp_raw_path, "LW_2026_Endergebnis_Stimmbezirksebene.xlsx")
rp26_hdr  <- as.character(unlist(read_excel(rp26_xlsx, sheet = 1, col_names = FALSE,
                                            skip = 2, n_max = 1, .name_repair = "minimal")))
rp26_hdr  <- trimws(gsub("\\s+", " ", rp26_hdr))
## Data from row 4: the key columns are then purely numeric, so readxl keeps the
## full 13-digit integers (a text first row would turn the column into text).
rp26_raw  <- read_excel(rp26_xlsx, sheet = 1, col_names = FALSE, skip = 3,
                        .name_repair = "minimal")
stopifnot(ncol(rp26_raw) == length(rp26_hdr), is.numeric(rp26_raw[[1]]))
rp26_col  <- function(label) {
  idx <- which(rp26_hdr == label)
  if (length(idx) != 1) stop("RP 2026: expected one column '", label, "'")
  idx
}

rp26_key  <- sprintf("%013.0f", rp26_raw[[1]])
rp26_kz   <- as.character(rp26_raw[[3]])
rp26_guw  <- as.character(rp26_raw[[5]])
rp26_rows <- which(rp26_guw == "G" & rp26_kz %in% c("GD", "VF", "KS"))
rp26_land <- which(rp26_guw == "G" & rp26_kz == "LD")
stopifnot(length(rp26_land) == 1)

rp26 <- rp26_raw[rp26_rows, ]
rp26_ags <- paste0("07", substr(rp26_key[rp26_rows], 4, 6),
                   substr(rp26_key[rp26_rows], 9, 11))
stopifnot(!anyDuplicated(rp26_ags), all(grepl("^07\\d{6}$", rp26_ags)))

## Landesstimmen block: "ungültige/gültige Landesstimmen", then party/percent
## pairs up to the fixed-width tail. Lists that stood only in some Wahlkreise
## (two independent candidates, Team Todenhöfer, Die PARTEI) have an empty
## Landesstimme column and are skipped.
rp26_inv_col   <- rp26_col("ungültige Landesstimmen")
rp26_valid_col <- rp26_col("gültige Landesstimmen")
rp26_party_cols <- which(seq_along(rp26_hdr) > rp26_valid_col + 1 &
                         !is.na(rp26_hdr) & rp26_hdr != "NA" &
                         !grepl("Prozent$|^Berechnung|^Zusammenlegung", rp26_hdr))
rp26_party_cols <- rp26_party_cols[!is.na(rp_safe_num(unlist(rp26_raw[rp26_land, rp26_party_cols])))]
cat("  RP 2026: Landesstimme lists:", paste(rp26_hdr[rp26_party_cols], collapse = ", "), "\n")

rp26_abgabe <- rp_safe_num(rp26[[rp26_col("Zusammenlegung Abgabe Identifikationsschlüssel")]])
rp26_donor  <- !is.na(rp26_abgabe)

result <- tibble(
  ags             = rp26_ags,
  election_year   = 2026L,
  state           = "07",
  election_date   = as.Date("2026-03-22"),
  eligible_voters = rp_safe_num(rp26[[rp26_col("A")]]),
  number_voters   = rp_safe_num(rp26[[rp26_col("B")]]),
  valid_votes     = rp_safe_num(rp26[[rp26_valid_col]]),
  invalid_votes   = rp_safe_num(rp26[[rp26_inv_col]])
)
## Donors are empty in the source; everyone else is fully reported
stopifnot(all(is.na(result$eligible_voters[rp26_donor])),
          all(is.na(result$number_voters[rp26_donor])),
          !anyNA(result$eligible_voters[!rp26_donor]),
          !anyNA(result$valid_votes[!rp26_donor]),
          all(result$valid_votes[!rp26_donor] + result$invalid_votes[!rp26_donor] ==
                result$number_voters[!rp26_donor]))

mapped_sum <- rep(0, nrow(result))
party_names_seen <- c()
for (ci in rp26_party_cols) {
  std <- normalise_party(rp26_hdr[ci])
  v   <- rp_safe_num(rp26[[ci]])
  v[is.na(v) & !rp26_donor] <- 0          # blank = no votes, except for donors
  col_n <- paste0(std, "_n")
  result[[col_n]] <- if (col_n %in% names(result)) result[[col_n]] + v else v
  mapped_sum <- mapped_sum + ifelse(is.na(v), 0, v)
  party_names_seen <- c(party_names_seen, std)
}
party_names_seen <- unique(party_names_seen)
stopifnot(all(mapped_sum[!rp26_donor] == result$valid_votes[!rp26_donor]))
result$other_n <- ifelse(rp26_donor, NA_real_, result$valid_votes - mapped_sum)

## Reconcile against the file's own Land row
rp26_land_vals <- sapply(c(rp26_col("A"), rp26_col("B"), rp26_valid_col),
                         function(ci) rp_safe_num(rp26_raw[[ci]][rp26_land]))
stopifnot(all(c(sum(result$eligible_voters, na.rm = TRUE),
                sum(result$number_voters, na.rm = TRUE),
                sum(result$valid_votes, na.rm = TRUE)) == rp26_land_vals))

## Donor -> receiver map. The "Abgabe" key names the receiving Stimmbezirk
## (13-digit key + 5-digit Stimmbezirk-Id) and is stored as a double, which
## still holds the leading 13 digits exactly.
rp26_recv_key <- substr(sprintf("%018.0f", rp26_abgabe[rp26_donor]), 1, 11)
rp26_pool <- tibble(
  election_year  = 2026L,
  donor_ags      = rp26_ags[rp26_donor],
  donor_name     = as.character(rp26[[4]][rp26_donor]),
  receiver_ags   = paste0("07", substr(rp26_recv_key, 4, 6), substr(rp26_recv_key, 9, 11)),
  reason         = as.character(rp26[[rp26_col("Zusammenlegung Grund")]][rp26_donor])
)
rp26_pool$receiver_name <- as.character(rp26[[4]])[match(rp26_pool$receiver_ags, rp26_ags)]
rp26_flagged <- rp26_ags[as.character(rp26[[rp26_col("Zusammenlegung Aufnahme")]]) %in% "+"]
stopifnot(!anyNA(rp26_pool$receiver_name),
          setequal(unique(rp26_pool$receiver_ags), rp26_flagged),
          all(substr(rp26_pool$donor_ags, 1, 5) == substr(rp26_pool$receiver_ags, 1, 5)))
fwrite(rp26_pool |> relocate(receiver_name, .after = receiver_ags),
       "data/state_elections/metadata/rp_2026_pooled_municipalities.csv")
cat(sprintf("  RP 2026: %d donor municipalities pooled into %d receivers (%s eligible)\n",
            nrow(rp26_pool), length(rp26_flagged),
            format(sum(result$eligible_voters[result$ags %in% rp26_flagged]), big.mark = ",")))
result$flag_pooled <- as.integer(result$ags %in% c(rp26_pool$donor_ags, rp26_flagged))

gerda_require_mapped(result, "ags", "state_raw_result_07_2026")

result <- result |> mutate(turnout = ifelse(eligible_voters > 0, number_voters / eligible_voters, NA_real_))
for (std_name in c(party_names_seen, "other")) {
  result[[std_name]] <- result[[paste0(std_name, "_n")]] / result$valid_votes
}
result$cdu_csu <- result$cdu
result <- result |> select(-ends_with("_n"))

cat("  RP 2026:", nrow(result), "munis\n")
rp_results[["2026"]] <- result

all_states[["rp"]] <- standardise(bind_rows(rp_results))
cat("Rheinland-Pfalz total:", nrow(all_states[["rp"]]), "rows\n\n")


###############################################################################
####                     FINAL: Bind and write                             ####
###############################################################################

state_unharm <- bind_rows(all_states)

# Remove HE county-level aggregate rows that coexist with their constituent municipalities
# 06439000 (Schwalm-Eder 1946, VV=57) and 06535000 (Werra-Meissner 1958, VV=0)
# are gemeindefreie Gebiete/county aggregates mixed with municipality-level data
he_agg_rows <- state_unharm$ags %in% c("06439000", "06535000")
if (any(he_agg_rows)) {
  cat(sprintf("Removing %d HE county-aggregate rows (AGS 06439000, 06535000)\n",
              sum(he_agg_rows)))
  state_unharm <- state_unharm[!he_agg_rows, ]
}

# flag_pooled: 1 = the row belongs to a unit whose counts the source pooled across
# municipalities -- a donor without counts of its own (all counts NA) or the
# receiver whose counts include it. Set where the source identifies the pooling:
# RP 2026 (58 donors, 40 receivers; pairs in
# data/state_elections/metadata/rp_2026_pooled_municipalities.csv), NI 2017
# (2 donors in Jerxheim; ni_pooled_municipalities.csv) and TH 2024 (4 donors;
# the source does not name the receiving Gemeinde). 0 elsewhere.
state_unharm$flag_pooled <- ifelse(is.na(state_unharm$flag_pooled), 0L,
                                   as.integer(state_unharm$flag_pooled))

# flag_postal_allocated: 1 = the pipeline gave the row postal votes the source
# counted above it or in another Gemeinde (pooled Briefwahlbezirke, the
# Thüringen Wahlkreis residual, the Sachsen Briefwahl pools), so its counts,
# turnout and shares are partly modelled. See postal_alloc_log.
state_unharm$flag_postal_allocated <- as.integer(
  paste(state_unharm$election_year, state_unharm$ags) %in% postal_alloc_log)
cat(sprintf("flag_postal_allocated: %d rows\n", sum(state_unharm$flag_postal_allocated)))

# Rows with valid votes but every recorded party share exactly 0: the party
# columns were not recovered (BB 1994 OCR, 23 Gemeinden, e.g. Fürstenwalde), not
# a municipality where nobody voted for a named party. Left as 0 they publish
# other = 1 and cdu_csu = 0; the shares are unknown, so NA.
share_cols_all <- setdiff(names(state_unharm), c(meta_cols, "other", "cdu_csu",
                                                 grep("^flag_", names(state_unharm), value = TRUE)))
share_mat <- as.data.frame(state_unharm)[share_cols_all]
no_party <- !is.na(state_unharm$valid_votes) & state_unharm$valid_votes > 0 &
  rowSums(!is.na(share_mat)) > 0 & rowSums(share_mat, na.rm = TRUE) == 0
if (any(no_party)) {
  cat(sprintf("Party shares not recovered (all 0 with valid votes > 0), set to NA: %d rows (%s)\n",
              sum(no_party), paste(unique(paste(state_unharm$state[no_party],
                                               state_unharm$election_year[no_party])), collapse = ", ")))
  for (cl in c(share_cols_all, "other", "cdu_csu")) state_unharm[[cl]][no_party] <- NA_real_
}

# Flag (but keep) rows with valid_votes == 0 (gemeindefreie Gebiete, empty municipalities)
# These are real administrative units with persistent AGS codes — needed for balanced panels
# Note: valid_votes = NA is kept unflagged (e.g. HB pre-1999 percentages only).
state_unharm$flag_no_valid_votes <- ifelse(
  !is.na(state_unharm$valid_votes) & state_unharm$valid_votes == 0, 1L, 0L
)
cat(sprintf("Flagged %d rows with valid_votes == 0\n", sum(state_unharm$flag_no_valid_votes)))

# Legacy flag: eligible_voters=0 but valid_votes>0 before neutralization.
# This arithmetic diagnostic does NOT identify actual postal districts. It also
# catches missing/corrupt participation fields (for example, garbled historical OCR).
# See data/state_elections/metadata/source_limitations.csv for known limitations.
state_unharm$flag_briefwahl_only <- ifelse(
  !is.na(state_unharm$eligible_voters) & state_unharm$eligible_voters == 0 &
  !is.na(state_unharm$valid_votes) & state_unharm$valid_votes > 0, 1L, 0L
)
n_brief <- sum(state_unharm$flag_briefwahl_only)
if (n_brief > 0) {
  cat(sprintf("Flagged %d rows with zero electorate and positive votes (legacy flag)\n", n_brief))
  # Participation is not interpretable on these zero-electorate rows.
  # Preserve vote fields without asserting they are correct: historical source
  # gaps/extraction errors and pooled postal rows need separate source review.
  idx_brief <- state_unharm$flag_briefwahl_only == 1
  state_unharm$eligible_voters[idx_brief] <- NA_real_
  state_unharm$number_voters[idx_brief] <- NA_real_
  state_unharm$turnout[idx_brief] <- NA_real_
  cat(sprintf("Set EV/NV/turnout to NA for %d zero-electorate/positive-vote rows\n", sum(idx_brief)))
}

# HE 1958/1962 source omissions remain NA through pre-reform aggregation.
# Do not infer missingness from zero: observed zeros must remain observed.

# Clamp known negative invalid_votes to 0 (Briefwahl allocation rounding artifacts).
# Omitting na.rm preserves unknown counts; pmax(NA, 0, na.rm=TRUE) invents zero.
n_neg_iv <- sum(state_unharm$invalid_votes < 0, na.rm = TRUE)
if (n_neg_iv > 0) {
  cat(sprintf("Clamping %d rows with negative invalid_votes to 0\n", n_neg_iv))
  state_unharm$invalid_votes <- pmax(state_unharm$invalid_votes, 0)
}

# Flag turnout > 1 before capping (mirrors federal pipeline flag)
state_unharm <- state_unharm |>
  mutate(
    flag_naive_turnout_above_1 = ifelse(!is.na(turnout) & is.finite(turnout) & turnout > 1, 1, 0)
  )
n_turnout_above_1 <- sum(state_unharm$flag_naive_turnout_above_1, na.rm = TRUE)
if (n_turnout_above_1 > 0) {
  cat(sprintf("Flagged %d rows with turnout > 1 (flag_naive_turnout_above_1)\n", n_turnout_above_1))
}

# Safety net: cap turnout at plausible range; set Inf/NaN to NA
state_unharm <- state_unharm |>
  mutate(
    turnout = ifelse(is.finite(turnout), turnout, NA_real_),
    turnout = ifelse(!is.na(turnout) & turnout > 1.5, NA_real_, turnout)
  )
n_bad_turnout <- sum(is.na(state_unharm$turnout) & !is.na(state_unharm$eligible_voters))
if (n_bad_turnout > 0) {
  cat(sprintf("Note: %d rows have NA turnout (non-finite or >150%%)\n", n_bad_turnout))
}

# Derived cdu_csu = CDU + CSU where both are recorded; exclude it from party sums.
# The official MV 1990 workbook and state result explicitly list CSU and DSU
# separately. Preserve both source identities; DSU is not part of cdu_csu.
state_unharm <- state_unharm |>
  mutate(
    cdu_csu = case_when(
      state == "09" ~ csu,                                        # Bavaria: CSU only
      !is.na(cdu) & !is.na(csu) ~ cdu + csu,                     # Both present (MV 1990 CSU)
      !is.na(cdu)   ~ cdu,                                        # CDU only
      TRUE           ~ cdu_csu                                     # Fallback
    )
  )

# Standardise column ordering: meta_cols, sorted party cols, other, cdu_csu
state_unharm <- standardise(state_unharm)

cat("\n=== Final dataset ===\n")
cat("Total rows:", nrow(state_unharm), "\n")
cat("Number of party columns:", sum(!names(state_unharm) %in% c(meta_cols, "other", "cdu_csu")), "\n")
cat("State-year combinations:\n")
print(table(state_unharm$state, state_unharm$election_year))

# Replace Inf with NA (division by valid_votes=0 produces Inf shares)
state_unharm <- state_unharm |>
  mutate(across(where(is.numeric), ~ ifelse(is.infinite(.), NA_real_, .)))

# Drop always-zero party columns (party existed in raw data but never had votes)
party_cols_all <- setdiff(names(state_unharm), c(meta_cols, "other", "cdu_csu",
  "flag_naive_turnout_above_1", "flag_no_valid_votes", "flag_briefwahl_only", "flag_pooled",
  "flag_postal_allocated"))
always_zero <- sapply(party_cols_all, function(col) {
  all(state_unharm[[col]] == 0 | is.na(state_unharm[[col]]), na.rm = FALSE)
})
if (any(always_zero)) {
  drop_cols <- names(which(always_zero))
  cat(sprintf("Dropping %d always-zero party columns: %s\n",
              length(drop_cols), paste(head(drop_cols, 10), collapse = ", ")))
  if (length(drop_cols) > 10) cat(sprintf("  ... and %d more\n", length(drop_cols) - 10))
  state_unharm <- state_unharm |> select(-all_of(drop_cols))
}

# Relocate: move flag_* and perc_total_votes_incongruence to the front
# so data-quality flags are visible near the metadata (requested in GitHub #7).
front_meta <- intersect(
  c("ags", "election_year", "election_date", "state", "state_name",
    "ags_name_21", "ags_name",
    "eligible_voters", "number_voters", "valid_votes", "invalid_votes",
    "turnout"),
  names(state_unharm)
)
front_flags <- grep("^flag_|^perc_total_votes", names(state_unharm), value = TRUE)
other_cols  <- setdiff(names(state_unharm), c(front_meta, front_flags))
state_unharm <- state_unharm |>
  dplyr::relocate(dplyr::all_of(c(front_meta, front_flags, other_cols)))

# Postal allocation companion tables (Hanno Hilbig's suggestions of 2026-10):
#  - state_postal_pools.csv: every pooled postal district distributed above,
#    with its source totals, receivers, weight and capped receivers;
#  - state_postal_receivers.csv: per municipality-year, the voters and valid
#    votes it received from pools (summed over pools) and the pool ids, so the
#    modelled part of a row's counts is known;
#  - postal_allocation_rules.csv: per state and election, how postal votes are
#    handled.
## The rows' AGS must be in state_unharm and every pool fully handed out.
st_code <- c(SH = "01", NI = "03", HE = "06", BB = "12", MV = "13", SN = "14", ST = "15", TH = "16")
pools_tbl <- bind_rows(postal_pool_log) |>
  mutate(state = unname(st_code[state_abbr]), .before = 1)
recv_tbl <- bind_rows(postal_recv_log) |>
  mutate(state = unname(st_code[substr(pool_id, 1, 2)]), .before = 1)
stopifnot(!anyNA(pools_tbl$state), !anyDuplicated(pools_tbl$pool_id))
cons <- recv_tbl |> group_by(pool_id) |>
  summarise(v = sum(voters_allocated), vv = sum(valid_votes_allocated), .groups = "drop") |>
  inner_join(pools_tbl, by = "pool_id")
stopifnot(nrow(cons) == nrow(pools_tbl),
          all(is.na(cons$pool_voters) | abs(cons$v - cons$pool_voters) < 1e-6),
          all(is.na(cons$pool_valid_votes) | abs(cons$vv - cons$pool_valid_votes) < 1e-6))
recv_rows <- recv_tbl |>
  group_by(state, election_year, ags) |>
  summarise(postal_voters_allocated = sum(voters_allocated),
            postal_valid_votes_allocated = sum(valid_votes_allocated),
            postal_pool_ids = paste(pool_id, collapse = ";"), .groups = "drop") |>
  inner_join(state_unharm |> select(state, election_year, ags, number_voters,
                                    valid_votes, flag_postal_allocated),
             by = c("state", "election_year", "ags")) |>
  mutate(share_of_voters_allocated = postal_voters_allocated / number_voters,
         share_of_valid_votes_allocated = postal_valid_votes_allocated / valid_votes)
n_recv <- n_distinct(paste(recv_tbl$election_year, recv_tbl$ags))
stopifnot(nrow(recv_rows) == n_recv,
          all(recv_rows$flag_postal_allocated == 1),
          sum(state_unharm$flag_postal_allocated) == n_recv)
fwrite(pools_tbl |> select(-state_abbr),
       "data/state_elections/metadata/state_postal_pools.csv")
fwrite(recv_rows |> select(-flag_postal_allocated, -number_voters, -valid_votes),
       "data/state_elections/metadata/state_postal_receivers.csv")

## One row per state and election in state_unharm.
excluded <- c("01 1983", "12 1990", "12 1994", "13 1990")   # in-person votes only
rules <- state_unharm |>
  distinct(state, election_year) |>
  left_join(pools_tbl |>
              group_by(state, election_year) |>
              summarise(allocation = paste(unique(sub("^\\S+ \\d{4} ", "", allocation)), collapse = "; "),
                        weight = paste(unique(weight), collapse = "; "),
                        n_pools = n(), pool_voters = sum(pool_voters),
                        n_receivers = sum(n_receivers), n_capped = sum(n_capped),
                        .groups = "drop"),
            by = c("state", "election_year")) |>
  mutate(postal_votes = case_when(
           !is.na(n_pools) ~ "pooled in the source; distributed over the municipalities each pool serves",
           paste(state, election_year) %in% excluded ~ "not in the data (in-person votes only)",
           TRUE ~ "not pooled in the source (none distributed by GERDA)"),
         counts = case_when(
           grepl("Wahlkreis residual|lead-Gemeinde", allocation) ~ "fractional",
           !is.na(n_pools) ~ "integer, pools handed out exactly",
           TRUE ~ NA_character_),
         n_pools = coalesce(n_pools, 0L), n_receivers = coalesce(n_receivers, 0L),
         n_capped = coalesce(n_capped, 0L)) |>
  arrange(state, election_year) |>
  select(state, election_year, postal_votes, allocation, weight, counts,
         n_pools, pool_voters, n_receivers, n_capped)
fwrite(rules, "data/state_elections/metadata/postal_allocation_rules.csv")
cat(sprintf("Postal companion tables: %d pools, %d receiver rows, %d state-elections\n",
            nrow(pools_tbl), nrow(recv_rows), nrow(rules)))

# Shares withheld because the source figure is impossible (see
# gerda_state_withheld_shares()): the share and the residual `other` become NA,
# but only while the source still prints the pinned value.
for (i in seq_len(nrow(withheld <- gerda_state_withheld_shares()))) {
  w <- withheld[i, ]
  hit <- which(state_unharm$state == w$state & state_unharm$election_year == w$election_year &
                 state_unharm$ags == w$ags)
  stopifnot(length(hit) == 1, isTRUE(abs(state_unharm[[w$party]][hit] - w$source_share) < 1e-9))
  state_unharm[[w$party]][hit] <- NA_real_
  state_unharm$other[hit] <- NA_real_
}
cat("Shares withheld (source figure impossible):", nrow(withheld), "\n")

# Write output
fwrite(state_unharm, "data/state_elections/final/state_unharm.csv")
write_rds(state_unharm, "data/state_elections/final/state_unharm.rds", compress = "gz")
cat("Written to data/state_elections/final/state_unharm.{csv,rds}\n")
