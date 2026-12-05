# Readers for the Bundeswahlleiterin's first-vote (Erststimmen) files, 1980-2025
# (GitHub issue #11). Each returns one row per source row with standard
# columns:
#   wkr (3-digit constituency), ags (8 digits; joint mail-in districts keep
#   their code, e.g. ending in 999), ba (Bezirksart: 0 ballot box, 5 mail-in,
#   others special), vg, bwbez (mail-in membership code, 2005-2025; "" before),
#   A, A1, A2, A3, B, B1 (NA where the file has none), ungültige, gültige,
#   and one numeric column per party or candidate group in source order.
# 1980-1998 come as municipality-level files (one row per constituency,
# municipality and Bezirksart), 2002-2025 as polling-district files. There is
# no first-vote file for 1987. 2021 and 2025 hold both ballots in one file;
# only the first-vote columns are kept.

federal_first_vote_files <- list(
  "1980" = list(file = "BTW80/BTW80_Erststimmen_Gemeinden.txt", enc = "Latin-1",
                keys = c(wkr = "Wkr", land = "Land", rb = "RB", kreis = "Kreis", gem = "Gemeinde", ba = "BA"),
                counts = c(A = "A", B = "B", ungültige = "ungültige", gültige = "gültige")),
  "1983" = list(file = "BTW83/BTW83_Erststimmen_Gemeinden.txt", enc = "Latin-1",
                keys = c(wkr = "Wkr", land = "Land", rb = "RB", kreis = "Kreis", gem = "Gemeinde", ba = "BA"),
                counts = c(A = "A", A2 = "A2", B = "B", ungültige = "ungültige", gültige = "gültige")),
  "1990" = list(file = "BTW90/BTW90_Erststimmen_Gemeinden.txt", enc = "Latin-1",
                keys = c(wkr = "Wkr", land = "Land", rb = "RB", kreis = "Kr", vggem = "VG&Gem", ba = "BA"),
                counts = c(A = "A", A1 = "A1", A2 = "A2", A3 = "A3", B = "B", B1 = "B1",
                           ungültige = "Ungültig", gültige = "Gültig")),
  "1994" = list(file = "BTW94/BTW94_Erststimmen_Gemeinden.txt", enc = "Latin-1",
                keys = c(wkr = "Wahlkreis", land = "Land", rb = "RB", kreis = "Kreis", vg = "VG", gem = "Gemeinde", ba = "Bezirksart"),
                counts = c(A = "A", A1 = "A1", A2 = "A2", A3 = "A3", B = "B", B1 = "B1",
                           ungültige = "ungültige", gültige = "gültige")),
  "1998" = list(file = "BTW98/BTW98_Erststimmen_Gemeinden.txt", enc = "Latin-1",
                keys = c(wkr = "Wkr", land = "Land", rb = "RB", kreis = "Kreis", vg = "VG", gem = "Gemeinde", ba = "BA"),
                counts = c(A = "A", A1 = "A1", A2 = "A2", A3 = "A3", B = "B", B1 = "B1",
                           ungültige = "ungültige", gültige = "gültige")),
  "2002" = list(file = "BTW02/BTW02_Erststimmen_Wahlbezirke.txt", enc = "Latin-1",
                keys = c(wkr = "WKR", land = "L", rb = "RB", kreis = "KR", vg = "VG", gem = "GEM", ba = "BZA"),
                counts = c(A = "A", A1 = "A1", A2 = "A2", A3 = "A3", B = "B", B1 = "B1",
                           ungültige = "ungültig", gültige = "gültig")),
  "2005" = list(file = "BTW05/BTW05_Erststimmen_Wahlbezirke.txt", enc = "Latin-1",
                keys = c(wkr = "Wkr", land = "Ld", rb = "RB", kreis = "Kr", vg = "VG", gem = "Gem", bwbez = "BWBez", ba = "BA"),
                counts = c(A = "A", A1 = "A1", A2 = "A2", A3 = "A3", B = "B", B1 = "B1",
                           ungültige = "Ungültige", gültige = "Gültige")),
  "2009" = list(file = "BTW09/BTW09_Erststimmen Wahlbezirke.txt", enc = "Latin-1", dec = ",",
                keys = c(wkr = "Wkr", land = "Land", rb = "RB", kreis = "Kreis", vg = "VG", gem = "Gemeinde", bwbez = "BW-Bez", ba = "BA"),
                counts = c(A = "A", A1 = "A1", A2 = "A2", A3 = "A3", B = "B", B1 = "B1",
                           ungültige = "Ungültige", gültige = "Gültige")),
  "2013" = list(file = "BTW13/BTW13_Erststimmen_Wahlbezirke.txt", enc = "Latin-1",
                keys = c(wkr = "Wkr", land = "Land", rb = "RB", kreis = "Kreis", vg = "VG", gem = "Gemeinde", bwbez = "BW-Bez", ba = "BA"),
                counts = c(A = "A", A1 = "A1", A2 = "A2", A3 = "A3", B = "B", B1 = "B1",
                           ungültige = "Ungültige", gültige = "Gültige")),
  "2017" = list(file = "BTW17/btw17_wbz_erststimmen.csv", enc = "Latin-1", skip = 4,
                keys = c(wkr = "Wahlkreis", land = "Land", rb = "Regierungsbezirk", kreis = "Kreis",
                         vg = "Verbandsgemeinde", gem = "Gemeinde", bwbez = "Kennziffer Briefwahlzugehörigkeit", ba = "Bezirksart"),
                counts = c(A = "Wahlberechtigte (A)", A1 = "Wahlberechtigte ohne Sperrvermerk (A1)",
                           A2 = "Wahlberechtigte mit Sperrvermerk (A2)", A3 = "Wahlberechtigte nach § 25 Abs. 2 BWO (A3)",
                           B = "Wähler (B)", B1 = "Wähler mit Wahlschein (B1)", ungültige = "Ungültige", gültige = "Gültige")),
  "2021" = list(file = "BTW21/btw21_wbz_ergebnisse.csv", enc = "UTF-8", ballot_row = TRUE,
                keys = c(wkr = "Wahlkreis", land = "Land", rb = "Regierungsbezirk", kreis = "Kreis",
                         vg = "Verbandsgemeinde", gem = "Gemeinde", bwbez = "Kennziffer Briefwahlzugehörigkeit", ba = "Bezirksart"),
                counts = c(A = "Wahlberechtigte (A)", A1 = "Wahlberechtigte ohne Sperrvermerk (A1)",
                           A2 = "Wahlberechtigte mit Sperrvermerk (A2)", A3 = "Wahlberechtigte nach § 25 Abs. 2 BWO (A3)",
                           B = "Wählende (B)", B1 = "Wählende mit Wahlschein (B1)", ungültige = "Ungültige", gültige = "Gültige")),
  "2025" = list(file = "BTW25/btw25_wbz_ergebnisse.csv", enc = "UTF-8", skip = 4, suffix = " - Erststimmen",
                keys = c(wkr = "Wahlkreis", land = "Land", rb = "Regierungsbezirk", kreis = "Kreis",
                         vg = "Verbandsgemeinde", gem = "Gemeinde", bwbez = "Kennziffer Briefwahlzugehörigkeit", ba = "Bezirksart"),
                counts = c(A = "Wahlberechtigte (A)", A1 = "Wahlberechtigte ohne Sperrvermerk (A1)",
                           A2 = "Wahlberechtigte mit Sperrvermerk (A2)", A3 = "Wahlberechtigte nach § 25 Abs 2 BWO (A3)",
                           B = "Wählende (B)", B1 = "Wählende mit Wahlschein (B1)",
                           ungültige = "Ungültige - Erststimmen", gültige = "Gültige - Erststimmen"))
)

federal_first_vote_read <- function(year, raw_dir = "data/federal_elections/municipality_level/raw") {
  cfg <- federal_first_vote_files[[as.character(year)]]
  if (is.null(cfg)) stop("No first-vote file for ", year)
  path <- file.path(raw_dir, cfg$file)
  skip <- if (is.null(cfg$skip)) 0 else cfg$skip

  if (isTRUE(cfg$ballot_row)) {
    # 2021: header line, then a line naming the ballot of each vote column
    lines <- readLines(path, n = 2, encoding = "UTF-8", warn = FALSE)
    lines[1] <- sub("^﻿", "", lines[1])
    hdr <- strsplit(lines[1], ";", fixed = TRUE)[[1]]
    ballot <- strsplit(lines[2], ";", fixed = TRUE)[[1]]
    ballot <- c(ballot, rep("", length(hdr) - length(ballot)))
    raw <- data.table::fread(path, skip = 2, header = FALSE, sep = ";", colClasses = "character",
                             encoding = "UTF-8", fill = TRUE)
    keep <- ballot %in% c("", "Erststimmen")
    raw <- raw[, which(keep), with = FALSE]
    data.table::setnames(raw, hdr[keep])
  } else {
    raw <- data.table::fread(path, skip = skip, header = TRUE, sep = ";", colClasses = "character",
                             encoding = cfg$enc, fill = TRUE)
    names(raw) <- sub("^﻿", "", names(raw))
  }
  # district names at the end of the 2017-2025 files
  raw[, (intersect(c("Ungekürzte Wahlbezirksbezeichnung", "Bezeichnung des Wahlbezirkes gemäß Anlage 30 zur BWO"),
                   names(raw))) := NULL]
  if (!is.null(cfg$suffix)) {
    # 2025: keep metadata and first-vote columns, drop the suffix
    vote_cols <- grep(" - (Erst|Zweit)stimmen$", names(raw), value = TRUE)
    raw[, (setdiff(vote_cols, grep(cfg$suffix, vote_cols, fixed = TRUE, value = TRUE))) := NULL]
    cfg$counts[c("ungültige", "gültige")] <- sub(cfg$suffix, "", cfg$counts[c("ungültige", "gültige")], fixed = TRUE)
    data.table::setnames(raw, sub(cfg$suffix, "", names(raw), fixed = TRUE))
  }
  missing <- setdiff(c(cfg$keys, cfg$counts), names(raw))
  if (length(missing)) stop(year, ": columns not found: ", paste(missing, collapse = ", "))

  # party columns: everything after the valid-vote column that holds numbers
  after <- names(raw)[seq(match(cfg$counts[["gültige"]], names(raw)) + 1, ncol(raw))]
  num <- function(x) {
    x <- trimws(x)
    if (!is.null(cfg$dec)) x <- sub(",", ".", x, fixed = TRUE)
    x[x == ""] <- NA
    as.numeric(x)
  }
  parties <- after[vapply(after, function(p) all(grepl("^\\s*-?[0-9.,]*\\s*$", raw[[p]])), logical(1))]
  odd <- setdiff(after, parties)
  odd <- odd[vapply(odd, function(p) any(nzchar(raw[[p]])), logical(1))]
  if (length(odd)) stop(year, ": non-numeric columns after the valid votes: ", paste(odd, collapse = ", "))

  k <- cfg$keys
  pad <- function(x, n) formatC(trimws(x), width = n, flag = "0")
  out <- data.table::data.table(
    wkr = pad(raw[[k[["wkr"]]]], 3),
    land = pad(raw[[k[["land"]]]], 2),
    rb = trimws(raw[[k[["rb"]]]]),
    kreis = pad(raw[[k[["kreis"]]]], 2),
    ba = as.integer(raw[[k[["ba"]]]])
  )
  if ("vggem" %in% names(k)) {
    # 1990: Verbandsgemeinde and Gemeinde in one column (VG digits, then 3 Gemeinde digits)
    vg <- trimws(raw[[k[["vggem"]]]])
    out[, gem := pad(substr(vg, nchar(vg) - 2, nchar(vg)), 3)]
    out[, vg := ifelse(nchar(vg) > 3, substr(vg, 1, nchar(vg) - 3), "0")]
  } else {
    out[, gem := pad(raw[[k[["gem"]]]], 3)]
    out[, vg := if ("vg" %in% names(k)) trimws(raw[[k[["vg"]]]]) else "0"]
  }
  out[, bwbez := if ("bwbez" %in% names(k)) trimws(raw[[k[["bwbez"]]]]) else ""]
  out[, ags := paste0(land, rb, kreis, gem)]
  for (v in c("A", "A1", "A2", "A3", "B", "B1")) {
    out[, (v) := if (v %in% names(cfg$counts)) num(raw[[cfg$counts[[v]]]]) else NA_real_]
  }
  out[, ungültige := num(raw[[cfg$counts[["ungültige"]]]])]
  out[, gültige := num(raw[[cfg$counts[["gültige"]]]])]
  for (p in parties) out[, (p) := num(raw[[p]])]
  # Latin-1 sources: mark every name as UTF-8 so later renames match
  parties_utf8 <- enc2utf8(parties)
  data.table::setnames(out, enc2utf8(names(out)))
  if (anyDuplicated(parties_utf8)) stop(year, ": duplicate party columns")
  data.table::setattr(out, "parties", parties_utf8)
  out[]
}
