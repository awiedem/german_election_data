#### Bundestagswahlen at WAHLKREIS (constituency) level — Stage 0: raw grab ####
## Downloads the official Bundeswahlleiterin constituency-level result files
## (kerg / kerg2) for every Bundestagswahl 1949-2025, plus the 2025 reference
## tables (constituency names, party list) and the official 2021->2025
## constituency recomputation used to build the boundary crosswalk.
##
## Source: Die Bundeswahlleiterin, Wiesbaden. Open data under
## "Datenlizenz Deutschland – Namensnennung – Version 2.0".
## Files are stored VERBATIM under data/federal_elections/wahlkreis_level/raw/,
## mirroring the federal municipality_level / county_level raw convention and
## the state_elections_wahlkreis raw tree. Cleaning happens in later stages.
##
## Two file formats appear:
##   - kerg2  (flat/long, one row per Gebiet x Gruppe x Stimme): 2017, 2021, 2025
##   - kerg   (classic wide, multi-row header):                   1949-2025
## The parser stage prefers kerg2 where available and falls back to classic kerg.
## 1949-1998 come from one zip of all kerg files (see the end of this script).
##
## Output: data/federal_elections/wahlkreis_level/raw/BTW{49..25}/<file>.csv
##
## Run: Rscript code/federal_elections_wahlkreis/00_download_raw.R
## Authors: Hanno Hilbig (with Claude Code assistance), July 2026

#### Setup ####
if (!requireNamespace("here", quietly = TRUE)) install.packages("here")
library(here)
here::i_am("code/federal_elections_wahlkreis/00_download_raw.R")

raw_root <- here("data", "federal_elections", "wahlkreis_level", "raw")
dir.create(raw_root, recursive = TRUE, showWarnings = FALSE)

ROOT <- "https://www.bundeswahlleiterin.de"

## (election_folder, local_filename, absolute_url) ---------------------------
## URLs harvested from each election's official results page (DAM asset links
## for 2002-2021; the structured opendata directory for 2025).
files <- tibble::tribble(
  ~folder, ~name,                        ~url,
  # ---- 1980 and 1983 classic kerg (also in btw_kerg.zip below; read by
  # 01_federal_wkr_unharm.R and code/checks/check_federal_first_votes.R) ----
  "BTW80", "btw80_kerg.csv",             paste0(ROOT, "/dam/jcr/90f1ceae-e9b2-49f8-8146-e52a3e2fbbc7/btw80_kerg.csv"),
  "BTW83", "btw83_kerg.csv",             paste0(ROOT, "/dam/jcr/6834994d-65a0-416a-a36b-4a7f1ae5f6b7/btw83_kerg.csv"),
  # ---- classic kerg (wide) ----
  "BTW02", "btw02_kerg.csv",             paste0(ROOT, "/dam/jcr/ebcc973a-c60c-422a-a6e4-8c8626d13777/btw02_kerg.csv"),
  "BTW05", "btw05_kerg.csv",             paste0(ROOT, "/dam/jcr/01e65a67-6d5b-47ee-b8ec-0fd243493ebc/btw05_kerg.csv"),
  "BTW09", "btw09_kerg.csv",             paste0(ROOT, "/dam/jcr/0d80891b-aa0b-443b-9a45-007d28a9b817/btw09_kerg.csv"),
  "BTW13", "btw13_kerg.csv",             paste0(ROOT, "/dam/jcr/2ace94c3-15cb-476b-aa98-806b97209353/btw13_kerg.csv"),
  # ---- classic + kerg2 (flat) ----
  "BTW17", "btw17_kerg.csv",             paste0(ROOT, "/dam/jcr/72f186bb-aa56-47d3-b24c-6a46f5de22d0/btw17_kerg.csv"),
  "BTW17", "btw17_kerg2.csv",            paste0(ROOT, "/dam/jcr/0d1ea773-f3ca-40ea-b8ff-b031712707e1/btw17_kerg2.csv"),
  "BTW21", "w-btw21_kerg.csv",           paste0(ROOT, "/dam/jcr/73cb0955-d638-451c-8cda-44c3eb22d5a5/w-btw21_kerg.csv"),
  "BTW21", "w-btw21_kerg2.csv",          paste0(ROOT, "/dam/jcr/860495c9-83fb-4068-8a99-c1c985ffffd2/w-btw21_kerg2.csv"),
  "BTW25", "btw25_kerg.csv",             paste0(ROOT, "/bundestagswahlen/2025/ergebnisse/opendata/btw25/csv/kerg.csv"),
  "BTW25", "btw25_kerg2.csv",            paste0(ROOT, "/bundestagswahlen/2025/ergebnisse/opendata/btw25/csv/kerg2.csv"),
  # ---- 2025 reference tables + official 2021->2025 recomputation (crosswalk) ----
  "BTW25", "btw25_wahlkreisnamen_utf8.csv", paste0(ROOT, "/dam/jcr/17e066f6-a0af-42df-a5d2-365dc87769ab/btw25_wahlkreisnamen_utf8.csv"),
  "BTW25", "btw25_parteien.csv",         paste0(ROOT, "/dam/jcr/925d6e98-3616-465a-835a-cec1ea73abc2/btw25_parteien.csv"),
  "BTW25", "btwkr25_umrechnung_btw21.csv", paste0(ROOT, "/dam/jcr/201df610-802b-4121-9e6b-5d04504df5c8/btwkr25_umrechnung_btw21.csv"),
  "BTW25", "btw25_wkr_gemeinden_20241130_utf8.csv", paste0(ROOT, "/dam/jcr/aa868597-0e60-476c-bd2b-279c1e9a142a/btw25_wkr_gemeinden_20241130_utf8.csv")
)

#### Download ####
options(timeout = max(300, getOption("timeout")))

download_one <- function(folder, name, url) {
  dest_dir <- file.path(raw_root, folder)
  dir.create(dest_dir, showWarnings = FALSE)
  dest <- file.path(dest_dir, name)
  if (file.exists(dest) && file.info(dest)$size > 1024) {
    cat(sprintf("  skip  %-45s (exists, %d bytes)\n", file.path(folder, name), file.info(dest)$size))
    return(invisible(TRUE))
  }
  ok <- tryCatch({
    utils::download.file(url, dest, mode = "wb", quiet = TRUE)
    TRUE
  }, error = function(e) { cat("  FAIL ", name, ":", conditionMessage(e), "\n"); FALSE })
  sz <- if (file.exists(dest)) file.info(dest)$size else 0
  if (ok && sz > 1024) {
    cat(sprintf("  ok    %-45s (%d bytes)\n", file.path(folder, name), sz))
  } else {
    cat(sprintf("  ERROR %-45s (%d bytes — likely an error page)\n", file.path(folder, name), sz))
  }
  invisible(ok && sz > 1024)
}

cat("Downloading", nrow(files), "files to", raw_root, "\n")
res <- mapply(download_one, files$folder, files$name, files$url)
cat(sprintf("\nDone: %d/%d files present.\n", sum(res), nrow(files)))

#### 1949-1998: btw_kerg.zip ####
## The Bundeswahlleiterin publishes every classic kerg file in one zip
## ("Endgültige Ergebnisse nach Wahlkreisen aller Bundestagswahlen"). Only its
## 1949-1998 members are kept, byte-identical, as BTW{yy}/btw{yy}_kerg.csv; the
## zip is not stored (its 2002-2025 members duplicate the files above). SHA-256
## pins the zip version used (last modified 14 March 2025) and each of the 14
## members. Every run checks the stored files against their pins, so a changed,
## stale or Git LFS pointer file stops the script; missing files are taken from
## the zip, which must match its pin.
kerg_zip_url    <- paste0(ROOT, "/dam/jcr/ce2d2b6a-f211-4355-8eea-355c98cd4e47/btw_kerg.zip")
kerg_zip_sha256 <- "02e7077f9358c9ef408741ee5d17123a43c28ea766b26a7ab338c08fcaeb7512"
pre2002 <- c(1949, 1953, 1957, 1961, 1965, 1969, 1972, 1976, 1980, 1983, 1987, 1990, 1994, 1998)
pre2002_sha256 <- c(
  "c3890a58117dc22e8e868e85edb8cd095ff6d44456bfe61e5384a8c3618f1f03",
  "5dd1de70eabc232eea2a90a42acb79575b20bacbc2f1946bc1ed274ae044d64b",
  "88ee88c73f134663a00abd5d662cb164dee1635d3752b92fe065a07746f6feef",
  "07773295621b2b304282bc16780c35c8f54a8af138aa43c9938eb4ca08bdb856",
  "a6894bbc95b7458cafd34ff86b4680ea9aac1935a9caccff7a4c6e27be3a5f6f",
  "c276c465b4a85b36b2cf38bd877ce9ca4cfc3c50247d027d87500f0223168534",
  "0571772489dbfb0389215ea19985231e5dca268c9dc0d26824d9ee8daa4f08b2",
  "8e05c99177776c063f7777f5e84e84630d22e9ff1461eff2aec9a2d6b36916cc",
  "eec5ca29373c7257a3e257dbf79cd62beb25a38faad4dffed7dd9e6c8dc83699",
  "35a9abf8e6f98a6c153c4d00d0ce84c86243e59907f9df68d6f69e4ae4fe4da4",
  "20953b089a5509c586bf8d2d32970a24d8979742bfbd05126433cdd0f704ccac",
  "f12e7318c7ce0737994568327c72a13ef55f63eba0680a637bcf67a57ec38b9c",
  "1620e074193571225859192cf05425263c9fbf641ef798c796c37f439bc0b76e",
  "57db681fc93766c4ef748ad536ad582518a422a1f649e4f3dc9bdc4839130bd3")
pre2002_member <- sprintf("btw%d_kerg.csv", pre2002)
pre2002_dest   <- file.path(raw_root, sprintf("BTW%02d", pre2002 %% 100), sprintf("btw%02d_kerg.csv", pre2002 %% 100))

## Stops if a stored file differs from its pin; returns which files are stored.
check_pre2002 <- function() {
  have <- file.exists(pre2002_dest)
  sha <- rep(NA_character_, length(have))
  sha[have] <- unname(tools::sha256sum(pre2002_dest[have]))
  bad <- have & sha != pre2002_sha256
  if (any(bad)) stop("stored 1949-1998 kerg files differ from their SHA-256 pins ",
                     "(Git LFS pointers? run `git lfs pull`): ", paste(pre2002_dest[bad], collapse = ", "))
  have
}

extract_pre2002 <- function(zipfile) {
  if (unname(tools::sha256sum(zipfile)) != kerg_zip_sha256)
    stop("btw_kerg.zip has changed (SHA-256 differs): compare its 1949-1998 files with the stored ones first.")
  have <- check_pre2002()
  tmp <- tempfile("kerg_"); dir.create(tmp)
  utils::unzip(zipfile, files = pre2002_member, exdir = tmp, junkpaths = TRUE)
  src <- file.path(tmp, pre2002_member)
  if (!all(file.exists(src))) stop("btw_kerg.zip lacks ", paste(pre2002_member[!file.exists(src)], collapse = ", "))
  if (any(unname(tools::sha256sum(src)) != pre2002_sha256)) stop("btw_kerg.zip members differ from their SHA-256 pins.")
  for (i in which(!have)) {
    dest <- pre2002_dest[i]
    dir.create(dirname(dest), showWarnings = FALSE)
    file.copy(src[i], dest)
    cat(sprintf("  ok    %-45s (%d bytes)\n", file.path(basename(dirname(dest)), basename(dest)), file.info(dest)$size))
  }
  unlink(tmp, recursive = TRUE)
}

if (!all(check_pre2002())) {
  zf <- tempfile(fileext = ".zip")
  utils::download.file(kerg_zip_url, zf, mode = "wb", quiet = TRUE)
  extract_pre2002(zf)
  unlink(zf)
}
if (!all(check_pre2002())) stop("1949-1998 kerg files still missing.")
cat("  same  BTW49-BTW98 kerg files (14) match their SHA-256 pins\n")
