# Regression checks for the October 2026 state fixes (Hanno's notes of
# 2026-10-16/18): far-right parties hidden under unmapped labels or in `other`,
# far_right = 0 where the source cannot tell, and postal votes in
# Mecklenburg-Vorpommern and Sachsen-Anhalt.
# Run at the repository root after rebuilding state_unharm and state_harm_21/23/25:
# Rscript --vanilla code/checks/check_state_farright_postal.R [final-directory]
# Calibrated 2026-10-19: 31 of the 32 checks of sections 1-5 fail on the build
# before the patch ("no pooled postal row left" is a guard that passed before);
# 8 of the 9 checks of section 6 (the audit round) fail on the first patched
# build; the voters = valid + invalid check guards what that build fixed. The
# far_left NA and far-right classification checks (third round, same day) fail
# on the second-round build, and those of section 7 (Hanno's suggestions) on
# the third-round build. The fifth-round checks (Bremen 1991/1995 far_left; HLA,
# NL and Rheinland-Pfalz 1991's Deutsche Allianz in far_right) fail on the
# fourth-round build. Of the Sachsen-Anhalt 1990-2006 checks (section 8, pools
# by Landtagswahlkreis), all but the conservation guard fail on the fifth-round
# build; the Delitz am Berge / Schafstädt check (2026-10-20) fails on 09ab65f.
# Section 10 (Bayern 1946-1990, December 2026) fails on the build before the
# lists from GENESIS and the Landesamt, except its check that all twelve
# elections are present, and so do the far_right and far_left NA lists of
# section 3, which no longer name Bayern. Section 11 (Vincent's decisions of
# 2026-12-08: the DG, the Bayerischer Rechtsblock, the Deutscher Block, the
# Vaterlaendische Union and the WAV in far_right; the NPD share of Stadt Bremen
# 1967, withheld until the official count of 2026-12-09): ten of its eleven
# checks fail on the build before them; the eleventh (the five lists'
# state-years in state_unharm) guards the Bayern lists. The checks of section 12
# (Bremen's official counts 1947-1995, 2026-12-09) fail on 7d4c6d8, except the
# 1946 guard; those of section 13 (Bremerhaven 2007 after the Wahlpruefung)
# fail on ef792aa.
suppressMessages(library(data.table))
args <- commandArgs(trailingOnly = TRUE)
dir <- if (length(args)) args[[1]] else "data/state_elections/final"
u <- as.data.table(readRDS(file.path(dir, "state_unharm.rds")))
harm <- lapply(c(h21 = "state_harm_21", h23 = "state_harm_23", h25 = "state_harm_25"),
               function(nm) as.data.table(readRDS(file.path(dir, paste0(nm, ".rds")))))

failed <- character(0)
check <- function(name, ok) {
  ok <- isTRUE(ok)
  cat(sprintf("[%s] %s\n", if (ok) "PASS" else "FAIL", name))
  if (!ok) failed <<- c(failed, name)
}
share <- function(d, col) {
  if (!col %in% names(d) || all(is.na(d[[col]]))) return(NA_real_)
  100 * sum(d[[col]] * d$valid_votes, na.rm = TRUE) / sum(d$valid_votes, na.rm = TRUE)
}
near <- function(x, target, tol = 0.06) !is.na(x) && abs(x - target) <= tol

# 1. Bayern 1994-2013: REP and NPD ("Die Heimat (HEIMAT)") in rep/npd, not under
#    fallback labels. Official Gesamtstimmen shares, Landeswahlleiter.
check("BY: no fallback columns for REP/NPD/BP/Franken",
      !any(c("die_republikaner_rep", "die_heimat_heimat", "bayernpartei_bp",
             "partei_fuer_franken_die_franken") %in% names(u)))
by_rep <- c(`1994` = 3.9, `1998` = 3.6, `2003` = 2.2, `2008` = 1.4, `2013` = 1.0)
for (yr in names(by_rep))
  check(sprintf("BY %s: REP share %.1f %%", yr, by_rep[[yr]]),
        near(share(u[state == "09" & election_year == as.integer(yr)], "rep"), by_rep[[yr]]))
check("BY 2008: NPD 1.2 %", near(share(u[state == "09" & election_year == 2008], "npd"), 1.2))

# 2. Schleswig-Holstein 2000-2009 and Bremen 1999-2007: every list read, so
#    nothing is left in `other`; SSW and NPD/DVU at their official shares.
sh_npd <- c(`2000` = 1.0, `2005` = 1.9, `2009` = 0.9)
sh_ssw <- c(`2000` = 4.1, `2005` = 3.6, `2009` = 4.3)
for (yr in names(sh_npd)) {
  d <- u[state == "01" & election_year == as.integer(yr)]
  check(sprintf("SH %s: NPD %.1f %%, SSW %.1f %%, other 0", yr, sh_npd[[yr]], sh_ssw[[yr]]),
        near(share(d, "npd"), sh_npd[[yr]]) && near(share(d, "ssw"), sh_ssw[[yr]]) &&
          all(d$other == 0, na.rm = TRUE))
}
hb_dvu <- c(`1999` = 3.0, `2003` = 2.2, `2007` = 2.7)
for (yr in names(hb_dvu)) {
  d <- u[state == "04" & election_year == as.integer(yr)]
  check(sprintf("HB %s: DVU %.1f %%, other 0", yr, hb_dvu[[yr]]),
        near(share(d, "dvu"), hb_dvu[[yr]], 0.1) && all(d$other == 0, na.rm = TRUE))
}

# 3. far_right in the harmonized files: NA where the source names no far-right
#    party but books votes as `other`; 0 only where the source lists every party.
fr_na_expected <- c("03 1990", "03 1994", "04 2011",
                    # before 1990 (December 2026): the sources for these
                    # state-years name no far-right party but have `other` votes
                    "03 1974", "03 1978", "03 1982", "03 1986", "04 1955", "04 1963",
                    "04 1979", "04 1983", "05 1975", "05 1980", "05 1985")
fl_na_expected <- c("01 1996", "03 1990", "03 1994", "04 1991", "04 1995",
                    "04 2011", "04 2015", "04 2019",
                    "05 1990", "05 1995", "05 2000", "05 2005", "10 2022",
                    "12 1994", "12 1999",
                    # before 1990 (December 2026)
                    "03 1974", "03 1978", "03 1982", "03 1986", "04 1959", "04 1963",
                    "04 1983", "04 1987", "05 1975", "05 1980", "05 1985")
for (nm in names(harm)) {
  h <- harm[[nm]]
  all_na <- h[, .(all_na = all(is.na(far_right))), by = .(state, election_year)][all_na == TRUE]
  check(sprintf("%s: far_right NA exactly in %s", nm, paste(fr_na_expected, collapse = ", ")),
        setequal(paste(all_na$state, all_na$election_year), fr_na_expected))
  fl_na <- h[, .(all_na = all(is.na(far_left)) & all(is.na(far_left_w_linke))),
             by = .(state, election_year)][all_na == TRUE]
  check(sprintf("%s: far_left (and far_left_w_linke) NA exactly in the %d state-years without a named far-left party but with votes in other",
                nm, length(fl_na_expected)),
        setequal(paste(fl_na$state, fl_na$election_year), fl_na_expected))
  pos <- h[(state == "09" & election_year %in% c(1994, 1998, 2003, 2008, 2013)) |
             (state == "01" & election_year %in% c(2000, 2005, 2009)) |
             (state == "04" & election_year %in% c(1999, 2003, 2007)),
           .(m = mean(far_right, na.rm = TRUE)), by = .(state, election_year)]
  check(sprintf("%s: far_right > 0 in BY 1994-2013, SH 2000-2009, HB 1999-2007", nm),
        nrow(pos) == 11L && all(pos$m > 0))
  check(sprintf("%s: ST 2002 far_right = FDVP (0.84 %%)", nm),
        near(share(h[state == "15" & election_year == 2002], "far_right"), 0.84, 0.02))
  # Classification of 2026-10-19: pro NRW / pro Deutschland and the DLVH count,
  # the DSU does not.
  check(sprintf("%s: far_right counts pro NRW (NRW 2010 2.40 %%) and pro Deutschland (Berlin 2011 3.36 %%)", nm),
        near(share(h[state == "05" & election_year == 2010], "far_right"), 2.40, 0.02) &&
          near(share(h[state == "11" & election_year == 2011], "far_right"), 3.36, 0.02))
  check(sprintf("%s: far_right counts the DLVH (BW 1992 12.27 %%), not the DSU (Sachsen 1990 0.67 %%)", nm),
        near(share(h[state == "08" & election_year == 1992], "far_right"), 12.27, 0.02) &&
          near(share(h[state == "14" & election_year == 1990], "far_right"), 0.67, 0.02))
  # Fifth round (same day): Hamburg's HLA and NL and Rheinland-Pfalz 1991's
  # Deutsche Allianz (in deutsche_liga) count.
  check(sprintf("%s: far_right counts HLA and NL (Hamburg 1991 1.98 %%) and RP 1991's Deutsche Allianz (2.31 %%)", nm),
        near(share(h[state == "02" & election_year == 1991], "far_right"), 1.98, 0.02) &&
          near(share(h[state == "07" & election_year == 1991], "far_right"), 2.31, 0.02))
}
check("RP 1991: Deutsche Allianz in deutsche_liga (0.23 %), no RP row in da",
      near(share(u[state == "07" & election_year == 1991], "deutsche_liga"), 0.23, 0.01) &&
        (!"da" %in% names(u) || all(is.na(u[state == "07"]$da))))

# 4. Mecklenburg-Vorpommern: every pooled postal row distributed and flagged,
#    integer counts, voters = valid + invalid, statewide totals as published.
mv <- u[state == "13" & election_year >= 1994]
mv_tot <- mv[, .(valid = sum(valid_votes), voters = sum(number_voters),
                 flag = sum(flag_postal_allocated)), keyby = election_year]
mv_valid <- c(`1994` = 977867, `1998` = 1084611, `2002` = 970031, `2006` = 818061,
              `2011` = 681375, `2016` = 806419, `2021` = 913863, `2026` = 1015323)
check("MV 1994-2026: statewide valid votes as published (pools conserved)",
      identical(setNames(mv_tot$valid, mv_tot$election_year), mv_valid[as.character(mv_tot$election_year)]))
check("MV 1994-2026: flag_postal_allocated set in every election",
      all(mv_tot$flag > 600))
check("MV 1994-2026: integer counts", all(mv$valid_votes == round(mv$valid_votes)))
check("MV 1994-2026: number_voters = valid_votes + invalid_votes",
      all(mv$number_voters == mv$valid_votes + mv$invalid_votes))
# Elections of 20 September 2026, final results: LAIV-MV l_wahlkreise.csv (Land
# row) and Statistischer Bericht B VII 2-3 - 5j/26 of the AfS Berlin-Brandenburg.
check("MV and BE 2026: electorate, voters and valid votes as published; 724 MV Gemeinden, 42 of them without pooled votes",
      {
        a <- u[election_year == 2026 & state %in% c("11", "13"),
               .(n = .N, e = sum(eligible_voters), w = sum(number_voters), v = sum(valid_votes),
                 unflagged = sum(flag_postal_allocated == 0)), keyby = state]
        identical(as.numeric(unlist(a[state == "11", .(n, e, w, v)])), c(1, 2487318, 1846344, 1825672)) &&
          identical(as.numeric(unlist(a[state == "13", .(n, e, w, v, unflagged)])), c(724, 1312565, 1024118, 1015323, 42))
      })
check("MV: no pooled postal row left as a municipality",
      !any(u$state == "13" & u$eligible_voters %in% 0 & u$valid_votes > 0))
# 2016/2021 against the source's own statewide row (independent of the parse).
mv_file <- "data/state_elections/raw/Landtagswahlen/Mecklenburg-Vorpommern/Mecklenburg-Vorpommern_2021_2016_Landtagswahl.xlsx"
if (file.exists(mv_file)) {
  raw <- readxl::read_xlsx(mv_file, sheet = "3.12 Zweitst. n. Gemeinden",
                           col_names = FALSE, col_types = "text", skip = 10)
  # The name is printed on the first of a unit's rows only (2021 Anzahl).
  nm <- trimws(raw[[1]])
  for (i in seq_along(nm)[-1]) if (is.na(nm[i])) nm[i] <- nm[i - 1]
  land <- raw[nm %in% "Mecklenburg-Vorpommern" & raw[[3]] %in% "Anzahl", ]
  for (yr in c(2016L, 2021L)) {
    row <- land[land[[2]] == as.character(yr), ]
    check(sprintf("MV %d: voters and valid votes equal the source's Land row", yr),
          nrow(row) == 1L &&
            as.numeric(row[[5]]) == mv_tot[election_year == yr, voters] &&
            as.numeric(row[[7]]) == mv_tot[election_year == yr, valid])
  }
}

# 5. Sachsen-Anhalt 2011/2016: Brücken-Hackpfüffel keeps its postal district;
#    named pools reach only the Gemeinden they name.
bh <- u[ags == "15087101" & election_year == 2011]
check("ST 2011: Brücken-Hackpfüffel 480 voters, 468 valid (postal district 999)",
      nrow(bh) == 1L && bh$number_voters == 480 && bh$valid_votes == 468)
qlb <- u[ags == "15085235" & election_year %in% c(2011, 2016)]
check("ST 2011/2016: Quedlinburg gets no share of the Ballenstedt/Huy pools",
      nrow(qlb) == 2L && all(qlb$flag_postal_allocated == 0) &&
        identical(sort(qlb$number_voters), c(11813, 12272)))
st_voters <- c(`2011` = 1017502, `2016` = 1147498)   # sum of every row of the source
st_tot <- u[state == "15" & election_year %in% c(2011, 2016),
            .(voters = sum(number_voters)), keyby = election_year]
check("ST 2011/2016: statewide voters conserved",
      identical(setNames(st_tot$voters, st_tot$election_year), st_voters))

# 6. Audit round (2026-10-19). Wherever pooled votes were allocated by
#    allocate_pooled_counts(), a row's party votes add up to its valid votes and
#    its voters to valid + invalid (rounding each column separately broke both).
alloc <- u[flag_postal_allocated == 1 & (state %in% c("03", "13", "14", "15") |
             (state == "12" & election_year %in% c(2009, 2019)))]
meta <- c("election_year", "eligible_voters", "number_voters", "valid_votes",
          "invalid_votes", "turnout", "cdu_csu")
pcols <- setdiff(names(u)[vapply(u, is.numeric, logical(1))],
                 c(meta, grep("^flag", names(u), value = TRUE)))
psum <- rowSums(as.matrix(alloc[, ..pcols]), na.rm = TRUE)
check(sprintf("allocated rows (%d): party shares add up to 1", nrow(alloc)),
      all(abs(psum - 1) < 1e-6))
check("allocated rows: number_voters = valid_votes + invalid_votes",
      all(abs(alloc$number_voters - alloc$valid_votes - alloc$invalid_votes) < 1e-6))   # SN 2019/2024 are fractional
voters <- function(a, y) u[ags == a & election_year == y, number_voters]
# Sachsen-Anhalt: members weigh with their electorate in the pool's Wahlkreis.
check("ST 2011: Thale 8,656 voters (pool serves only OT Allrode), Jessen 6,707",
      identical(voters("15085330", 2011), 8656) && identical(voters("15091145", 2011), 6707))
check("ST 2016: Petersberg 5,730 / Landsberg 8,331 (OT Brachstedt in the Landsberg pools)",
      identical(voters("15088295", 2016), 5730) && identical(voters("15088195", 2016), 8331))
# Mecklenburg-Vorpommern 1994/1998: pools by Wahlkreis, across the Kreis line.
check("MV 1994/1998: Stralsund 38,400 / 38,582 voters (its WK-25 part votes in Nordvorpommern's pool)",
      identical(voters("13005000", 1994), 38400) && identical(voters("13005000", 1998), 38582))
check("MV 2002: Neukalen counts its own postal votes only (1,316 voters, not flagged)",
      identical(voters("13052055", 2002), 1316) &&
        u[ags == "13052055" & election_year == 2002, flag_postal_allocated] == 0)
check("MV 2011: 760 receivers (the source's Amt code, merged Gemeinden included)",
      u[state == "13" & election_year == 2011, sum(flag_postal_allocated)] == 760)
# Bremen: Wahlbereich total rows, which add up to the source's Land row.
hb_land <- u[state == "04" & election_year %in% c(1999, 2003, 2007),
             .(valid = sum(valid_votes), voters = sum(number_voters),
               cdu = sum(cdu * valid_votes) / sum(valid_votes)), keyby = election_year]
# 2007: the Landeswahlausschuss's final result of 10 July 2008 (Bremerhaven after
# the Wahlpruefung, section 13); the source's Land row has the May 2007 count
# (valid 276,022, voters 279,855).
check("HB 1999/2003/2007: Land valid votes 291,091 / 291,766 as in the source, 2007 275,816 (final result)",
      identical(hb_land$valid, c(291091, 291766, 275816)) &&
        identical(hb_land$voters, c(293794, 295391, 279650)))
check("HB 2003: CDU 29.76 % (Stadtteile no longer counted twice)",
      near(100 * hb_land[election_year == 2003, cdu], 29.76, 0.01))

# 7. Hanno's suggestions (2026-10-19): every allocation flagged and documented in
#    the metadata tables, receivers capped at their electorate.
meta_dir <- file.path(dirname(dirname(normalizePath(dir))), "state_elections", "metadata")
if (!dir.exists(meta_dir)) meta_dir <- "data/state_elections/metadata"
rf <- file.path(meta_dir, "state_postal_receivers.csv")
pf <- file.path(meta_dir, "state_postal_pools.csv")
lf <- file.path(meta_dir, "postal_allocation_rules.csv")
cf <- file.path(meta_dir, "state_party_columns.csv")
have <- all(file.exists(c(rf, pf, lf, cf)))
check("metadata: postal rules, pools, receivers and party-columns tables exist", have)
if (have) {
  rec <- fread(rf, colClasses = c(state = "character", ags = "character"))
  pls <- fread(pf, colClasses = c(state = "character"))
  rul <- fread(lf, colClasses = c(state = "character"))
  pcl <- fread(cf, colClasses = c(state = "character"))
  fl <- u[flag_postal_allocated == 1, .(state, election_year, ags)]
  check(sprintf("receivers table = the %d flagged rows", nrow(fl)),
        nrow(rec) == nrow(fl) && nrow(fsetdiff(fl, rec[, .(state, election_year, ags)])) == 0)
  per_pool <- rec[, .(ags = unlist(strsplit(postal_pool_ids, ";"))), by = .(state, election_year, a = ags)]
  check("every pool's receivers appear in the receivers table",
        all(pls$pool_id %in% per_pool$ags) && sum(pls$n_receivers) == nrow(per_pool))
  check("receivers' allocated voters add up to the pools' voters (state-year totals)",
        all(abs(merge(rec[, .(r = sum(postal_voters_allocated)), by = .(state, election_year)],
                      pls[, .(p = sum(pool_voters)), by = .(state, election_year)])[, r - p]) < 1e-6))
  check("SH 2017/2022 and BB 2004/2014/2024 allocations are flagged",
        all(u[(state == "01" & election_year %in% c(2017, 2022)) |
                (state == "12" & election_year %in% c(2004, 2014, 2024)),
              sum(flag_postal_allocated), by = .(state, election_year)]$V1 > 0))
  cap_rows <- merge(u[flag_postal_allocated == 1 & !state %in% "16" &
                        !(state == "14" & election_year %in% c(2019, 2024)),
                      .(state, election_year, ags, number_voters, eligible_voters)],
                    rec, by = c("state", "election_year", "ags"))
  check("no allocation pushes a receiver above its electorate (beyond a 2-vote rounding margin)",
        nrow(cap_rows[number_voters > eligible_voters + 2 &
                        number_voters - postal_voters_allocated <= eligible_voters]) == 0)
  check("rules table: one row per state-election, 4 in-person-only elections",
        nrow(rul) == nrow(unique(u[, .(state, election_year)])) &&
          sum(rul$postal_votes == "not in the data (in-person votes only)") == 4)
  check("party-columns table: ST 2002 names FDVP and Schill, not DVU; BY 1994 names REP",
        all(c("fdvp", "schill") %in% pcl[state == "15" & election_year == 2002, column]) &&
          !"dvu" %in% pcl[state == "15" & election_year == 2002, column] &&
          "rep" %in% pcl[state == "09" & election_year == 1994, column])
}
sh_file <- "data/state_elections/raw/Landtagswahlen/Schleswig-Holstein/Schleswig-Holstein_%d_Landtag.xlsx"
for (yr in c(2017L, 2022L)) {
  f <- sprintf(sh_file, yr)
  if (!file.exists(f)) next
  raw <- readxl::read_excel(f, sheet = 1, col_names = FALSE, .name_repair = "minimal")
  code_row <- vapply(seq_along(raw), function(j) as.character(raw[[j]][3]), character(1))
  b <- suppressWarnings(as.numeric(as.character(raw[[which(code_row == "B")[1]]][-(1:3)])))
  kz <- as.character(raw[[1]][-(1:3)])
  src <- sum(b[!is.na(kz) & grepl("^[0-9]{7,8}$", kz)], na.rm = TRUE)
  check(sprintf("SH %d: statewide voters equal the source's Wahlbezirk rows (%s)", yr, format(src, big.mark = ",")),
        u[state == "01" & election_year == yr, sum(number_voters)] == src)
}

# 8. Sachsen-Anhalt 1990-2006 (October 2026): pools stay in their
#    Landtagswahlkreis (before: Kreis-wide, the 1990/1994 Land pools state-wide);
#    2006 pools go to the Verwaltungsgemeinschaft they name, not to Gemeinden
#    that count their own postal votes. The per-Wahlkreis sums are checked
#    against the Wahlkreis file in section 21 of the Wahlkreis 99_audit.R.
st_old <- u[state == "15" & election_year <= 2006,
            .(voters = sum(number_voters)), keyby = election_year]
check("ST 1990-2006: statewide voters conserved (sum of every row of the source)",
      identical(setNames(st_old$voters, st_old$election_year),
                c(`1990` = 1455634, `1994` = 1182217, `1998` = 1535433,
                  `2002` = 1190831, `2006` = 923278)))
check("ST 1990/1994: Land pools stay in their Wahlkreis (Magdeburg 141,688 / 117,763, Halle 151,031 / 117,786 voters)",
      identical(voters("15303000", 1990), 141688) && identical(voters("15303000", 1994), 117763) &&
        identical(voters("15202000", 1990), 151031) && identical(voters("15202000", 1994), 117786))
check("ST 1990: Wahlkreis 2's one Stendal pool also serves its Osterburg part (Osterburg 4,429, Stendal 19,918)",
      identical(voters("15331590", 1990), 4429) && identical(voters("15340450", 1990), 19918))
st06_own <- c("15171026", "15260039")   # Jessen, Mansfeld: count their own postal votes
check("ST 2006: Gemeinden counting their own postal votes get no pool (Jessen 5,880, Mansfeld 3,241, unflagged); Halberstadt keeps its labelled pool (13,296)",
      identical(voters("15171026", 2006), 5880) && identical(voters("15260039", 2006), 3241) &&
        all(u[ags %in% st06_own & election_year == 2006, flag_postal_allocated] == 0) &&
        identical(voters("15357017", 2006), 13296))
st06_file <- "data/state_elections/raw/Landtagswahlen/Sachsen-Anhalt/Sachsen-Anhalt_2006_Landtagswahl.xlsx"
if (file.exists(st06_file)) {
  raw <- readxl::read_excel(st06_file, sheet = 1, col_names = FALSE, col_types = "text",
                            .name_repair = "minimal")[-(1:6), ]
  code <- trimws(raw[[3]])
  own <- unique(code[grepl("^15[0-9]{6}$", code) & raw[[7]] %in% "B"])   # 8-digit Briefwahl rows
  check(sprintf("ST 2006: of the %d Gemeinden with Briefwahl rows of their own, only Halberstadt receives a pool", length(own)),
        length(own) == 29L &&
          identical(u[state == "15" & election_year == 2006 & ags %in% own & flag_postal_allocated == 1, ags], "15357017"))
}
check("ST 2006: 1,020 receivers; a Gemeinde no pool names gets the pools' average rate (Groß Schwechten 190)",
      u[state == "15" & election_year == 2006, sum(flag_postal_allocated)] == 1020 &&
        identical(voters("15363044", 2006), 190))
check("ST 2006: Delitz am Berge and Schafstädt in the Bad Lauchstädt pool (350 / 746 voters; Bad Lauchstädt 1,919)",
      identical(voters("15261010", 2006), 350) && identical(voters("15261050", 2006), 746) &&
        identical(voters("15261004", 2006), 1919))

# 9. Hessen 1970-1978 (December 2026): the Landkreis "Briefwahl" rows and the
#    1978 row of the Stadt Lahn (06117000) were dropped; voters now equal the
#    sheet's Land row, and the harmonized files give the Stadt Lahn's votes to
#    its five successors, which all carry its party shares (up to rounding
#    the split counts to whole votes).
he <- u[state == "06" & election_year %in% c(1970, 1974, 1978),
        .(voters = sum(number_voters), flagged = sum(flag_postal_allocated)), keyby = election_year]
check("HE 1970/1974/1978: voters 3,171,227 / 3,264,209 / 3,450,090 (Land totals), pooled postal votes flagged",
      isTRUE(all.equal(he$voters, c(3171227, 3264209, 3450090))) && all(he$flagged > 0))
lahn <- u[ags == "06117000"]
lahn_succ <- c("06531005", "06531007", "06531018", "06532015", "06532023")
check("HE 1978: the Stadt Lahn kept as 06117000 (91,625 voters); its five successors carry its shares (to one vote) in every harmonized file",
      nrow(lahn) == 1L && lahn$election_year == 1978 && lahn$number_voters == 91625 &&
        all(vapply(harm, function(h) {
          x <- h[ags %in% lahn_succ & election_year == 1978]
          nrow(x) == 5L && all(abs(x$spd - lahn$spd) <= 1 / x$valid_votes) &&
            all(abs(x$cdu - lahn$cdu) <= 1 / x$valid_votes) &&
            abs(sum(x$number_voters) - 91625) <= 1
        }, logical(1))))

# 10. Bayern 1946-1990 (December 2026): every list per Gemeinde, from GENESIS
#     14311-005r (1946-1982) and the Landesamt file of 1986/1990; before, the
#     sources named only CSU, SPD, FW, GRÜNE and FDP and the rest sat in
#     `other`. Statewide Gesamtstimmen shares as published by the Landesamt.
by <- u[state == "09" & election_year <= 1990 & !is.na(valid_votes)]
by_years <- seq(1946L, 1990L, 4L)
check("BY 1946-1990: all twelve elections present",
      setequal(unique(by$election_year), by_years))
# GENESIS's lists miss its valid votes by 1-2 votes in 18 Gemeinde-years
# (pinned in 01b); the 9 shortfalls stay in `other`, with exactly these votes.
by_resid <- c("1950 09477128" = 1, "1950 09477135" = 1, "1950 09571174" = 2,
              "1950 09780117" = 1, "1954 09173147" = 2, "1954 09185163" = 1,
              "1954 09375190" = 1, "1954 09477129" = 1, "1970 09377157" = 1)
by_r <- by[other > 0]
by_r <- setNames(round(by_r$other * by_r$valid_votes, 6), paste(by_r$election_year, by_r$ags))
check("BY 1946-1990: other = 0 except the 9 pinned Gemeinde-years, with their exact shortfall",
      setequal(names(by_r), names(by_resid)) && all(by_r[names(by_resid)] == by_resid))
# Every party column with votes in Bayern 1946-1990; a new column here means a
# list fell through to a fallback name in 01b.
by_cols <- c("aud", "augsburger_buerger_union", "baeuerliche_notgemeinschaft",
             "bamberger_buerger_block_bbb", "bayerische_staatspartei_bsp",
             "bayerischer_rechtsblock", "bdd", "block_der_heimatvertriebenen", "bp",
             "bwk", "christliche_bayerische_volkspartei_c_b_v",
             "christliche_liga_die_partei_fuer_das_leben_liga", "csu",
             "deutscher_block", "dfu", "dg", "dg_bhe", "dkp", "dp", "drp", "eap", "efp",
             "familie", "fdp", "freiheitliche_volkspartei_fvp", "gb_bhe", "gdp",
             "gruene", "humanistische_partei_hp",
             "internationale_weltfriedens_partei_iwp", "kbw", "koenigspartei", "kpd",
             "niederbayerischer_bauernbund", "npd", "odp",
             "parteifreie_und_unabhaengige_waehlergemeinschaft",
             "parteifreie_waehlerschaft", "rep", "spd", "unabhangige",
             "vereinigung_entrechteter", "vu", "wahlblock_kriegsgeschaedigte", "wav")
by_meta <- c("election_year", "eligible_voters", "number_voters", "valid_votes",
             "invalid_votes", "turnout", "cdu_csu", "other")
by_have <- names(by)[vapply(by, function(x) is.numeric(x) && any(x > 0, na.rm = TRUE), logical(1))]
by_have <- setdiff(by_have[!grepl("^flag", by_have)], by_meta)
check("BY 1946-1990: party columns with votes = the 45 expected (no fallback names)",
      setequal(by_have, by_cols))
by_fix <- list(`1946` = c(wav = 7.4, kpd = 6.1), `1950` = c(bp = 17.9, dg_bhe = 12.3, wav = 2.8, kpd = 1.9),
               `1954` = c(bp = 13.2, gb_bhe = 10.2), `1958` = c(gb_bhe = 8.6, bp = 8.1, drp = 0.6),
               `1962` = c(gdp = 5.1, bp = 4.8, dfu = 0.9), `1966` = c(npd = 7.4, bp = 3.4),
               `1970` = c(npd = 2.9, dkp = 0.4), `1978` = c(aud = 1.8, npd = 0.6),
               `1982` = c(gruene = 4.6, odp = 0.4), `1986` = c(rep = 3.0), `1990` = c(rep = 4.9))
for (yr in names(by_fix)) {
  d <- by[election_year == as.integer(yr)]
  f <- by_fix[[yr]]
  check(sprintf("BY %s: %s", yr, paste(sprintf("%s %.1f %%", names(f), f), collapse = ", ")),
        all(vapply(names(f), function(p) near(share(d, p), f[[p]]), logical(1))))
}
# 11. Decisions of 2026-12-08. far_right before 1990 also counts the DG (BW
#     1952-1964, HE, NRW and BY 1958/1962), the Bayerischer Rechtsblock (1954),
#     the Deutscher Block (1950), the Vaterlaendische Union (1954, 1962) and the
#     WAV (1946, 1950). Every harmonized far_right is recomputed here from the
#     party shares of state_unharm; the joint DG/BHE lists stay out.
fr_all <- c("afd", "npd", "rep", "die_rechte", "dvu", "iii_weg", "fap", "ddd", "fdvp",
            "pro_deutschland", "deutsche_liga", "hla", "nl", "srp", "drp", "ndp_drp",
            "liste_d", "dg", "bayerischer_rechtsblock", "deutscher_block", "vu", "wav")
new_cols <- c("dg", "bayerischer_rechtsblock", "deutscher_block", "vu", "wav")
new_sy <- unique(rbindlist(lapply(intersect(new_cols, names(u)),
  function(p) u[get(p) > 0, .(state, election_year)])))
check("state_unharm: the five lists have votes in 13 state-years (BW 1952-1964, HE, NRW 1958/1962, BY 1946-1962)",
      all(new_cols %in% names(u)) && nrow(new_sy) == 13L)
new_sy <- new_sy[!(state == "05" & election_year < 1975)]   # NRW 1947-1970: not harmonized
fr_u <- u[new_sy, on = .(state, election_year)][, .(fr = 100 * sum(rowSums(as.matrix(.SD), na.rm = TRUE) * valid_votes,
  na.rm = TRUE) / sum(valid_votes, na.rm = TRUE)), by = .(state, election_year), .SDcols = intersect(fr_all, names(u))]
for (nm in names(harm)) {
  fr_h <- harm[[nm]][new_sy, on = .(state, election_year)][, .(fr_h = share(.SD, "far_right")), by = .(state, election_year)]
  m <- merge(fr_u, fr_h, by = c("state", "election_year"))
  check(sprintf("%s: far_right = all far-right lists incl. DG, Rechtsblock, Deutscher Block, VU and WAV in the 11 harmonized state-years with one of them", nm),
        nrow(m) == 11L && all(abs(m$fr - m$fr_h) <= 0.02))
  h <- harm[[nm]][state == "09" & election_year <= 1990,
                  .(fr = mean(far_right, na.rm = TRUE), fl = mean(far_left, na.rm = TRUE)),
                  keyby = election_year]
  check(sprintf("%s: BY far_right > 0 in all twelve elections 1946-1990, far_left > 0 in 1946-1954 (KPD)", nm),
        setequal(h$election_year, by_years) && all(h$fr > 0) &&
          all(h[election_year %in% c(1946, 1950, 1954), fl] > 0) &&
          !anyNA(h$fr) && !anyNA(h$fl))
  hb <- harm[[nm]][state == "04" & election_year == 1967]
  check(sprintf("%s: HB 1967: Stadt Bremen npd = far_right = official 30,227 / 333,701, other known; Bremerhaven far_right = NPD 7.9 %%", nm),
        nrow(hb) == 2L &&
          isTRUE(near(hb[ags == "04011000", npd], 30227 / 333701, 1e-6)) &&
          isTRUE(near(hb[ags == "04011000", far_right], 30227 / 333701, 1e-6)) &&
          isTRUE(hb[ags == "04011000", other] < 0.001) &&
          isTRUE(near(100 * hb[ags == "04012000", far_right], 7.9, 0.001)))
}
hb_u <- u[state == "04" & election_year == 1967]
check("HB 1967: state_unharm gives Stadt Bremen the official NPD count (30,227 / 333,701, not the source's 6.0 %) and a residual other < 0.1 %; Bremerhaven 7.9 %",
      nrow(hb_u) == 2L && isTRUE(near(hb_u[ags == "04011000", npd], 30227 / 333701, 1e-9)) &&
        isTRUE(hb_u[ags == "04011000", other] < 0.001) &&
        near(100 * hb_u[ags == "04012000", npd], 7.9, 0.001))
# 12. Bremen 1947-1995 (2026-12-09): eligible voters, voters, invalid and valid
#     ballots of Stadt Bremen and Bremerhaven are the Statistisches Landesamt
#     Bremen's (Statistische Mitteilungen 123, Tabelle 4), not electorate x
#     printed turnout; 1975 is dated 28 September. 1946 (not in that table)
#     keeps electorate x printed turnout and no ballot counts.
hb_off <- fread("data/state_elections/metadata/bremen_official_counts_1947_1995.csv",
                colClasses = list(character = "ags"))
hb_cnt <- c("eligible_voters", "number_voters", "invalid_votes", "valid_votes")
hb_match <- function(d) {
  m <- merge(d[state == "04" & election_year %in% 1947:1995,
               c("ags", "election_year", "election_date", hb_cnt), with = FALSE],
             hb_off, by = c("ags", "election_year"), suffixes = c("", "_off"))
  nrow(m) == 26L &&
    all(vapply(hb_cnt, function(v) all(m[[v]] == m[[paste0(v, "_off")]]), logical(1))) &&
    all(as.Date(m$election_date) == as.Date(m$election_date_off))
}
check("HB 1947-1995: state_unharm holds the office's counts in all 26 rows, turnout = voters / electorate, 1975 dated 28 September",
      nrow(hb_off) == 26L && hb_off[, all(number_voters == invalid_votes + valid_votes)] &&
        hb_match(u) &&
        u[state == "04" & election_year %in% 1947:1995, all(abs(turnout - number_voters / eligible_voters) < 1e-12)] &&
        identical(as.character(u[state == "04" & election_year == 1975, unique(election_date)]), "1975-09-28"))
check("HB 1946: Stadt Bremen only, electorate x printed turnout, no ballot counts",
      nrow(u[state == "04" & election_year == 1946]) == 1L &&
        u[state == "04" & election_year == 1946, is.na(valid_votes) && is.na(invalid_votes) && number_voters > 0])
for (nm in names(harm))
  check(sprintf("%s: HB 1947-1995 counts = the office's, so party votes are share x official valid ballots", nm),
        hb_match(harm[[nm]]))
# 13. Bremerhaven 2007 (2026-12-09): the final result after the Wahlpruefung
#     St 1/07 (Landeswahlausschuss, 10 July 2008: Wahlbezirk 132/02 repeated,
#     two recounted), not the May 2007 count of the source file. The figures
#     below are typed from the press release, independently of the pin table.
bhv07_fin <- c(spd = 15363, cdu = 11055, gruene = 5275, fdp = 3888, dvu = 2345,
               deutschland = 333, die_konservativen = 309, biw = 2336,
               die_weissen = 170, linke_pds = 3056)
bhv07 <- u[state == "04" & election_year == 2007]
check("HB 2007: Bremerhaven holds the final result after the Wahlpruefung (electorate 85,318, voters 44,835, valid 44,130, BIW 2,336 = 5.29 %); Stadt Bremen as in the source",
      sum(bhv07_fin) == 44130 && nrow(bhv07) == 2L &&
        bhv07[ags == "04012000", eligible_voters == 85318 && number_voters == 44835 &&
                invalid_votes == 705 && valid_votes == 44130] &&
        all(vapply(names(bhv07_fin), function(p)
          near(bhv07[ags == "04012000", get(p)], bhv07_fin[[p]] / 44130, 1e-12), logical(1))) &&
        bhv07[ags == "04011000", eligible_voters == 400785 && number_voters == 234815 &&
                valid_votes == 231686])
for (nm in names(harm)) {
  h <- harm[[nm]][state == "04" & election_year == 2007 & ags == "04012000"]
  check(sprintf("%s: HB 2007 Bremerhaven valid 44,130, BIW 2,336, DVU 2,345 (final result)", nm),
        nrow(h) == 1L && h$valid_votes == 44130 && near(h$biw, 2336 / 44130, 1e-6) &&
          near(h$dvu, 2345 / 44130, 1e-6))
}

if (length(failed)) {
  cat(length(failed), "check(s) failed.\n")
  quit(status = 1)
}
cat("All far-right and postal-allocation checks passed.\n")
