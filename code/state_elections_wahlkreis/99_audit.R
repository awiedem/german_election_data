#### Stage-1 Wahlkreis dataset — comprehensive internal audit ####
## Deterministic integrity checks over raw -> intermediate -> final.
## Run: Rscript code/state_elections_wahlkreis/99_audit.R
rm(list = ls())
suppressMessages({library(here); library(data.table)})
here::i_am("code/state_elections_wahlkreis/99_audit.R")

INTER <- here("data","state_elections","processed","wahlkreis")
FIN   <- here("data","state_elections","final")
fail <- 0L; warn <- 0L
ok  <- function(m) cat(sprintf("  [PASS] %s\n", m))
bad <- function(m){ fail <<- fail+1L; cat(sprintf("  [FAIL] %s\n", m)) }
wn  <- function(m){ warn <<- warn+1L; cat(sprintf("  [WARN] %s\n", m)) }
sec <- function(m) cat(sprintf("\n=== %s ===\n", m))

sc <- c("01"="SH","02"="HH","03"="NI","04"="HB","05"="NW","06"="HE","07"="RP",
        "08"="BW","09"="BY","10"="SL","11"="BE","12"="BB","13"="MV","14"="SN","15"="ST","16"="TH")
city <- c("02","04")  # HH, HB multi-vote: valid_votes may exceed number_voters

long <- fread(file.path(FIN,"ltw_wkr_unharm_long.csv"), colClasses=list(character=c("wkr_nr","state")))
wide <- fread(file.path(FIN,"ltw_wkr_unharm.csv"),       colClasses=list(character=c("wkr_nr","state")))
meta <- c("flag_no_valid_votes","flag_naive_turnout_above_1","flag_wkr_boundaries_recomputed",
          "flag_wkr_changed_since_prev","state","election_year","election_date",
          "wkr_nr","wkr_name","stimme","eligible_voters","number_voters","valid_votes","invalid_votes",
          "turnout","other","cdu_csu")
pc <- setdiff(names(wide), meta)

sec("1. SCHEMA & TYPES")
need_long <- c("state","state_abbr","election_year","election_date","wkr_nr","wkr_name","stimme",
               "eligible_voters","number_voters","valid_votes","invalid_votes","turnout","party","votes","vote_share")
if(all(need_long %in% names(long))) ok("long has all expected columns") else bad(paste("long missing:",paste(setdiff(need_long,names(long)),collapse=",")))
if(is.character(long$wkr_nr) && is.character(wide$wkr_nr)) ok("wkr_nr is character (leading zeros preserved)") else bad("wkr_nr not character")
# One wkr_nr width per state, in every year (padded in 01_ltw_wkr_unharm.R), so a
# Wahlkreis number is spelled the same way in each election. Calibration: on the
# file published before September 2026 this fired on SH, NW, MV, SN and ST, which
# wrote "1" in some years and "01" / "001" in others.
wdt <- unique(wide[, .(state, w = nchar(wkr_nr))])[, .(widths = paste(sort(w), collapse = "/")), by = state]
mixed <- wdt[grepl("/", widths)]
if(nrow(mixed)==0) ok("wkr_nr has one width per state across all years") else
  bad(sprintf("%d states write wkr_nr at more than one width: %s", nrow(mixed),
              paste(sprintf("%s (%s)", sc[mixed$state], mixed$widths), collapse = ", ")))
# ...and that width is the pinned one: a state switching wholesale (BB "001" ->
# "01") would pass the check above but break every join users already have.
WKR_FMT <- c(SH="^[0-9]{2}$", HH="^[0-9]{2}$", NI="^[0-9]{3}$", HB="^[0-9]{2}$",
             NW="^[0-9]{3}$", HE="^[0-9]{2}$", RP="^[0-9]{3}$", BW="^[0-9]{2}$",
             BY="^[0-9]{3}$", SL="^[0-9]{3}$", BE="^[0-9]{2}-[0-9]{2}$", BB="^[0-9]{3}$",
             MV="^[0-9]{2}$", SN="^[0-9]{2}$", ST="^[0-9]{2}$", TH="^[0-9]{3}$")
fmt_bad <- wide[, .(n_bad = sum(!grepl(WKR_FMT[[sc[[state[1]]]]], wkr_nr))), by = state][n_bad > 0]
if(nrow(fmt_bad)==0) ok("wkr_nr matches the pinned per-state format (3 digits NI/NW/RP/BY/SL/BB/TH, BE BB-WW, else 2)") else {
  bad("wkr_nr differs from the pinned per-state format:"); print(fmt_bad[, .(state, abbr = sc[state], n_bad)])
}
if(!any(is.na(as.Date(wide$election_date)))) ok("all election_date parse as Date") else bad("some election_date unparseable")

sec("2. STATE CODES")
if(all(wide$state %in% names(sc))) ok("all state codes valid (01-16)") else bad("invalid state codes present")
if(uniqueN(wide$state)==16) ok("all 16 states present") else wn(sprintf("only %d states present",uniqueN(wide$state)))

sec("3. DUPLICATES")
dW <- nrow(wide)-nrow(unique(wide[,.(state,election_year,wkr_nr,stimme)]))
if(dW==0) ok("no duplicate (state,year,wkr_nr,stimme) in wide") else bad(sprintf("%d dup keys in wide",dW))
dL <- nrow(long)-nrow(unique(long[,.(state,election_year,wkr_nr,stimme,party)]))
if(dL==0) ok("no duplicate (state,year,wkr_nr,stimme,party) in long") else bad(sprintf("%d dup keys in long",dL))

sec("4. VOTE INTEGRITY (long: Sum party votes == valid_votes)")
ig <- long[!is.na(votes) & !is.na(valid_votes) & valid_votes>0,
           .(s=sum(votes), v=valid_votes[1]), by=.(state,election_year,wkr_nr,stimme)]
ig[, d:=abs(s-v)]
# One pinned exception: HE 2009 WK 44 (Offenbach Land I) - the OFFICIAL printed
# per-Wahlkreis table sums 11 Wahlkreisstimmen short of its own gueltige; the
# Land block carries the corrected figure. Kept as printed (see 00_he09_pdf_parse.py).
ig_known <- ig[state=="06" & election_year==2009 & wkr_nr=="44" & stimme=="erststimme" & d==11]
ig_bad   <- ig[d>1][!ig_known, on=.(state,election_year,wkr_nr,stimme)]
if(nrow(ig_bad)==0) ok(sprintf("all %d (wkr,stimme) groups reconcile (max |diff|=%g; the HE 2009 WK44 11-vote source defect is pinned)",nrow(ig),max(ig$d))) else { bad(sprintf("%d groups fail integrity (max diff %g)",nrow(ig_bad),max(ig_bad$d))); print(ig_bad) }

sec("5. SHARES (wide: Sum party shares == 1)")
ss <- rowSums(as.matrix(wide[,..pc]), na.rm=TRUE)
nbad <- sum(!(ss>0.995 & ss<1.005))
if(nbad==0) ok(sprintf("all %d wide rows sum to ~1 (range %.4f-%.4f)",nrow(wide),min(ss),max(ss))) else bad(sprintf("%d wide rows do not sum to ~1",nbad))

sec("6. SHARE RANGE & vote_share consistency")
if(all(long$vote_share>=-1e-9 & long$vote_share<=1+1e-9, na.rm=TRUE)) ok("all long vote_share in [0,1]") else bad("vote_share out of [0,1]")
vs <- long[!is.na(votes)&!is.na(valid_votes)&valid_votes>0]; vs[,calc:=votes/valid_votes]
if(max(abs(vs$vote_share-vs$calc),na.rm=TRUE)<1e-6) ok("long vote_share == votes/valid_votes") else bad("vote_share != votes/valid_votes")

sec("7. TURNOUT LOGIC")
if(sum(wide$turnout>1, na.rm=TRUE)==0) ok("no turnout > 1") else bad(sprintf("%d rows turnout>1",sum(wide$turnout>1,na.rm=TRUE)))
tt <- wide[!is.na(eligible_voters)&eligible_voters>0]; tt[,calc:=number_voters/eligible_voters]
if(max(abs(tt$turnout-tt$calc),na.rm=TRUE)<1e-6) ok("turnout == number_voters/eligible_voters") else bad("turnout mismatch")
cat(sprintf("    turnout range: %.3f - %.3f ; NA: %d\n", min(wide$turnout,na.rm=TRUE), max(wide$turnout,na.rm=TRUE), sum(is.na(wide$turnout))))

sec("8. VOTER HIERARCHY (number_voters <= eligible_voters)")
vh <- wide[!is.na(eligible_voters)&!is.na(number_voters) & number_voters>eligible_voters+1]
if(nrow(vh)==0) ok("number_voters <= eligible_voters everywhere") else bad(sprintf("%d rows number_voters>eligible",nrow(vh)))
# valid+invalid vs number_voters: meaningful for single-ballot (non-city, einzel/erst).
# NB: in two-vote states a voter may turn out but leave the Erststimme blank (not counted as
# valid OR invalid), so number_voters >= valid+invalid by a small margin (BY/BE, <0.2%). Only a
# LARGE gap (>1% of voters) indicates a real problem.
sb <- wide[!(state %in% city) & stimme!="zweitstimme" & !is.na(valid_votes)&!is.na(invalid_votes)&!is.na(number_voters) & number_voters>0]
sb[, pct:=abs(valid_votes+invalid_votes-number_voters)/number_voters]
fr <- sb[pct>0.01]
if(nrow(fr)==0) ok("valid+invalid ~ number_voters (single-ballot; small blank-Erststimme gaps only)") else { wn(sprintf("%d single-ballot rows where |valid+invalid - number_voters| > 1%% of voters (inspect):",nrow(fr))); print(fr[order(-pct)][1:min(10,nrow(fr)),.(state,election_year,wkr_nr,number_voters,valid_votes,invalid_votes,pct=round(pct,3))]) }

sec("9. NEGATIVE / MISSING")
if(sum(long$votes<0,na.rm=TRUE)==0) ok("no negative votes") else bad("negative votes present")
if(sum(wide$valid_votes<0,na.rm=TRUE)==0 && sum(wide$eligible_voters<0,na.rm=TRUE)==0) ok("no negative counts") else bad("negative counts")
nv <- sum(is.na(wide$valid_votes)|wide$valid_votes==0)
if(nv==0) ok("no NA/zero valid_votes") else wn(sprintf("%d rows NA/zero valid_votes",nv))

sec("10. einzelstimme / erst / zweit CONSISTENCY")
mix <- wide[,.(st=paste(sort(unique(stimme)),collapse=",")), by=.(state,election_year)][grepl("einzelstimme",st)&grepl("stimme,",st)]
if(nrow(mix)==0) ok("no state-year mixes einzelstimme with erst/zweit") else bad(sprintf("%d state-years mix einzelstimme & two-vote",nrow(mix)))
# einzelstimme is correct for single-vote systems: BW (<=2021), SL, and NW (<=2005, pre-2010 reform)
ez_ok <- c("08","10","05")
ezy <- unique(wide[stimme=="einzelstimme",.(state,election_year)])
bad_ez <- ezy[!(state %in% ez_ok) |
              (state=="05" & election_year>2005) | (state=="08" & election_year>2021)]
if(nrow(bad_ez)==0) ok("einzelstimme only in single-vote systems (BW<=2021, SL, NW<=2005)") else { wn("einzelstimme in unexpected state-years:"); print(bad_ez) }
# erststimme count == zweitstimme count per two-vote state-year? (should match unless source gap)
ew <- wide[stimme %in% c("erststimme","zweitstimme"), .N, by=.(state,election_year,stimme)]
ew <- dcast(ew, state+election_year~stimme, value.var="N")
asym <- ew[!is.na(erststimme)&!is.na(zweitstimme)&erststimme!=zweitstimme]
if(nrow(asym)==0) ok("erst & zweit Wahlkreis counts match per two-vote state-year") else { wn(sprintf("%d state-years with erst != zweit WK count (expected for known source gaps):",nrow(asym))); print(asym) }

sec("11. cdu_csu CONSISTENCY")
chk <- copy(wide); chk[, c_:=ifelse(is.na(get("cdu")),0,get("cdu")) + ifelse(is.na(get("csu")),0,get("csu"))]
chk[, c_:=ifelse(c_==0,NA,c_)]
m <- chk[!is.na(cdu_csu)&!is.na(c_) & abs(cdu_csu-c_)>1e-6]
if(nrow(m)==0) ok("cdu_csu == cdu+csu") else bad(sprintf("%d rows cdu_csu != cdu+csu",nrow(m)))
by_cdu <- wide[state=="09" & !is.na(cdu)]
if(nrow(by_cdu)==0) ok("Bayern uses csu (no cdu)") else wn("Bayern has cdu rows (unexpected)")

sec("12. PARTY COLUMN SANITY")
allna <- pc[sapply(pc, function(p) all(is.na(wide[[p]])))]
if(length(allna)==0) ok("no all-NA party columns") else bad(paste("all-NA party cols:",paste(allna,collapse=",")))
# suspicious near-duplicate normalized names (possible residual splits)
susp <- c("grune","gruene","linke","linke_pds","die_linke","cdu","c_d_u","spd","s_p_d","fdp","f_d_p","npd","n_p_d","rep","r_e_p","gal","fw","fwg","freie_wahler","die_republikaner","bue90_gruene")
present <- intersect(susp, pc)
splits <- list(green=intersect(c("grune","gal","bue90_gruene"),pc), linke=intersect(c("linke","die_linke"),pc),
               cdu=intersect(c("c_d_u"),pc), spd=intersect(c("s_p_d"),pc), fdp=intersect(c("f_d_p"),pc),
               rep=intersect(c("r_e_p","die_republikaner"),pc), npd=intersect(c("n_p_d"),pc))
splits <- splits[sapply(splits,length)>0]
if(length(splits)==0) ok("no residual major-party split columns") else { wn("possible residual splits (verify):"); print(splits) }
cat(sprintf("    total party columns: %d\n", length(pc)))

sec("13. COVERAGE (Wahlkreis count per state-year)")
cov <- unique(wide[,.(state,election_year,wkr_nr)])[,.(nwkr=uniqueN(wkr_nr)), by=.(state,election_year)]
cov[, ab:=sc[state]]
print(cov[order(ab,election_year)], nrow=200)

sec("14. ELECTION DATE PLAUSIBILITY")
dd <- wide[,.(nd=uniqueN(election_date), yr=election_year[1], dt=as.Date(election_date[1])), by=.(state,election_year)]
if(all(dd$nd==1)) ok("one distinct election_date per state-year") else bad("multiple dates within a state-year")
mism <- dd[!is.na(dt) & format(dt,"%Y")!=as.character(yr)]
if(nrow(mism)==0) ok("election_date year matches election_year") else bad(sprintf("%d state-years: date year != election_year",nrow(mism)))

sec("15. LONG <-> WIDE CONSISTENCY")
kl <- unique(long[,.(state,election_year,wkr_nr,stimme)]); kw <- unique(wide[,.(state,election_year,wkr_nr,stimme)])
if(nrow(fsetdiff(kl,kw))==0 && nrow(fsetdiff(kw,kl))==0) ok("same (state,year,wkr,stimme) keys in long & wide") else bad("key set differs between long & wide")

sec("16. RAW INTERMEDIATE -> presence")
nfiles <- length(list.files(INTER, pattern="_ltw_wkr_long.csv$"))
if(nfiles==16) ok("16 per-state intermediates present") else wn(sprintf("%d intermediates (expected 16)",nfiles))

sec("17. WAHLKREIS NAMES (no placeholders, unique within a state-year)")
# Calibration: before the June/August-2026 fix this fired on 704 Brandenburg rows
# ("Landtagswahlkreis 01" ...) and 360 Mecklenburg-Vorpommern rows (NA, 1994-2011).
ph <- wide[is.na(wkr_name) | !nzchar(trimws(wkr_name)) |
             grepl("^(Landtags)?[Ww]ahlkreis ?[0-9]+$", trimws(wkr_name))]
if(nrow(ph)==0) ok("no NA / placeholder wkr_name") else {
  bad(sprintf("%d rows have a placeholder or missing wkr_name",nrow(ph)))
  print(unique(ph[,.(state,election_year)]))
}
nm <- wide[, .(n_wkr=uniqueN(wkr_nr), n_names=uniqueN(wkr_name)), by=.(state,election_year)]
if(nrow(nm[n_wkr!=n_names])==0) ok("wkr_name is one-to-one with wkr_nr in every state-year") else {
  bad("Wahlkreis names are not unique within some state-year"); print(nm[n_wkr!=n_names])
}
# per-year name tables must still exist and agree with what was published
for(f in c("BB_wkr_names.csv","MV_wkr_names.csv")){
  pth <- file.path(INTER,"wkr_names",f)
  if(!file.exists(pth)){ bad(paste("missing name table",f)); next }
  nt <- fread(pth, colClasses=list(character=c("wkr_nr","wkr_name")))
  st <- if(startsWith(f,"BB")) "12" else "13"
  jn <- merge(wide[state==st, .(election_year, wkr_int=as.integer(wkr_nr), published=wkr_name)],
              nt[, .(election_year=as.integer(election_year), wkr_int=as.integer(wkr_nr), src=wkr_name)],
              by=c("election_year","wkr_int"))
  mism <- jn[published!=src]
  if(nrow(mism)==0) ok(sprintf("%s: every published name matches the extracted table (%d rows)",f,nrow(jn)))
  else { bad(sprintf("%s: %d published names differ from the name table",f,nrow(mism))); print(head(mism,5)) }
}

sec("18. BRANDENBURG / MV NAME FIXTURES (per-year, not inherited)")
bbf <- list(list(1990,"011","Oranienburg I"), list(1994,"011","Havelland I"),
            list(1999,"011","Havelland I"),   list(2004,"011","Uckermark I"),
            list(2024,"011","Uckermark I"),   list(1990,"001","Perleberg I"),
            list(2014,"001","Prignitz I"),    list(1999,"034","Frankfurt (Oder) I"))
for(f in bbf){
  got <- unique(wide[state=="12" & election_year==f[[1]] & wkr_nr==f[[3-1]]]$wkr_name)
  if(identical(got,f[[3]])) ok(sprintf("BB %d WK %s = '%s'",f[[1]],f[[2]],f[[3]]))
  else bad(sprintf("BB %d WK %s = %s (expected '%s')",f[[1]],f[[2]],paste(got,collapse="/"),f[[3]]))
}
# BB renumbered twice: the same WK number must NOT carry the same name throughout
bb11 <- unique(wide[state=="12" & wkr_nr=="011", .(election_year, wkr_name)])
if(uniqueN(bb11$wkr_name)>=3){ ok(sprintf("BB WK 11 changes name across the renumberings (%d distinct)",uniqueN(bb11$wkr_name)))
} else bad("BB WK 11 has too few distinct names - a per-year table may have been copied")
mvf <- list(list(1994,"01","Greifswald"), list(1998,"21","Mecklenburg-Strelitz I/Müritz II"),
            list(2002,"21","Mecklenburg-Strelitz I/Müritz II"), list(2006,"21","Mecklenburg-Strelitz I"),
            list(2011,"36","Uecker-Randow II"))
for(f in mvf){
  mvw <- wide[state=="13" & election_year==f[[1]]]
  got <- unique(mvw[wkr_nr==f[[2]]]$wkr_name)
  if(identical(got,f[[3]])) ok(sprintf("MV %d WK %s = '%s'",f[[1]],f[[2]],f[[3]]))
  else bad(sprintf("MV %d WK %s = %s (expected '%s')",f[[1]],f[[2]],paste(got,collapse="/"),f[[3]]))
}

sec("19. HESSEN 2009/2013/2018 (constituency series added August 2026)")
he_years <- sort(unique(wide[state=="06"]$election_year))
if(identical(he_years,c(2009L,2013L,2018L,2023L))){ ok("HE covers 2009, 2013, 2018, 2023")
} else bad(paste("HE years:",paste(he_years,collapse=",")))
hec <- wide[state=="06", .N, by=.(election_year,stimme)]
if(all(hec$N==55) && nrow(hec)==8){ ok("HE: 55 Wahlkreise x 2 Stimmen in each of the 4 years")
} else { bad("HE Wahlkreis/stimme counts are off"); print(hec) }
# statewide fixtures straight out of Table 1 of B VII 2-4 - 5j/18 (which is also
# the official published result: 2018 Landesstimmen CDU 27.0, GRUENE 19.8,
# SPD 19.8, AfD 13.1, FDP 7.5, LINKE 6.3 per cent).  Summing the 55 Wahlkreise
# must reproduce them exactly; a column mix-up in the PDF parse cannot survive this.
he_fix <- data.table(
  year   = c(rep(2018L,7), rep(2018L,7), rep(2013L,7), rep(2013L,7)),
  stimme = c(rep("erststimme",7), rep("zweitstimme",7), rep("erststimme",7), rep("zweitstimme",7)),
  party  = rep(c("cdu","spd","gruene","linke_pds","fdp","afd","die_partei"),4),
  votes  = c(843068,670637,517904,164535,205384,362210,12007,
             776910,570446,570512,181332,215946,378692,18334,
             1329746,1092125,289830,160531,93098,42721,1786,
             1199633,961896,348661,161488,157451,126906,15109))
hel <- long[state=="06", .(v=sum(votes,na.rm=TRUE)), by=.(election_year,stimme,party)]
he_cmp <- merge(he_fix, hel, by.x=c("year","stimme","party"),
                by.y=c("election_year","stimme","party"), all.x=TRUE)
he_cmp[is.na(v), v := -1]
if(nrow(he_cmp[votes!=v])==0){ ok(sprintf("HE: all %d statewide party fixtures reproduced exactly",nrow(he_cmp)))
} else { bad("HE statewide party totals differ from the official report"); print(he_cmp[votes!=v]) }
he_tot <- long[state=="06" & party=="cdu", .(elig=sum(eligible_voters), vot=sum(number_voters),
                                             val=sum(valid_votes)), by=.(election_year,stimme)]
he_exp <- data.table(election_year=c(2018L,2018L,2013L,2013L),
                     stimme=c("erststimme","zweitstimme","erststimme","zweitstimme"),
                     elig=c(4372788,4372788,4392213,4392213),
                     vot=c(2942846,2942846,3216206,3216206),
                     val=c(2873070,2881261,3112596,3130781))
he_j <- merge(he_tot, he_exp, by=c("election_year","stimme"), suffixes=c("",".exp"))
if(nrow(he_j[elig!=elig.exp | vot!=vot.exp | val!=val.exp])==0){
  ok("HE: Wahlberechtigte / Waehler / gueltige Stimmen match the report statewide")
} else { bad("HE turnout aggregates differ"); print(he_j) }

# Direktmandate: an INDEPENDENT structural check, taken from the report's prose
# ("in 40 der 55 hessischen Wahlkreise ... CDU. Die SPD war in 10 Wahlkreisen
# erfolgreich und die GRUENEN in 5"), not from the tables that were parsed.
hew <- long[state=="06" & stimme=="erststimme" & election_year==2018 & !is.na(votes)]
hew <- hew[hew[, .I[which.max(votes)], by=wkr_nr]$V1][, .N, by=party]
dm <- setNames(hew$N, hew$party)
exp_dm <- c(cdu=40L, spd=10L, gruene=5L)
if(identical(sort(names(dm)), sort(names(exp_dm))) &&
   all(dm[names(exp_dm)] == exp_dm)){
  ok("HE 2018: Direktmandate CDU 40 / SPD 10 / GRUENE 5, as the report's text states")
} else { bad("HE 2018 Direktmandat counts differ from the report"); print(dm) }
# 2013 is on 2018 boundaries, so the direct wins are NOT the 41 CDU / 14 SPD
# actually returned in 2013: exactly one constituency changes hands under the
# re-cut. Pinned so the boundary effect stays visible rather than being "fixed".
hew13 <- long[state=="06" & stimme=="erststimme" & election_year==2013 & !is.na(votes)]
hew13 <- hew13[hew13[, .I[which.max(votes)], by=wkr_nr]$V1][, .N, by=party]
d13 <- setNames(hew13$N, hew13$party)
if(isTRUE(d13[["cdu"]]==42L) && isTRUE(d13[["spd"]]==13L) && sum(d13)==55L){
  ok("HE 2013 on 2018 boundaries: CDU 42 / SPD 13 (2013 actually returned 41/14 - the one-seat difference IS the boundary re-cut)")
} else { bad("HE 2013 Direktmandat counts moved"); print(d13) }

sec("20. flag_wkr_boundaries_recomputed")
fl <- wide$flag_wkr_boundaries_recomputed
if(!is.null(fl) && all(fl %in% c(0L,1L))){ ok("flag present and strictly 0/1")
} else bad("flag_wkr_boundaries_recomputed missing or not 0/1")
fr <- unique(wide[flag_wkr_boundaries_recomputed==1, .(state,election_year)])
fr_expect <- data.table(state=c("06","08"), election_year=c(2013L,2001L))
if(nrow(fr)==2 && nrow(fsetdiff(fr, fr_expect))==0){
  ok("only Hessen 2013 and BaWue 2001 are back-cast onto a later Wahlkreiseinteilung")
} else { bad("unexpected state-years flagged as recomputed"); print(fr) }
# Frankfurt am Main I / IV keep their own 2013 boundaries in B VII 2-4, so they
# are deliberately NOT flagged; everything else in HE 2013 is.
f34 <- wide[state=="06" & election_year==2013 & wkr_nr %in% c("34","37")]
f_other <- wide[state=="06" & election_year==2013 & !(wkr_nr %in% c("34","37"))]
if(all(f34$flag_wkr_boundaries_recomputed==0) && nrow(f34)==4 &&
   all(f_other$flag_wkr_boundaries_recomputed==1) && nrow(f_other)==106){
  ok("HE 2013: 106 rows recomputed, the 4 Frankfurt WK34/WK37 rows on their own boundaries")
} else bad(sprintf("HE 2013 flag pattern wrong (WK34/37 rows=%d flagged=%d; others=%d flagged=%d)",
                 nrow(f34), sum(f34$flag_wkr_boundaries_recomputed),
                 nrow(f_other), sum(f_other$flag_wkr_boundaries_recomputed)))
# BW 2001 (from the 2006 report's comparison columns): the source stars exactly
# 11 of 70 Wahlkreise as recomputed onto the 2006 Wahlkreiseinteilung.
BW01_STARRED <- c("05","06","08","10","11","13","14","18","20","66","68")
b01 <- wide[state=="08" & election_year==2001]
if(nrow(b01)==70 &&
   identical(sort(b01[flag_wkr_boundaries_recomputed==1, wkr_nr]), BW01_STARRED)){
  ok("BW 2001: exactly the 11 source-starred Wahlkreise are flagged (59 on own boundaries)")
} else bad(sprintf("BW 2001 flag pattern wrong (rows=%d flagged=%d)",
                   nrow(b01), sum(b01$flag_wkr_boundaries_recomputed)))
if(sum(wide[!(state %in% c("06","08"))]$flag_wkr_boundaries_recomputed)==0){
  ok("no row outside HE/BW is flagged")
} else bad("a row outside HE/BW is flagged as recomputed")

sec("21. CROSS-PIPELINE: Wahlkreis vs GEMEINDE-level state elections")
# The strongest check available: state_unharm is built from entirely different
# source files by a different pipeline (code/state_elections/) and stores
# LANDESSTIMMEN, so summing both to the state total must agree to the vote.
# This is what independently confirms the Hessen 2013/2018 PDF parse.
#
# This comparison is what found the pooled-Briefwahl defect in the Gemeinde-level
# pipeline in August 2026 (ST 1990-2016, SN 1990/1994/1999, NI 2008-2022, BB 2009,
# BB 2019 - see docs/state_pipeline_audit.md). Those are fixed; the checks below
# pin the fix and enumerate what legitimately still differs:
#   Bayern      ratio ~0.50 - the Gemeinde-level files hold GESAMTSTIMMEN (Erst +
#               Zweit, the official Bavarian measure); the Stimmkreis files keep
#               the ballots apart. A measure difference, not a defect.
#   RP          1979-2016 has NO municipality-level turnout in the source (NA,
#               which sums to 0 here); every party matches exactly.
#   BB 90/94/99 OCR-derived scans whose Briefwahl misallocation cannot be repaired
#               from the current source.
#   SN 1994     the CONSTITUENCY side is the incomplete one (49 of 60 Wahlkreise).
mp <- file.path(FIN, "state_unharm.rds")
if (!file.exists(mp)) {
  wn("state_unharm.rds not found - cross-pipeline check skipped")
} else {
  mun <- as.data.table(readRDS(mp))
  pz <- intersect(c("cdu","spd","gruene","afd","fdp","linke_pds","npd","freie_wahler"),
                  intersect(names(mun), pc))
  roll <- function(d) d[, c(list(elig = sum(eligible_voters, na.rm = TRUE),
                                 vot  = sum(number_voters,  na.rm = TRUE),
                                 val  = sum(valid_votes,    na.rm = TRUE)),
                            lapply(.SD, function(x) round(sum(x * valid_votes, na.rm = TRUE)))),
                        by = .(state, election_year), .SDcols = pz]
  aw <- roll(wide[stimme == "zweitstimme"]); am <- roll(mun)
  cmpx <- merge(aw, am, by = c("state","election_year"), suffixes = c(".w",".m"))

  # (a) HARD: Hessen must be exact on every quantity in every year.
  # One pinned exception: HE 2009's printed WK 1 Landesstimmen "Waehler" is 40
  # above its own gueltige+ungueltige (source typo, kept as printed - see
  # 00_he09_pdf_parse.py), so the Wahlkreis side's vot is exactly +40 there.
  qty <- c("elig","vot","val", pz)
  he <- cmpx[state == "06"]
  he_bad <- unlist(lapply(qty, function(q) {
    d <- he[[paste0(q,".w")]] - he[[paste0(q,".m")]]
    if (q == "vot") d[he$election_year == 2009L] <- d[he$election_year == 2009L] - 40
    if (any(abs(d) > 0.5)) sprintf("%s: %s", q, paste(round(d), collapse=",")) else NULL
  }))
  if (nrow(he) == 4 && length(he_bad) == 0) {
    ok("HESSEN 2009/2013/2018/2023: every quantity and party reproduces the Gemeinde-level pipeline EXACTLY (2009 vot +40 = the pinned WK1 source typo)")
  } else { bad("Hessen differs from the Gemeinde-level pipeline"); print(he_bad) }

  # (b) BROAD: party votes, only where both pipelines actually report the party
  rows <- list()
  for (q in pz) {
    a <- cmpx[[paste0(q,".w")]]; b <- cmpx[[paste0(q,".m")]]
    keep <- a > 0 & b > 0
    rows[[q]] <- data.table(state = cmpx$state[keep], election_year = cmpx$election_year[keep],
                            party = q, rel = abs(a[keep]-b[keep]) / b[keep],
                            ratio = a[keep] / b[keep])
  }
  pr <- rbindlist(rows)
  off <- pr[rel > 0.005]
  if (nrow(off) == 0) {
    ok(sprintf("all %d state-year x party comparisons agree within 0.5%% across the two pipelines",
               nrow(pr)))
  } else {
    wn(sprintf("%d of %d state-year x party comparisons differ by >0.5%% between the two pipelines - expected, see the note above (BY Gesamtstimmen, BB/ST/NI Briefwahl):",
               nrow(off), nrow(pr)))
    print(off[, .(comparisons = .N, median_wkr_over_gemeinde = round(median(ratio), 3)),
              by = state][order(state)])
  }
  # (c) REGRESSION GUARD on the August-2026 pooled-Briefwahl fix. Until postal
  #     rows booked above municipality level were distributed instead of dropped,
  #     each of these state-years was short by `was_short` voters. The expected
  #     totals below were each verified against the SOURCE's own statewide row
  #     (and, where the constituency file covers the year, against that too), so
  #     they are official figures, not merely the current output. Calibrated:
  #     every row fires on the pre-fix file.
  ## NB: the column is `sy`, not `key` -- data.table() treats a `key=` argument
  ## as the table's key, not as a column.
  fixed_years <- data.table(
    sy = c("03_2008","03_2013","03_2017","03_2022","12_2009","12_2019",
            "14_1990","14_1994","14_1999","15_1990","15_1994","15_1998",
            "15_2002","15_2006","15_2011","15_2016"),
    expected = c(3477604, 3621817, 3850064, 3657390, 1425073, 1280895,
                 2699703, 2093817, 2196285, 1455625, 1182220, 1535441,
                 1190839, 923277, 1016229, 1147497),
    was_short = c(56737, 71116, 127956, 167833, 178942, 35999,
                  134865, 24640, 22740, 58762, 88280, 97907,
                  101273, 49286, 17959, 20335))
  gm <- as.data.table(readRDS(mp))[, .(vot = sum(number_voters, na.rm = TRUE)),
                                   by = .(sy = paste0(state, "_", election_year))]
  fx <- merge(fixed_years, gm, by = "sy", all.x = TRUE)
  fx[, off := abs(vot - expected) / expected]
  bad_fx <- fx[is.na(off) | off > 0.002]
  if (nrow(bad_fx) == 0) {
    ok(sprintf("pooled-Briefwahl fix holds in all %d repaired state-years (would be %s voters short without it)",
               nrow(fx), format(sum(fx$was_short), big.mark = ",")))
  } else {
    bad("pooled Briefwahl looks dropped again in the Gemeinde-level pipeline:")
    print(bad_fx[, .(sy, was_short, expected, got = vot, off = round(off, 4))])
  }

  # (d) Sachsen-Anhalt 1990-2006: pooled postal votes stay in their
  #     Landtagswahlkreis (October 2026). The source prints the Wahlkreis on
  #     every Gemeinde and pool row; a Gemeinde split between Wahlkreise
  #     (Magdeburg, Halle, Dessau and a few others) ties them together, so the
  #     Gemeinde-level file is summed per group of Wahlkreise linked through
  #     shared Gemeinden (37-40 groups per election) and must equal the
  #     Wahlkreis file there exactly: voters, valid votes and every party whose
  #     statewide totals agree (1990/1994 file the joint Green list under
  #     different labels). Calibrated: off in 35-39 groups per election, by up
  #     to 1,704 voters, on the build that spread the pools over the Kreis and
  #     the 1990/1994 Land pools over the state.
  st_raw <- here("data", "state_elections", "raw", "Landtagswahlen", "Sachsen-Anhalt")
  st_files <- file.path(st_raw, sprintf("Sachsen-Anhalt_%d_Landtagswahl.xlsx", c(1990L, 1994L, 1998L, 2002L, 2006L)))
  if (!requireNamespace("readxl", quietly = TRUE) || !all(file.exists(st_files))) {
    wn("ST 1990-2006 source workbooks not readable - Wahlkreis-group check skipped")
  } else {
    st_off <- list()
    for (y in c(1990L, 1994L, 1998L, 2002L, 2006L)) {
      raw <- suppressMessages(readxl::read_excel(st_files[match(y, c(1990L, 1994L, 1998L, 2002L, 2006L))],
                                                 sheet = 1, col_names = FALSE, col_types = "text",
                                                 .name_repair = "minimal"))[-(1:6), c(1, 3)]
      raw <- as.data.table(raw); setnames(raw, c("wk", "ags"))
      raw <- unique(raw[grepl("^15\\d{6}$", trimws(ags)), .(wk = as.integer(wk), ags = trimws(ags))])
      grp <- setNames(sort(unique(raw$wk)), sort(unique(raw$wk)))
      repeat {
        before <- grp
        for (wks in split(raw$wk, raw$ags))
          if (length(wks) > 1) grp[grp %in% grp[as.character(wks)]] <- min(grp[as.character(wks)])
        if (identical(before, grp)) break
      }
      g_of <- unique(raw[, .(ags, grp_id = grp[as.character(wk)])])
      m <- merge(mun[state == "15" & election_year == y], g_of, by = "ags")
      w <- wide[state == "15" & election_year == y & stimme == "zweitstimme"]
      w[, grp_id := grp[as.character(as.integer(wkr_nr))]]
      qp <- intersect(pz, names(w))
      sum_by <- function(d) d[, c(list(vot = sum(number_voters), val = sum(valid_votes)),
                                  lapply(.SD, function(x) round(sum(x * valid_votes, na.rm = TRUE)))),
                              by = "grp_id", .SDcols = qp]
      sm <- sum_by(m); sw <- sum_by(w)
      cmp <- merge(sm, sw, by = "grp_id", suffixes = c(".m", ".w"))
      qq <- c("vot", "val", qp[vapply(qp, function(q) isTRUE(sum(cmp[[paste0(q, ".m")]]) == sum(cmp[[paste0(q, ".w")]])), logical(1))])
      off_g <- cmp[Reduce(`|`, lapply(qq, function(q) {
        d <- abs(cmp[[paste0(q, ".m")]] - cmp[[paste0(q, ".w")]]); is.na(d) | d > 0.5 }))]
      ## every group of the source must be on both sides, or the check passes on less
      st_off[[as.character(y)]] <- data.table(year = y, groups = nrow(cmp),
                                              rows_matched = nrow(m) == nrow(mun[state == "15" & election_year == y]) &&
                                                !anyDuplicated(g_of$ags) && !anyNA(w$grp_id) && nrow(w) > 0 &&
                                                nrow(cmp) == uniqueN(grp) && setequal(sm$grp_id, sw$grp_id),
                                              groups_off = nrow(off_g),
                                              max_voters_off = if (nrow(off_g)) max(abs(off_g$vot.m - off_g$vot.w)) else 0)
    }
    st_off <- rbindlist(st_off)
    if (all(st_off$rows_matched) && all(st_off$groups_off == 0)) {
      ok(sprintf("ST 1990-2006: postal pools stay in their Landtagswahlkreis - all %d groups of Wahlkreise equal the Wahlkreis file exactly (voters, valid votes, parties)",
                 sum(st_off$groups)))
    } else {
      bad("ST 1990-2006: Gemeinde-level sums per group of Landtagswahlkreise differ from the Wahlkreis file:")
      print(st_off)
    }
  }

  # (e) Sachsen-Anhalt 1994-2006 against the official Kreis rows (Satzart KRS)
  #     of the same Landeswahlleiter files. Kreis-coded pools must stay in their
  #     Kreis: 1998-2006 equal the official voters exactly. The 1994 pools
  #     booked on the Land are split between the Kreise of their Wahlkreis by
  #     electorate; the official rows split them proportionally by weights the
  #     source does not give, so 1994 agrees within a few hundred voters per
  #     Kreis (528 in all). Calibrated: 16,444 voters off in 1994 on the build
  #     that spread the Land pools over the whole state. 1990 is not compared:
  #     its Kreis rows use the Kreise of 1994.
  krs_files <- file.path(here("data", "state_elections", "raw", "Landtagswahlen_Wahlkreis", "Sachsen-Anhalt"),
                         sprintf("ST_%d_Landtagswahl_Wahlkreis.csv", c(1994L, 1998L, 2002L, 2006L)))
  if (!all(file.exists(krs_files)) || any(file.size(krs_files) < 1000)) {
    wn("ST 1994-2006 Wahlkreis files not readable - official Kreis-row check skipped")
  } else {
    krs_off <- rbindlist(lapply(seq_along(krs_files), function(i) {
      y <- c(1994L, 1998L, 2002L, 2006L)[i]
      k <- fread(krs_files[i], sep = ";", encoding = "Latin-1", colClasses = "character")
      k <- if (y == 2006L) k[SART == "KRS", .(kr = NR, off = as.numeric(B))] else
        k[k[[2]] == "KRS", .(kr = AGS, off = as.numeric(B))]
      m <- mun[state == "15" & election_year == y, .(got = sum(number_voters)), by = .(kr = substr(ags, 1, 5))]
      x <- merge(k, m, by = "kr", all = TRUE)
      data.table(year = y, kreise = nrow(x), unmatched = sum(is.na(x$off) | is.na(x$got)),
                 total_off = sum(abs(x$got - x$off), na.rm = TRUE), max_off = max(abs(x$got - x$off), na.rm = TRUE))
    }))
    if (all(krs_off$kreise == 24 & krs_off$unmatched == 0) && all(krs_off[year > 1994, total_off] == 0) &&
        krs_off[year == 1994, total_off] <= 1000 && krs_off[year == 1994, max_off] <= 300) {
      ok(sprintf("ST 1994-2006: Kreis sums equal the official Kreis rows (1998-2006 exactly; 1994 within %d voters per Kreis, %d in all, from the Land pools' split)",
                 as.integer(krs_off[year == 1994, max_off]), as.integer(krs_off[year == 1994, total_off])))
    } else {
      bad("ST 1994-2006: Gemeinde-level Kreis sums differ from the official Kreis rows:")
      print(krs_off)
    }
  }

  cat(sprintf("    turnout block exact in %d of %d shared state-years (RP 2001-2016 has no Gemeinde-level turnout)\n",
              nrow(cmpx[abs(elig.w-elig.m) < 0.5 & abs(vot.w-vot.m) < 0.5 & abs(val.w-val.m) < 0.5]),
              nrow(cmpx)))
}

sec("22. AUGUST 2026 CLEAN-PDF ADDITIONS (28 elections, 9 states)")
# Coverage: every election added from the clean text-layer PDFs must be present
# with its exact Wahlkreis count. See docs/ltw_wkr_recoverability.md.
add_cov <- data.table(
  state = c("01","03","04","04","04","04","06",
            "08","08","08","09","09",
            rep("10", 9),
            rep("11", 5), "14","14"),
  election_year = c(2005L, 2008L, 2003L, 2007L, 2011L, 2023L, 2009L,
                    2001L, 2006L, 2011L, 2008L, 2013L,
                    1980L, 1985L, 1990L, 1994L, 1999L, 2004L, 2009L, 2012L, 2017L,
                    1999L, 2001L, 2006L, 2011L, 2021L, 2004L, 2009L),
  n_wkr = c(40L, 87L, 2L, 2L, 2L, 2L, 55L,
            70L, 70L, 70L, 91L, 90L,
            rep(3L, 9),
            rep(78L, 5), 60L, 60L))
got_cov <- wide[, .(n = uniqueN(wkr_nr)), by = .(state, election_year)]
cc <- merge(add_cov, got_cov, by = c("state","election_year"), all.x = TRUE)
if (nrow(cc[is.na(n) | n != n_wkr]) == 0) {
  ok(sprintf("all %d added elections present with their exact Wahlkreis counts", nrow(add_cov)))
} else { bad("added elections missing or with wrong Wahlkreis counts:"); print(cc[is.na(n) | n != n_wkr]) }

# Pinned statewide fixtures: party COUNTS from the source reports' own printed
# Land rows (each was reproduced exactly by the stage-0 parsers at build time).
add_fix <- data.table(
  state  = c("11","11","11","11","11","11",
             "04","04","04","04",
             "06","06","03","03",
             "14","01","01","09","09"),
  election_year = c(1999L,1999L,2001L,2006L,2011L,2021L,
                    2003L,2007L,2011L,2023L,
                    2009L,2009L,2008L,2008L,
                    2004L,2005L,2005L,2013L,2013L),
  stimme = c(rep("zweitstimme", 16), "zweitstimme", "erststimme","zweitstimme"),
  party  = c("spd","cdu","spd","spd","spd","spd",
             "spd","spd","spd","spd",
             "cdu","spd","cdu","spd",
             "cdu","cdu","spd","csu","csu"),
  votes_exp = c(349731, 637311, 481772, 424054, 413332, 390329,
                123645, 101664, 505348, 376610,
                963763, 614648, 1456742, 1036727,
                855203, 576095, 554879, 2754256, 2882169))
got_fix <- long[, .(v = sum(votes, na.rm = TRUE)),
                by = .(state, election_year, stimme, party)]
ff <- merge(add_fix, got_fix, by = c("state","election_year","stimme","party"), all.x = TRUE)
if (nrow(ff[is.na(v) | v != votes_exp]) == 0) {
  ok(sprintf("all %d pinned statewide party counts reproduce the source Land rows exactly", nrow(add_fix)))
} else { bad("pinned statewide counts diverge:"); print(ff[is.na(v) | v != votes_exp]) }

# BY 2008 has no statewide Erst/Zweit split in its report; its gold standard is
# Gesamtstimmen (Erst+Zweit combined) from the p.5 table.
by08 <- long[state=="09" & election_year==2008 & party=="csu", sum(votes, na.rm=TRUE)]
if (by08 == 4603960) { ok("BY 2008: CSU Gesamtstimmen (erst+zweit) == 4,603,960 as printed")
} else bad(sprintf("BY 2008 CSU Gesamtstimmen = %d (expected 4,603,960)", by08))

# Share-level pins where the source has no machine-readable Land row (SL series
# table) or the count was not independently recorded (BW 2001 comparison cols).
shr <- function(st, yr, pt, stm) {
  d <- long[state==st & election_year==yr & stimme==stm]
  sum(d[party==pt]$votes, na.rm=TRUE) / sum(unique(d[, .(wkr_nr, valid_votes)])$valid_votes)
}
s1 <- 100*shr("10", 1994L, "spd", "einzelstimme")
s2 <- 100*shr("08", 2001L, "cdu", "einzelstimme")
if (abs(s1 - 49.4) <= 0.1 && abs(s2 - 44.8) <= 0.1) {
  ok(sprintf("SL 1994 SPD %.1f%% and BW 2001 CDU %.1f%% match the official statewide shares", s1, s2))
} else bad(sprintf("share pins off: SL 1994 SPD %.2f (49.4), BW 2001 CDU %.2f (44.8)", s1, s2))

sec("23. flag_wkr_changed_since_prev (territory vs the same-numbered WK at the previous election)")
# 1 = re-cut since the state's previous election, 0 = same territory, NA = not
# assessed. Only ST 2026 is assessed: the Feb-2025 LWG amendment moved the Gemeinde
# Niedere Boerde (15083390) from WK 08 Wolmirstedt to WK 07 Haldensleben; nothing
# else changed (LWG Anlage 2021 vs 2025, StaLA Wahlbezirk files, StaLA
# Vergleichstabellen 2026). Calibrated on the published file before the column
# existed: the first check fails there, and the electorate check below shows the
# +10 % / -13 % jump in WK 07 / 08 that the September-2026 audit found.
cf  <- "flag_wkr_changed_since_prev"
if (cf %in% names(wide) && cf %in% names(long) && all(wide[[cf]] %in% c(0L,1L,NA))) {
  ok("flag present in wide and long, values 0/1/NA only")
} else bad("flag_wkr_changed_since_prev missing or not 0/1/NA")
if (cf %in% names(wide)) {
  lw <- merge(unique(long[, .(state,election_year,wkr_nr,stimme,fl=get(cf))]),
              wide[, .(state,election_year,wkr_nr,stimme,fw=get(cf))],
              by=c("state","election_year","wkr_nr","stimme"))
  if (nrow(lw[!(fl==fw | (is.na(fl) & is.na(fw)))])==0 && nrow(lw)==nrow(wide)) {
    ok("long and wide carry the same flag for every (state,year,wkr,stimme)")
  } else bad("flag differs between long and wide")
  assessed <- unique(wide[!is.na(get(cf)), .(state,election_year)])
  st26 <- wide[state=="15" & election_year==2026L]
  if (nrow(st26)==0) {
    wn("ST 2026 not in the dataset - flag pattern checks skipped")
  } else {
    if (nrow(assessed)==1 && assessed$state=="15" && assessed$election_year==2026L) {
      ok("only ST 2026 is assessed; every other state-year is NA")
    } else { bad("unexpected state-years carry a non-NA flag"); print(assessed) }
    chg <- sort(unique(st26[get(cf)==1, wkr_nr]))
    if (nrow(st26)==82 && !anyNA(st26[[cf]]) && identical(chg, c("07","08"))) {
      ok("ST 2026: WK 07 Haldensleben and WK 08 Wolmirstedt flagged 1, the other 39 (incl. WK 35 Halle I) 0")
    } else bad(sprintf("ST 2026 flag pattern wrong (rows=%d, NA=%d, flagged WK: %s)",
                       nrow(st26), sum(is.na(st26[[cf]])), paste(chg, collapse=",")))
  }
}
# Electorate arithmetic: putting 2021 on the 2026 boundaries (Niedere Boerde's
# 2021 electorate of 5,815 moved from WK 08 to WK 07, as the StaLA's own
# Vergleichstabellen 2026 do) must bring WK 07/08 inside the range of the 39
# unchanged Wahlkreise. Pins the explanation, so a later re-parse that shifted a
# WK total would show up here. 5,525 = its 2026 electorate (cross-check below).
NB_ELIG <- c(`2021`=5815, `2026`=5525)
ev <- dcast(wide[state=="15" & election_year %in% c(2021L,2026L) & stimme=="zweitstimme",
                 .(wkr_nr, y=paste0("e", election_year), eligible_voters)],
            wkr_nr ~ y, value.var="eligible_voters")
if (all(c("e2021","e2026") %in% names(ev)) && nrow(ev)==41 && !anyNA(ev)) {
  ev[, raw_chg := e2026/e2021 - 1]
  ev[, e2021_on26 := e2021 + fcase(wkr_nr=="07", NB_ELIG[["2021"]], wkr_nr=="08", -NB_ELIG[["2021"]], default=0)]
  ev[, lfl_chg := e2026/e2021_on26 - 1]
  rng <- range(ev[!(wkr_nr %in% c("07","08")), raw_chg])
  moved <- ev[wkr_nr %in% c("07","08")]
  if (all(moved$lfl_chg >= rng[1] & moved$lfl_chg <= rng[2]) &&
      all(moved$raw_chg < rng[1] | moved$raw_chg > rng[2])) {
    ok(sprintf("ST electorate 2021->2026: WK 07 %+.1f%% / WK 08 %+.1f%% as published, %+.1f%% / %+.1f%% with 2021 on 2026 boundaries - inside the %+.1f%%..%+.1f%% of the 39 unchanged WK",
               100*moved$raw_chg[1], 100*moved$raw_chg[2], 100*moved$lfl_chg[1], 100*moved$lfl_chg[2],
               100*rng[1], 100*rng[2]))
  } else { bad("the Niedere Boerde transfer no longer explains the WK 07/08 electorate change"); print(ev) }
} else wn("ST 2021 and 2026 not both present with 41 Wahlkreise - electorate check skipped")
if (exists("mun")) {   # state_unharm, read in section 21
  nb <- mun[ags=="15083390" & election_year %in% c(2021L,2026L), .(election_year, eligible_voters)]
  if (nrow(nb)==2 && all(nb$eligible_voters == NB_ELIG[as.character(nb$election_year)])) {
    ok("state_unharm: Niedere Boerde electorate 5,815 (2021) / 5,525 (2026) = the pinned transfer")
  } else if (nrow(nb[election_year==2026L])==0) {
    wn("state_unharm has no ST 2026 row for Niedere Boerde - cross-check skipped")
  } else { bad("state_unharm Niedere Boerde electorate differs from the pinned transfer"); print(nb) }
}

sec("24. NO PERSONAL NAMES AS PARTY LABELS (named independents pooled as eb)")
# Sources in BB, HE 2009, HH, MV 2011, NI 2003, RP and SN label some
# independent Wahlkreis candidates with their own name. The parsers pool these
# labels as "EB" -> `eb` (decision 2026-12-18; _pool_named_independents.R). The
# labels are pinned by SHA-1 only, in data/state_elections/metadata/
# ltw_wkr_named_independents.csv, so this section names no one.
#  (a) no final party label / wide column and no intermediate party_raw hashes
#      to a pinned label;
#  (b) no label has the shape of a name marked as an independent ("EB <name>",
#      "EV <name>", "Einzelbewerber: <name>", "<name> (Einzelbewerber)",
#      "Name, Vorname") - catches a NEW one the pins do not know;
#  (c) each pinned state-year has `eb` with votes in exactly the pinned number
#      of Wahlkreise and the pinned total (two named independents shared one
#      Wahlkreis in NI 2003 and SN 2019, so 88 pins give 86 rows).
# Calibrated on the build before pooling: (a) 83 final labels + 98 intermediate
# labels, (b) 47 labels, (c) all 23 state-years fail.
source(here("code", "state_elections_wahlkreis", "_pool_named_independents.R"))
npins <- read_named_indep_pins()
if (nrow(npins) != 88L || anyDuplicated(npins[, .(state_abbr, election_year, label_sha1)])) {
  bad(sprintf("named-independent pin table: %d rows (expected 88, unique per state-year)", nrow(npins)))
} else ok("named-independent pin table: 88 pins in 23 state-years, unique")

fin_labels <- union(unique(long$party), pc)
hit_fin <- fin_labels[label_sha1(fin_labels) %in% npins$column_sha1]
inter_files <- list.files(INTER, pattern = "_long\\.csv$", recursive = TRUE, full.names = TRUE)
raw_labels <- unique(rbindlist(lapply(inter_files, function(f)
  unique(fread(f, select = c("state_abbr", "election_year", "party_raw"), encoding = "UTF-8")))))
hit_raw <- raw_labels[label_sha1(party_raw) %in% npins$label_sha1]
if (length(hit_fin) == 0L) ok("(a) no final party label or wide column is a pinned name label")
if (length(hit_fin) > 0L) bad(sprintf("(a) %d final party labels/columns are pinned name labels (not printed)", length(hit_fin)))
if (nrow(hit_raw) == 0L) ok(sprintf("(a) no party_raw in the %d intermediate files is a pinned name label", length(inter_files)))
if (nrow(hit_raw) > 0L) { bad(sprintf("(a) %d intermediate party_raw labels are pinned name labels:", nrow(hit_raw)))
  print(hit_raw[, .N, by = .(state_abbr, election_year)]) }

name_shape_raw <- paste0("^(EB|EV)\\s+\\p{L}{2,}|^Einzelbewerber(in)?\\s*:\\s*\\p{L}|",
                         "\\(Einzelbewerber(in)?\\)\\s*$|^\\p{Lu}\\p{Ll}+(-\\p{Lu}\\p{Ll}+)?,\\s+\\p{Lu}\\p{Ll}+")
name_shape_col <- "^(eb|ev)_[a-z]{3,}$|^einzelbewerber(in)?_(?!innen$)[a-z]{3,}|^(?!einzelbewerber).*_einzelbewerber(in)?$"
shp_raw <- raw_labels[grepl(name_shape_raw, party_raw, perl = TRUE)]
shp_fin <- fin_labels[grepl(name_shape_col, fin_labels, perl = TRUE)]
if (nrow(shp_raw) == 0L && length(shp_fin) == 0L) {
  ok("(b) no label has the shape of a name marked as an independent")
} else {
  bad(sprintf("(b) %d intermediate / %d final labels look like a named independent (pool them as EB and pin them):",
              nrow(shp_raw), length(shp_fin)))
  print(shp_raw[, .N, by = .(state_abbr, election_year)])
}

EB_FIX <- c("BB_2009" = 9, "BB_2014" = 3, "BB_2019" = 7, "BB_2024" = 7, "HE_2009" = 2,
            "HH_2008" = 4, "HH_2011" = 2, "HH_2020" = 1, "HH_2025" = 3, "MV_2011" = 4,
            "NI_2003" = 13, "RP_2001" = 1, "RP_2006" = 3, "RP_2011" = 1, "RP_2016" = 2,
            "RP_2021" = 2, "RP_2026" = 2, "SN_1994" = 4, "SN_2004" = 5, "SN_2009" = 3,
            "SN_2014" = 3, "SN_2019" = 1, "SN_2024" = 4)
EB_VOTES <- c("BB_2009" = 5528, "BB_2014" = 724, "BB_2019" = 6789, "BB_2024" = 8938,
              "HE_2009" = 497, "HH_2008" = 6736, "HH_2011" = 2248, "HH_2020" = 1067,
              "HH_2025" = 4184, "MV_2011" = 1054, "NI_2003" = 5197, "RP_2001" = 395,
              "RP_2006" = 1228, "RP_2011" = 413, "RP_2016" = 999, "RP_2021" = 1678,
              "RP_2026" = 624, "SN_1994" = 2431, "SN_2004" = 4633, "SN_2009" = 5492,
              "SN_2014" = 847, "SN_2019" = 763, "SN_2024" = 1790)
ebg <- long[party == "eb" & votes > 0, .(n = .N, v = sum(votes)), by = .(sy = paste0(state_abbr, "_", election_year))]
ebg <- merge(data.table(sy = names(EB_FIX), n_fix = EB_FIX, v_fix = EB_VOTES[names(EB_FIX)]), ebg, by = "sy", all.x = TRUE)
off <- ebg[is.na(n) | n != n_fix | v != v_fix]
pin_sy <- unique(npins[, paste0(state_abbr, "_", election_year)])
if (nrow(off) == 0L && setequal(pin_sy, names(EB_FIX))) {
  ok(sprintf("(c) eb in all %d pinned state-years: %d Wahlkreis rows with votes, %s votes, as pinned",
             nrow(ebg), sum(ebg$n), format(sum(ebg$v), big.mark = ",")))
} else { bad("(c) eb rows/votes differ from the pinned fixtures in:"); print(off) }

cat(sprintf("\n=================  AUDIT SUMMARY: %d FAIL, %d WARN  =================\n", fail, warn))
quit(status = if(fail>0) 1 else 0)
