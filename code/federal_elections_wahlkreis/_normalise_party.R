## normalise_party: map raw party name → snake_case column name ------------
## Aligned with federal elections pipeline naming where possible.
normalise_party <- function(pname) {
  # Some official files annotate renamed parties as "CurrentName (YYYY: In-year
  # name)" (e.g. the 2021 file writes "HEIMAT (2021: NPD)", "... (2021: LKR)").
  # For a single-election dataset the in-year (historical) name is the correct
  # identity, so extract it when present; otherwise the annotated string falls to
  # the snake_case fallback and splits a party across differently-named columns
  # by year (and leaves the canonical column empty).
  ann <- regmatches(pname, regexpr("\\(20[0-9]{2}:[^)]*\\)", pname))
  if (length(ann) == 1L) {
    inyear <- trimws(sub("^\\(20[0-9]{2}:\\s*", "", sub("\\)$", "", ann)))
    if (nchar(inyear) > 0) pname <- inyear
  }
  p <- trimws(pname)
  p_up <- toupper(p)
  # Compact form: strip internal spaces/dots so letter-spaced acronyms used by
  # some Wahlkreis sources (RP writes "C D U", "S P D", "F D P", "N P D", "R E P",
  # "P B C", "F W G ...") collapse to the canonical party. Exact-match only (safe).
  p_cmp <- gsub("[[:space:].]+", "", p_up)
  # Labels of the 1949-1998 constituency files (letter-spaced in 1976-1987,
  # umlauts written AE/OE/UE). Exact match on the upper-cased label. Full names
  # per election: docs/codebook. "D U" (1980) is the Deutsche Union, not
  # "Die Urbane" (`du`, 2017-2021). B90/Gr (1990) joins `gruene`, as in the
  # municipality and county files. KPD is one column by label: in 1949-1953,
  # 1976, 1983 and 1990-1994 it names different organisations. "V" (1980, Volksfront)
  # stays `v`, the name the first-vote files (01b_federal_muni_unharm_first.R,
  # which source this file) already use.
  hist_slug <- c(
    "5%-BLOCK" = "fuenf_prozent_block", "A S D" = "asd", "AB 2000" = "ab_2000",
    "ADF" = "adf", "APD" = "apd", "AUD" = "aud", "AVP" = "avp", "B P" = "bp",
    "B W K" = "bwk", "B90/GR" = "gruene", "BDD" = "bdd", "BSA" = "bsa",
    "BUERGERP" = "buergerpartei", "C.B.V." = "cbv", "CHANCE 2000" = "chance_2000",
    "CVP" = "cvp", "D F P" = "dfp", "D U" = "deutsche_union", "DDD" = "ddd",
    "DEMOKRATEN" = "demokraten", "DFU" = "dfu", "DG" = "dg", "DKP/DRP" = "dkp_drp",
    "DMP" = "dmp", "DNS" = "dns", "DP" = "dp", "DPD" = "dpd", "DRP" = "drp",
    "DV" = "dv", "DVP" = "dvp", "E A P" = "eap", "EFP" = "efp", "EP" = "ep",
    "EVD" = "evd", "F A P" = "fap", "F S U" = "fsu", "FSU" = "fsu", "FBU" = "fbu",
    "FORUM" = "forum", "FRAUEN" = "frauen", "FU" = "fu", "GDP" = "gdp", "GIM" = "gim",
    "GPD" = "gpd", "GRUENE" = "gruene", "GVP" = "gvp", "H P" = "hp", "K B W" = "kbw",
    "K P D" = "kpd", "KPD" = "kpd", "LD" = "ld", "LIGA" = "liga", "M L P D" = "mlpd",
    "MITTELSTAND" = "mittelstand", "MUENDIGE" = "muendige", "MÜNDIGE" = "muendige",
    "OE D P" = "odp", "PASS" = "pass", "PDGD" = "pdgd", "RFP" = "rfp", "RSF" = "rsf",
    "RWVP" = "rwvp", "SHLP" = "shlp", "SOLIDARITAET" = "solidaritaet", "SPAD" = "spad",
    "U A P" = "uap", "UAP" = "uap", "U S D" = "usd", "V" = "v", "VAA" = "vaa",
    "VL" = "vl", "VU" = "vu", "WAV" = "wav", "WGND" = "wgnd", "ÖKO-UNION" = "oeko_union",
    # 1990-1998 labels that 2002-2013 files also use; same slug as there
    "APPD" = "appd", "BGD" = "bgd", "CM" = "cm", "DEUTSCHLAND" = "deutschland",
    "DIE FRAUEN" = "die_frauen", "FP DEUTSCHL." = "fp_deutschl", "HP" = "hp",
    "NICHTWÄHLER" = "nichtwaehler", "PRO DM" = "pro_dm", "PSG" = "psg"
  )
  if (p_up %in% names(hist_slug))                      return(unname(hist_slug[p_up]))
  if (p_cmp == "CDU")                                   return("cdu")
  if (p_cmp == "CSU")                                   return("csu")
  if (p_cmp == "SPD")                                   return("spd")
  if (p_cmp %in% c("FDP", "FDPDVP"))                    return("fdp")
  if (p_cmp == "NPD")                                   return("npd")
  if (p_cmp == "DVU")                                   return("dvu")
  if (p_cmp == "DKP")                                   return("dkp")
  if (p_cmp == "PBC")                                   return("pbc")
  if (p_cmp == "REP")                                   return("rep")
  if (p_cmp == "SSW")                                   return("ssw")
  if (grepl("^FWG", p_cmp))                             return("freie_wahler")
  # Major parties
  if (p_up == "CDU")                                    return("cdu")
  if (grepl("CHRISTLICH.DEMOKRATISCHE UNION", p_up))    return("cdu")
  if (p_up == "CSU")                                    return("csu")
  if (grepl("CHRISTLICH.SOZIALE UNION", p_up))          return("csu")
  if (p_up == "SPD")                                    return("spd")
  if (grepl("SOZIALDEMOKRATISCHE PARTEI", p_up))        return("spd")
  # Greens (incl. Grüne-led 1990 East coalitions BÜ90/GRÜNE, GRÜ-NF).
  # NB: "^DIE GR[UÜ]NE" (not "^DIE GR") so "Die Grauen" (grey/pensioners) is NOT
  # swallowed here and correctly falls through to the `graue` rule below.
  if (grepl("^GR[UÜ]NE|^GR[UÜ].?NF|^B[UÜ]NDNIS\\s*90.*GR|B[UÜ].*90.*GR[UÜ]|^DIE GR[UÜ]NE", p_up)) return("gruene")
  if (grepl("^FDP|^F[.]D[.]P", p_up))                  return("fdp")
  if (grepl("^FDP/DVP", p_up))                          return("fdp")
  if (grepl("FREIE DEMOKRATISCHE PARTEI", p_up))        return("fdp")
  if (grepl("LINKE|^PDS|^LL.PDS|^DIE LINKE", p_up))    return("linke_pds")
  if (grepl("^AFD$|^AFD[[:space:]]|ALTERNATIVE F[UÜ]R DEUTSCHLAND", p_up)) return("afd")
  if (grepl("^BSW$|^BSW[[:space:]]|WAGENKNECHT", p_up)) return("bsw")
  # Far right
  if (grepl("^NPD", p_up))                              return("npd")
  if (grepl("^REP$|REPUBLIKANER", p_up))                 return("rep")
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
  if (grepl("[OÖ]KOLOGISCH.{0,4}DEMOKRATISCHE", p_up)) return("odp")  # tolerate "-"/"- "/word-wrap
  if (grepl("^DIE.?PARTEI$|^PARTEI$", p_up))              return("die_partei")
  # Die PARTEI's FULL legal name ("Partei für Arbeit, Rechtsstaat, Tierschutz,
  # Elitenförderung und basisdemokratische Initiative", used verbatim by Saarland)
  # must be caught here, BEFORE the TIERSCHUTZ catch-all below, or it collapses into
  # the Tierschutzpartei. "Elitenförderung" is a unique token for this party.
  if (grepl("ELITENF[OÖ]RDERUNG|RECHTSSTAAT.*TIERSCHUTZ.*ELITEN", p_up)) return("die_partei")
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
  if (grepl("^SCHILL|^PRO$|^RECHTSSTAATLICHE|RECHTSSTAATLICH.*OFFENSIVE", p_up)) return("schill")
  if (grepl("^STATT", p_up))                              return("statt_partei")
  if (grepl("^GRAUE|^DIE GRAUEN", p_up))                  return("graue")
  if (grepl("^ZENTRUM$", p_up))                            return("zentrum")
  if (grepl("^FREIE SACHSEN", p_up))                       return("freie_sachsen")
  if (grepl("WERTEUNION|^WU$", p_up))                     return("werteunion")
  if (grepl("^TEAM TODENHÖFER|^TEAM TODENH", p_up))       return("team_todenhofer")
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
  # Partei für Gesundheitsforschung, which rebranded to "Verjüngungsforschung"
  # (2025) — keep the established slug so the micro-party is consistent over time.
  if (grepl("GESUNDHEITS.*FORSCHUNG|VERJ.NGUNGSFORSCHUNG", p_up)) return("gesundheitsforschung")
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
  if (grepl("^NATUR.?GESETZ", p_up))                          return("naturgesetz")
  if (grepl("^DA$|^DEMOKRATIEALTERNATIVE", p_up))              return("da")
  if (grepl("^50.?PLUS", p_up))                                return("50plus")
  if (grepl("^GB.?BHE", p_up))                                 return("gb_bhe")
  if (grepl("^B[UÜ]NDNIS.?DKP.?KPD", p_up))                   return("buendnis_dkp_kpd")
  if (grepl("^OFFEN.*SIVE.*D", p_up))                          return("offensive_d")
  if (grepl("^CHR.?L$", p_up))                                 return("chr_l")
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
