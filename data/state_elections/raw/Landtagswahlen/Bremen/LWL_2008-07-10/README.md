# Bürgerschaftswahl 2007: final result after the Wahlprüfung (Landeswahlleiter Bremen)

`2008-07-10_lw07_lwl_pm.pdf` is the press release of the Landeswahlleiter of
10 July 2008, "Wahl zur Bremischen Bürgerschaft am 13. Mai 2007: Endgültiges
Ergebnis neu verkündet". It gives the result that the Landeswahlausschuss
determined that day. That result includes the repeat election of 6 July 2008
in Bremerhaven's Wahlbezirk 132/02 and the Staatsgerichtshof's corrections in
Wahlbezirke 131/02 and 136/01 (Wahlprüfungsverfahren St 1/07). Figures are
given for Wahlbereich Bremen, Wahlbereich Bremerhaven and the Land, for every
list.

- Retrieved 2026-12-09 from
  https://www.wahlen.bremen.de/sixcms/media.php/13/2008-07-10_lw07_lwl_pm.pdf
- SHA-256 `12db6c01042ada5d4293aea888408519c20465d79f12a5d329ad88e0c5e7c548`
- The PDF has a text layer; nothing was read by OCR.

## What GERDA uses

`Bremen_Bürgerschaft_2007.xls` holds the result of May 2007. For Bremerhaven
(04012000) GERDA uses the final result from this release instead:
`data/state_elections/metadata/bremen_result_corrections.csv`, read by the
1999–2007 reader in `code/state_elections/01b_state_unharm_raw.R`. Each pinned
value is keyed on the value the source prints, so the run stops if the source
file changes.

Checks:

- the lists add up to the valid votes (44,130), and invalid plus valid
  ballots to the voters (44,835);
- the Statistisches Landesamt Bremen's table by Wahlbereich
  (`../StaLA_Wahlbereiche_1947-2019/`, footnote "Ergebnis nach
  Wahlprüfungsverfahren St 1/07") gives the same electorate, voters, invalid
  and valid ballots, the same votes for SPD, CDU, GRÜNE, FDP, Die Linke and
  BIW, and 3,157 for the other lists, the sum of DVU, Deutschland,
  Die Konservativen and Die Weissen here;
- Wahlbereich Bremen in this release equals the source file, so Stadt Bremen
  is unchanged.
