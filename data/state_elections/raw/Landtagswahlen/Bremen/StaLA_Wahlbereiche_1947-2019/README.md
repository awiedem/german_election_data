# Bürgerschaftswahlen 1947–2019 by Wahlbereich (Statistisches Landesamt Bremen)

`Buergerschaftswahlen_nach_Wahlbereichen_1947-2019.pdf` is Tabelle 4 of the
Statistisches Landesamt Bremen, *Statistische Mitteilungen* 123,
"Bürgerschaftswahl (Landtag) am 26. Mai 2019 im Land Bremen", pp. 52–54:
"Bürgerschaftswahlen (Landtag) im Land Bremen 1947 bis 2019 nach Wahlbereichen".
For Stadt Bremen, Bremerhaven and the Land it gives each election's date,
Wahlberechtigte, Wähler, invalid and valid ballots and the votes of the larger
parties.

- Retrieved 2026-12-08 from
  https://www.wahlen.bremen.de/sixcms/media.php/13/Buergerschaftswahlen_nach_Wahlbereichen_1947-2019.pdf
- SHA-256 `a15b89c4a2f8a5ce1b152c35eb359f33ef9908737a470d7b8bc92d3211cb42c1`
- The PDF has a text layer; nothing was read by OCR.

## What GERDA uses

The source files of 1946–1995 (`Bremen_Bürgerschaft_*.xlsx`) give the
electorate, the turnout as a printed percentage and party shares, but no
counts of voters or ballots. GERDA's counts for Stadt Bremen and Bremerhaven,
1947–1995, come from this table instead:
`data/state_elections/metadata/bremen_official_counts_1947_1995.csv`, read by
the Bremen reader in `code/state_elections/01b_state_unharm_raw.R`. The party
shares still come from the source files.

Checks made when the counts were taken from the table:

- Wähler = invalid + valid ballots in all 38 rows of 1947–2019;
- Land Bremen = Stadt Bremen + Bremerhaven for all four counts in every year;
- 1967 agrees with the office's Infosystem table 14311-01-02
  (`../StaLA_2026-12-09/`);
- the electorate agrees with the source files in 25 of 26 rows. Stadt Bremen
  1955 prints 350,733, but its five Stadtbezirke add up to 350,773, as here.
- The printed turnout of the source files is this table's turnout rounded,
  except Stadt Bremen 1975 (83.9 against 83.8) and Bremerhaven 1987 (70.9
  against 70.8). The reader stops if any of this changes.

The table also dates the 1975 election 28 September 1975; GERDA had
12 October. Bremen 1946 (Stadt Bremen only) is not in the table and keeps
electorate × printed turnout.
