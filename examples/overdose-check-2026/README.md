# Example: which Ministries of Health publish anything on overdose?

After the 2026 search we reused the toolkit for a different question. The script `7_overdose_check_health_sites.R` uses the same functions, the same website list and the same saved-reply and cost checks, with one new word list:

- `overdose_search_terms.csv` – overdose, naloxone, "drug-related deaths" and their translations (AI translation – check)
- `overdose_site_corrections.csv` – Ministry of Health addresses corrected in November 2026

Each health website is searched once in English and once in its own language(s), first page of results only. The script writes `results/<update>/Overdose check/Overdose check of health websites <update>.xlsx`: one row per website (are there overdose pages? up to three example links) and every page found.

**To run it:** open `GreyLitSearch.Rproj`, open this script, keep `DRY_RUN <- TRUE` and click **Source** to see the cost, then set `DRY_RUN <- FALSE`. `WHICH_SITES` chooses Ministries of Health only (`"moh"`), with other national health agencies (`"moh_and_agencies"`), or every health website (`"all_health"`).

The script finds pages that probably contain overdose information. It can also fill a country table with the latest overdose death figures, in this order: figures read from the saved page texts (an answers file filled in by a person), the EUDA table of drug-induced deaths (Europe), and the WHO Mortality Database (drug poisoning deaths, ICD-10 X40-X44, X60-X64, X85, Y10-Y14) for countries with no other figure. Only newer data replaces older data, and every figure keeps its source and a quote so it can be checked. These steps are switched off here (MAP_FILE <- "", NUMBERS_FROM <- "none").
