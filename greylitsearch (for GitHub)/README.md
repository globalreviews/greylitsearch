# Grey literature search toolkit

An R toolkit for repeatable grey-literature searches of many websites, in English and in each website's own language. It sends Google `site:` searches through a search service, saves every reply, and gives you one spreadsheet of results to screen.

It was built at NDARC (UNSW Sydney) for the 2026 update of a global search on HIV, hepatitis, tuberculosis and drug use in prisons, but nothing in the code is tied to that topic: everything about **your** search is in lists you edit in Excel.

**You do not need to know R.** Every script is run the same way: open it, change only the SETTINGS lines at the top, click **Source**. Scripts that cost search credits start with `DRY_RUN <- TRUE`, which shows the cost and spends nothing.

The full method, with worked examples and troubleshooting, is in the technical report in [`docs/`](docs/).

## Download

Click the green **Code** button above, then **Download ZIP**. Unzip it into a folder of your own (for example in Documents) and double-click `GreyLitSearch.Rproj`. No GitHub account is needed. People who use Git can clone the repository instead.

## Quick start

| Step | What you do | Where |
|---|---|---|
| 0. Set up | Download the toolkit, install R and RStudio, save your search service key, run the check (once per computer) | GitHub, `.Renviron`, `1_check_setup.R` |
| 1. Plan | Write your two word lists and which website type gets which list | `input_lists/english_search_terms.csv`, `core_terms_to_translate.csv`, `website_types.csv` |
| 2. Websites | Fill in the websites to search (and any documents you already know) | `templates/Master file template.xlsx` |
| 3. Update settings | Change the 3 settings: update name, your name, starting master file | `0_settings_for_this_update.R` |
| 4. Translate | Run the translation, then check the words marked "check" | `2_translate_search_terms.R`, `input_lists/translated_search_terms.csv` |
| 5. Test | (Optional) See whether known documents are found | `4_full_recall_test.R` |
| 6. Search | Dry run → 5 websites → all | `5_search_all_countries.R` |
| 7. Screen and record | Fill in Relevant? (Y/N); for each Y, fill in Saved file name, Year of data and Topics, and save it as a PDF | `results/<update>/… - results.xlsx` |
| 8. Master file | Make the starting point of the next update | `6_build_master.R` |

### Your search service key (Step 3)

The toolkit uses a search service that runs Google searches for a program (we used [Serper](https://serper.dev)). Get your own account and API key, then in the RStudio Console type `file.edit("~/.Renviron")`, add this line, save, and choose **Session > Restart R**:

```
SERPER_API_KEY=paste-your-key-here
```

The key stays on your computer. Never put it in a script, an email or a shared folder.

### The three settings (Step 3)

In `0_settings_for_this_update.R`:

```r
UPDATE_NAME <- "2027"                           # names this update's folders and files; must be new each time
UPDATED_BY  <- "your name"                      # written in the master file's Updates tab
START_FROM  <- "results/2026/Master_2026.xlsx"  # the master file this update starts from
```

For your first update, `START_FROM` is the master file template you filled in (for example `"Master_start.xlsx"`). Left as `"step1"`, the toolkit uses the starting lists of our worked example, which is a good way to try it out.

## The toolkit folder

| Folder or file | What is in it |
|---|---|
| `README.md` | This page |
| `GreyLitSearch.Rproj` | Opens the toolkit in RStudio. Always open this first |
| `0_settings_for_this_update.R` to `6_build_master.R` | The scripts, numbered in the order they are run |
| `functions/` | The building blocks the scripts use. No need to open them |
| `input_lists/` | The lists the scripts read: word lists, translations, language codes, corrections |
| `templates/` | The master file template (Step 2) |
| `saved_search_replies/` | Every reply from Google, one folder per update. Never delete it |
| `results/` | Everything the scripts make, one folder per update |
| `examples/prison-health-2026/` | Our worked example: website list, word lists, recall tests and results |
| `examples/overdose-check-2026/` | Reusing the toolkit for a second question with one new word list |
| `docs/` | The technical report and the flowchart |

## The scripts

| Script | What it does | Step | Cost |
|---|---|---|---|
| `0_settings_for_this_update.R` | Not run. The update name, your name and the master file to start from | 3 | – |
| `1_check_setup.R` | Installs the R packages, checks your API key and tests the code | 3 | Free |
| `2_translate_search_terms.R` | Translates the word lists into each website's language and back | 4 | Free |
| `3_gold_standard_recall_test.R` | Optional. Can the search find a small set of documents found by hand? | 5 | Credits |
| `4_full_recall_test.R` | Optional. Are all the documents in the master file still found? | 5 | Credits |
| `5_search_all_countries.R` | The full search of every website | 6 | Credits |
| `6_build_master.R` | Makes the new master file | 9 | Free |

## The lists you edit

You never need to change the code. Save CSV files as **CSV UTF-8** so that other alphabets are kept.

| File | What it holds | Who makes it |
|---|---|---|
| Master file: Websites, All documents | The websites to search and the documents already known | You (first time), then script 6 |
| `english_search_terms.csv` | The two English word lists | You |
| `core_terms_to_translate.csv` | The short word lists that are translated | You |
| `website_types.csv` | Which type of website gets which word list | You |
| `language_codes.csv` | Language names and their Google codes (Czech → cs) | You, when a new language appears |
| `translated_search_terms.csv` | Each translated word, its back-translation and the check mark | Script 2; you check and correct |
| `search_strings_by_language.csv` | The finished search strings for each language | Script 2 (or you, by hand) |
| `languages_needed.csv` | Which languages are needed and what was done for each | Script 2 |
| `moved_sites.csv` | Websites that have moved: old address → new address | You |
| `organisation_websites.csv` | Organisation name → website, for known documents recorded by title only | You |
| `gold_standard_documents.csv`, `gold_standard_searches.csv` | Documents found by hand, for the gold-standard test | You (optional) |
| `full_recall_narrowing_words.csv` | Narrowing words chosen by hand | You (optional) |
| `website_list_fixes.xlsx`, `extra_websites.csv` | Corrections and additions to a starting website list that cannot be edited | You (optional) |
| `ai_screening_rules.txt` | The rules used to sort results before screening | You (optional) |

The lists in `input_lists/` are those of our worked example. Replace them with your own.

## Not included

API keys (each user saves their own), the saved search replies of our search, and documents that may not be shared.

## Notes

- Translations marked "check" should be checked by someone who reads the language.
- Search results are leads, not findings: a person screens every result.
