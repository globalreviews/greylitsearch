# Grey literature search toolkit

Find reports, data and policy documents that are published on organisations' own websites (government ministries, agencies, NGOs, international bodies) rather than in journals, on any topic, in many countries and languages at once.

You give the toolkit **a list of websites** and **the words to search for**. It runs a Google search on every website, in English and in each website's own language, saves every reply, and gives you **one spreadsheet of results** to go through. When you have marked the relevant ones, it builds a **master file** of every document found, which the next search starts from.

- **You do not need to know R.** Every script is run the same way: open it, change only the SETTINGS lines at the top if needed, and click **Source**.
- **Nothing is spent by accident.** Scripts that cost search credits start with `DRY_RUN <- TRUE`, which shows the plan and the cost and spends nothing.
- **A person makes every decision.** The toolkit finds and organises; you decide what is relevant.

The full method, a worked example and troubleshooting are in the technical report in [`docs/`](docs/).

## What you need

| | |
|---|---|
| R and RStudio | Free: [R](https://cran.r-project.org) and [RStudio Desktop](https://posit.co/download/rstudio-desktop/) |
| A search service account | The toolkit uses [Serper](https://serper.dev), which runs Google searches for a program. New accounts get 2,500 free credits; after that about US$1 per 1,000 searches. A search of about 450 websites used about 5,500 credits |
| Your websites | The organisations whose websites you want to search, with their language |
| Your words | Two short lists of search terms (see Step 1) |

## Download

Click the green **Code** button at the top of this page, then **Download ZIP**. Unzip it into a folder of your own (for example in Documents). No GitHub account is needed. People who use Git can clone the repository instead.

**Always open the toolkit by double-clicking `GreyLitSearch.Rproj`.** This opens RStudio in the right folder.

### No install: run it in your web browser (Posit Cloud)

If you cannot or do not want to install R, you can run the toolkit in [Posit Cloud](https://posit.cloud), which is RStudio in a web browser and has a free plan.

1. Make a free account at [posit.cloud](https://posit.cloud).
2. Click **New Project → New Project from Git Repository** and paste `https://github.com/globalreviews/greylitsearch`. (Or choose **New RStudio Project** and upload the ZIP with **Files → Upload**.)
3. Save your search key: in the Console type `file.edit("~/.Renviron")`, add `SERPER_API_KEY=paste-your-key-here`, save, and choose **Session > Restart R**.
4. Everything else works as described below. To keep a file, tick it in the **Files** pane and choose **More → Export**.

The free plan has a monthly limit on computing time and stops a project that runs too long without you, so keep the browser tab open during the full search (about 4 hours for 450 websites), or run it in parts with `LIMIT_SITES`: searches already done are saved and are not paid for again. Check the current limits on the Posit Cloud plans page.

## Try the worked example first

The download is set up to run our worked example (a search on health in prisons, 2026), so you can see every step before writing your own lists. Open `GreyLitSearch.Rproj`, open `1_check_setup.R` and click **Source**: it installs what is needed and checks everything, for free. Then open any other script and click **Source** with `DRY_RUN <- TRUE` to see what it would do. The example's lists and results are in [`examples/prison-health-2026/`](examples/prison-health-2026/).

## Your own search, step by step

| Step | What you do | Where |
|---|---|---|
| 0. Set up | Install R and RStudio, download the toolkit, save your search key (once per computer) | `.Renviron` (see below) |
| 1. Plan | Fill in your lists of search terms and which kind of website gets which list | `input_lists/Topic setup.xlsx` (see below) |
| 2. Websites | List the websites to search, and any documents you already know | `templates/Master file template.xlsx` |
| 3. Settings | Set the update name, your name and your master file; run the free check | `0_settings_for_this_update.R`, `1_check_setup.R` |
| 4. Translate | Translate your words into each website's language (no Google key needed); check what is listed in `input_lists/translations_to_check.txt` | `2_translate_search_terms.R` |
| 5. Test | Optional: are the documents you already know found? | `4_full_recall_test.R` |
| 6. Search | Dry run → 5 websites → all websites | `5_search_all_countries.R` |
| 7. Screen | Mark each result Relevant? Y/N; for each Y save the PDF and fill in Saved file name, Year of data (most recent) and Topics | `results/<update>/` |
| 8. Master file | Build the master file of everything found; the next update starts from it. Rows you marked Y go in; rows the AI suggested Y that nobody has marked yet go in too, labelled "New (AI suggested, not checked)" (switch this off with `INCLUDE_AI_YES <- FALSE`). A person's N always wins | `6_build_master.R` |

### Step 0: your search key

Make an account at [serper.dev](https://serper.dev) and copy your API key (a password that lets the toolkit use your account). In the RStudio Console type `file.edit("~/.Renviron")`, add this line, save, and choose **Session > Restart R**:

```
SERPER_API_KEY=paste-your-key-here
```

The key stays on your computer. Never put it in a script, an email or a shared folder.

### Step 1: your words

Most topics have two sides, for example *drug education* and *schools*. Each website is searched for the side it does **not** already cover: a ministry of education already covers schools, so it is searched for drug words; a drug agency already covers drugs, so it is searched for school words. (If every website should get the same words, use one list.)

**Fill in one Excel file: `input_lists/Topic setup.xlsx`.** One row per list of search terms:

| List name | Search terms (English) | Terms to translate | Use on websites whose Type contains |
|---|---|---|---|
| drugs | drug, alcohol, cannabis, vaping, drug prevention | drugs, alcohol, cannabis | education, school |
| school | school, students, pupils, curriculum, teachers | school, students, pupils, teachers | (all other websites) |

- **Search terms:** separated by commas (the toolkit adds the ORs).
- **Terms to translate:** the key terms, in plain words (leave out English-only abbreviations such as hcv).
- **Use on websites whose Type contains:** words from the Type column of your master file. Websites whose Type contains one of them are searched with this list. Write **(all other websites)** in one row.

Save it as a normal Excel file. Each time a script runs, the toolkit turns this table into the three lists it reads (`english_search_terms.csv`, `core_terms_to_translate.csv`, `website_types.csv`), so you do not need to edit those. The file's second tab explains the columns again.

Other lists in `input_lists/` (optional; open them in Excel and save as **CSV UTF-8**, so other alphabets are kept):

| File | What you write |
|---|---|
| `common_topic_words.csv` | Optional: words almost every page on your topic has (e.g. school, students); they are never used to tell documents apart |
| `organisation_websites.csv` | Optional: organisation name → website, for known documents with no link and no website in the master file |
| `ai_screening_rules.txt` | Optional: written rules if you use an AI to pre-sort the results |
| `language_codes.csv` | Language names → Google codes (Czech → cs). Already filled in; add a row if a language is missing |

### Step 2: your websites

Open `templates/Master file template.xlsx` and save a copy, for example as `templates/Master_start.xlsx`. Fill in the **Websites** tab: one row per website, with the yellow columns **Country**, **Type** (it decides which list of search terms the website gets), **Website** and **Language** (blank = English only). The grey columns are optional: the code fills in blank Region, Name, Link, Search and First listed cells. If you want to run the recall test, also list the documents you already know in the **All documents** tab (yellow columns: Country, Document, and Link or Website; a blank Status counts as Not checked). The template's README tab explains every column, and its Example rows tab shows filled-in rows. Its **Ministries of Health** tab lists the Ministry of Health website of 198 countries and territories, as checked in our 2026 search: copy the rows you need into the Websites tab.

### Step 3: settings for this update

In `0_settings_for_this_update.R`:

```r
UPDATE_NAME <- "2027"                         # names this update's folders and files; must be new each time
UPDATED_BY  <- "your name"                    # written in the master file's Updates tab
START_FROM  <- "templates/Master_start.xlsx"  # your master file (later updates: the one the last update made)
```

Then open `1_check_setup.R` and click **Source**. It is free and tells you in plain words if anything is missing. Fix anything it reports before going on.

### Step 4: translate

Run `2_translate_search_terms.R`. No key is needed: each word goes first to Wikimedia's free translator (MinT, through the R package polyglotr, installed automatically the first time), then to MyMemory (about 5,000 characters a day; add `MYMEMORY_EMAIL=you@example.org` to `.Renviron` for about 50,000). A translation that looks wrong (only numbers, stray brackets, far too long) is not used and the next service is tried. Google Translate is not used: it refused requests too often. Words whose back-translation does not match get a second opinion from MyMemory: if both services agree, or MyMemory's word translates back correctly, the word is not marked; otherwise it stays marked 'check', with MyMemory's suggestion in the notes. Each word is translated and then translated back into English, so changed meanings can be caught. If something cannot be translated, the script still finishes and those websites are still searched in English:

| If | Then |
|---|---|
| A word's back-translation is different (marked "check") | Check it before the search |
| The translation service failed for a language | Run the script again later; words already translated are kept |
| A language is not recognised | Correct its name in your master file, or add it to `input_lists/language_codes.csv` |

All of these are listed in `input_lists/translations_to_check.txt`, which starts with a short instruction so it can be pasted straight into an AI chat or sent to someone who reads the language. The same words are yellow in `input_lists/Translated search terms.xlsx`: put the answers there (correct `term_translated` and fill in `checked_by`) and run the script again.

### Steps 5 to 8

Open each script in turn and click **Source**. Each one explains at the top what it does and what to check. The results, the recall test and the master file go in `results/<update name>/`.

## The scripts

| Script | What it does | Step | Cost |
|---|---|---|---|
| `0_settings_for_this_update.R` | Not run. The update name, your name and the master file to start from | 3 | – |
| `1_check_setup.R` | Installs the R packages, checks your key and your lists, tests the code | 3 | Free |
| `2_translate_search_terms.R` | Translates the lists of search terms into each website's language and back | 4 | Free |
| `3_gold_standard_recall_test.R` | Optional, worked example only: can the search find documents found by hand? | 5 | Credits |
| `4_full_recall_test.R` | Optional: are the documents in your master file found? | 5 | Credits |
| `5_search_all_countries.R` | The full search of every website | 6 | Credits |
| `6_build_master.R` | Builds the new master file | 8 | Free |

## The toolkit folder

| Folder or file | What is in it |
|---|---|
| `GreyLitSearch.Rproj` | Opens the toolkit in RStudio. Always open this first |
| `0_…` to `6_….R` | The scripts, numbered in the order they are run |
| `functions/` | The building blocks the scripts use. No need to open them |
| `input_lists/` | Your lists (Step 1). Script 2 adds its translations here |
| `templates/` | The master file template (Step 2) |
| `results/` | Everything the scripts make, one folder per update |
| `saved_search_replies/` | Every reply from Google, one folder per update, so no search is paid for twice. Never delete it |
| `examples/prison-health-2026/` | The worked example: its lists, recall tests and results |
| `examples/overdose-check-2026/` | Reusing the toolkit for a second question with one new list of search terms |
| `docs/` | The technical report and the flowchart |

## Good to know

- Search results are leads, not findings: a person screens every result.
- Machine translations marked "check" should be checked by someone who reads the language.
- Google's results change over time, so the same search may rank things a little differently later. Every reply is saved as a record of what was found.
- Not included: API keys (each user saves their own), our saved search replies, and documents that may not be shared.

## About

Developed at the National Drug and Alcohol Research Centre (NDARC), UNSW Sydney, for the 2026 update of a global search on HIV, hepatitis, tuberculosis and drug use in prisons, and written so that it can be reused for any topic.

## Licence

MIT: free to use, change and share, with the copyright notice kept. See [LICENSE](LICENSE).
