# Worked example: prison health, 2026

Our 2026 search for documents on HIV, hepatitis, tuberculosis, drug use and harm reduction among people in prison: 456 websites, 74 languages, about US$6 of search credits. The technical report in `docs/` describes it step by step.

| Folder | What is in it |
|---|---|
| `step1_starting_lists/` | The lists the first automated update started from: websites by country, global and regional organisations, and the documents found in 2023–24 and 2025. Used when `START_FROM <- "step1"`. Read only |
| `input_lists/` | All our lists: lists of search terms, website types, translations, gold standard, corrections and the AI screening rules. Used instead of the toolkit's own `input_lists/` when `START_FROM <- "step1"` |
| `recall tests/` | The gold-standard and full recall test results |
| `results/` | The results spreadsheet with the AI suggestions used to sort it (screening is done in this file) and the summary |

The master file of this update (`Master_2026.xlsx`) will be added once screening is finished.

The AI suggestions in the results spreadsheet only sort the results: a person made every decision. The rules are in this folder's `input_lists/ai_screening_rules.txt`.

## Run it yourself

Leave `START_FROM <- "step1"` in `0_settings_for_this_update.R` (as downloaded). Every script then uses this folder's lists, so you can try the whole toolkit before writing your own. `1_check_setup.R` is free; scripts that search start with `DRY_RUN <- TRUE`, which shows the cost without spending anything. Our own saved replies are not included, so a real run of the full search costs about 5,600 credits.
