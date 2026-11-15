# Worked example: prison health, 2026

Our 2026 search for documents on HIV, hepatitis, tuberculosis, drug use and harm reduction among people in prison: 456 websites, 74 languages, about US$6 of search credits. The technical report in `docs/` describes it step by step.

| Folder | What is in it |
|---|---|
| `step1_starting_lists/` | The lists the first automated update started from: websites by country, global and regional organisations, and the documents found in 2023–24 and 2025. Used when `START_FROM <- "step1"`. Read only |
| `input_lists/` | Our word lists and translations (the same files the toolkit's `input_lists/` starts with) |
| `recall tests/` | The gold-standard and full recall test results |
| `results/` | The results spreadsheet with the AI suggestions used to sort it (screening is done in this file) and the summary |

The master file of this update (`Master_2026.xlsx`) will be added once screening is finished.

The AI suggestions in the results spreadsheet only sort the results: a person made every decision. The rules are in `input_lists/ai_screening_rules.txt`.
