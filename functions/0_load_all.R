# =============================================================================
# 0_load_all.R  -  loads the packages, the folder names and all the helper functions.
#
# You never run this file yourself: every numbered script starts with
#     source("functions/0_load_all.R")
# =============================================================================

# ---- 1. Check we are in the right folder --------------------------------------------
# All file paths below start from the toolkit folder (the one with GreyLitSearch.Rproj).
# Opening GreyLitSearch.Rproj in RStudio makes that the working folder automatically.
if (!file.exists("GreyLitSearch.Rproj")) {
  stop("Please open GreyLitSearch.Rproj first (double-click it), then run the script again.")
}

# ---- 1b. This update's year, your name and the starting point -------------------------
source("0_settings_for_this_update.R", encoding = "UTF-8")

# ---- 2. Packages ----------------------------------------------------------------------
# httr2 = talks to the internet, jsonlite = reads the replies, readr = writes Excel-friendly
# CSV files, openssl = makes short file names for the saved replies, openxlsx = reads and
# writes the master Excel file.
needed <- c("httr2", "jsonlite", "readr", "openssl", "openxlsx")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  stop("These packages are missing: ", paste(missing, collapse = ", "),
       ". Run 1_check_setup.R once to install them.")
}
library(httr2)
library(jsonlite)

# ---- 3. Folder names (all relative to the toolkit folder) -----------------------------
# Everything the scripts make goes into results/<update name>/ (one folder per update):
#   results/<update>/                the results spreadsheet, master file
#   results/<update>/recall tests/   the recall tests (scripts 3 and 4)
STEP4_FOLDER <- file.path("results", UPDATE_NAME)
STEP3_FOLDER <- file.path("results", UPDATE_NAME, "recall tests")
# Your lists are in input_lists/. With START_FROM <- "step1" the toolkit runs our worked example
# instead, with its own starting lists and input lists (in examples/prison-health-2026/).
STEP1_FOLDER <- file.path("examples", "prison-health-2026", "step1_starting_lists")
INPUT_FOLDER <- if (identical(tolower(START_FROM), "step1")) {
  file.path("examples", "prison-health-2026", "input_lists")
} else "input_lists"

# The file people fill in by hand if they also take numbers from the documents (in results/<update>/)
STATS_FILE      <- file.path(STEP4_FOLDER, paste0("Extracted_stats_", UPDATE_NAME, ".csv"))

# The results spreadsheet people screen in (Step 7): the copy sorted by AI if there is one,
# otherwise the one script 5 makes. Script 6 adds every result marked Y to the master file.
RESULTS_FILE   <- file.path(STEP4_FOLDER, paste0("All countries search ", UPDATE_NAME, " - results.xlsx"))
AI_SORTED_FILE <- file.path(STEP4_FOLDER, paste0("All countries search ", UPDATE_NAME, " (AI screened).xlsx"))
SCREENING_FILE <- if (file.exists(AI_SORTED_FILE)) AI_SORTED_FILE else RESULTS_FILE

# Every reply Serper sends is saved here, one folder per update. Before searching, the code
# looks here first: a search already done THIS update costs nothing. A new update gets a new
# folder, so it gets fresh Google results. Never delete these folders - they are the proof
# of what Google returned.
SAVED_REPLIES_FOLDER <- file.path("saved_search_replies", UPDATE_NAME)

# ---- 4. The helper functions ------------------------------------------------------------
helper_files <- c("files_and_folders.R",   # reading/writing files, cleaning web links
                  "search_serper.R",       # sending searches to Serper (with the saved-reply check)
                  "build_searches.R",      # turning term lists into search strings
                  "match_documents.R",     # is this search result the document we want?
                  "results_table.R",       # the final table and summary
                  "master_file.R",         # the master file: websites and known documents
                  "crawl_site.R",          # clicking through a website to reach a document
                  "preview_helpers.R")     # does a link open from here? English preview of results
for (f in helper_files) source(file.path("functions", f), encoding = "UTF-8")

# ---- 5. Your topic from one Excel file (input_lists/Topic setup.xlsx), if you use it -----------
lists_from_topic_setup()
