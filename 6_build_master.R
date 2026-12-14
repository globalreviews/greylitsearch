# =============================================================================
#  6. BUILD THE MASTER FILE                                                     free
#
#  Makes this update's master file, Master_<name>.xlsx, in results/<update>/.
#  It is both the RESULT of this update and the STARTING POINT of the next one:
#  next time, put its path in START_FROM (0_settings_for_this_update.R).
#
#  It combines:
#    - where this update started (Step 1 in 2026, else the previous master file)
#    - the full recall test (script 4): which known documents were found again, moved to
#      another website, not found, or replaced by a newer edition
#    - the results spreadsheet of script 5: every result a person marked Y in 'Relevant? (Y/N)'
#      (the copy sorted by AI if there is one). With INCLUDE_AI_YES <- TRUE, results the AI
#      suggested Y that no person has decided on yet are added too, with the Status
#      "New (AI suggested, not checked)". A person's N always wins: those rows are left out.
#    - numbers taken from the documents (Extracted_stats_<name>.csv), only if someone made that
#      file: it is not one of the standard steps, and the Stats tab is only added when it has rows
#
#  The tabs: README, Websites, All documents (the list the next update reads), three
#  reading views made from it (Still online, No longer found, New and updated), Stats and
#  Updates. Documents are sorted by country (coverage review order) and year, newest first.
#
#  Run it at the end of the update, or any time before to see progress: it is rebuilt from
#  those files each time. Close the master file in Excel first, or it cannot be saved.
# =============================================================================

source("functions/0_load_all.R")

# ---------------- SETTINGS ----------------
INCLUDE_AI_YES <- TRUE   # TRUE = also add results the AI suggested Y that no person has marked yet,
                         #        labelled "New (AI suggested, not checked)"; FALSE = a person's Y only
# ------------------------------------------

NEW_MASTER   <- file.path(STEP4_FOLDER, paste0("Master_", UPDATE_NAME, ".xlsx"))
RECALL_FILE  <- file.path(STEP3_FOLDER, "2_Full recall test", "for script 6 - no need to open", "LATEST_results_all_steps.csv")
if (!file.exists(RECALL_FILE))    # results from before 21 Oct 2026 kept every column in the main table
  RECALL_FILE <- file.path(STEP3_FOLDER, "2_Full recall test", "LATEST_results_table.csv")
update_name  <- as.character(UPDATE_NAME)
this_year    <- as.integer(format(Sys.Date(), "%Y"))
sites        <- read_site_list(include_global = TRUE)
website_of   <- function(link) {            # the listed website a link is on, else its own website
  if (!nzchar(link)) return("")
  row <- site_row_for_link(link, sites)
  if (is.na(row)) host_of(link) else sites$site[row]
}


# ---- 1. Websites -------------------------------------------------------------------------
if (starts_from_master()) {
  websites <- fill_website_blanks(read_master_tab("Websites"))   # the previous list; blank cells filled in
} else {
  first_listed <- ifelse(sites$`In original 2023-24 search?` %in% c("Yes", "Screened 2023 only") |
                         sites$Country == "Global / regional", "2023-24", update_name)
  websites <- data.frame(Region = sites$Region, Country = sites$Country, Name = sites$`Site name / label`,
                         Type = sites$`Site type`, Website = sites$site, Link = sites$Link,
                         Language = sites$Language, `Search this website? (Y/N)` = "Y",
                         `First listed` = first_listed, Notes = "", check.names = FALSE, stringsAsFactors = FALSE)
}
websites <- websites[, WEBSITE_COLUMNS]

# The search used on each website, and a link that runs it in Google. Long searches are run in
# parts (one per line); 'Open in Google' runs the first part. Rebuilt each time from the lists.
search_strings <- read_search_strings()
websites$`Search used on this website (copy into Google)` <- vapply(seq_len(nrow(websites)), function(i) {
  site <- trimws(websites$Website[i])
  if (!grepl(".", site, fixed = TRUE)) return("")
  s <- method_searches_for_site(site, websites$Type[i], language_codes_in(websites$Language[i]),
                                paste0("site", i), search_strings)$searches
  if (nrow(s) == 0) return("")
  paste(unique(google_query(split_searches(s)$words, site)), collapse = "\n")
}, character(1))

# Adds an 'Open in Google' column (a clickable link) right after the column that holds a search.
with_google_link <- function(tab, search_col) {
  if (!search_col %in% names(tab) || nrow(tab) == 0) return(tab)
  pos  <- match(search_col, names(tab))
  link <- google_link(sub("\n.*$", "", tab[[search_col]]))
  cbind(tab[, seq_len(pos), drop = FALSE], `Open in Google` = link, tab[, -seq_len(pos), drop = FALSE])
}


# ---- 2. Documents: start from what was known ----------------------------------------------
empty_documents <- function(n) {
  as.data.frame(setNames(replicate(length(DOCUMENT_COLUMNS), rep("", n), simplify = FALSE), DOCUMENT_COLUMNS),
                check.names = FALSE, stringsAsFactors = FALSE)
}
if (starts_from_master()) {
  documents <- fill_document_blanks(read_master_tab(DOCUMENTS_TAB))   # every row; a blank Status = Not checked
  for (col in setdiff(DOCUMENT_COLUMNS, names(documents))) documents[[col]] <- rep("", nrow(documents))
  documents <- documents[, DOCUMENT_COLUMNS]
  checkable <- documents$Status %in% RECALL_STATUSES   # these are looked for again this update
  documents$Status[checkable] <- STATUS_NOT_CHECKED
  documents$`Found by`[checkable] <- ""
  documents$`Search that found it (copy into Google)`[checkable] <- ""
  documents$`Possibly outdated?`[checkable] <- ""
} else {
  known <- known_documents(sites)
  cols  <- c("country", "document", "year", "about", "link", "site", "organisation", "known_since")
  both  <- rbind(known$no_site[, cols], known$docs[, cols])
  documents <- empty_documents(nrow(both))
  documents$Country <- both$country; documents$Document <- both$document; documents$Year <- both$year
  documents$`What it is about` <- both$about; documents$Link <- both$link; documents$Website <- both$site
  documents$Organisation <- both$organisation; documents$`Known since` <- both$known_since
  documents$Status <- ifelse(nzchar(both$site), STATUS_NOT_CHECKED, STATUS_NO_SITE)
}
documents$`In the list before this update?` <- rep("Y", nrow(documents))
documents$key <- doc_key_of(web_link(documents$Link), documents$Website, documents$Document)


# ---- 3. Documents: what the full recall test found -----------------------------------------
new_editions <- documents[0, ]
if (file.exists(RECALL_FILE)) {
  recall <- read_csv_text(RECALL_FILE)
  if (!"Found in Step A? (method search)" %in% names(recall)) {
    message("The recall results are from older code. Run 4_full_recall_test.R again ",
            "(searches already done are free), then run this script again.")
    recall <- recall[0, ]
  }
  row <- match(recall$`Document key (used by script 6)`, documents$key)
  for (i in which(!is.na(row))) {
    k <- row[i]
    step_a  <- recall$`Found in Step A? (method search)`[i] == "Y"
    step_b  <- recall$`Found in Step B? (narrowing words)`[i] == "Y"
    step_c1 <- recall$`Found in Step C1? (title, own website)`[i] == "Y"
    step_c2 <- recall$`Found in Step C2? (title, whole web)`[i] == "Y"
    link_found <- recall$`Link found`[i]
    documents$`Last checked`[k]       <- update_name
    documents$`Possibly outdated?`[k] <- recall$`Possibly outdated?`[i]

    if (step_a || step_b || step_c1 || step_c2) {
      documents$Status[k] <- STATUS_FOUND
      if ("Google search used" %in% names(recall)) documents$`Search that found it (copy into Google)`[k] <- recall$`Google search used`[i]
      documents$`Found by`[k] <- if (step_a) "Recall test: method search (Step A)" else
                                 if (step_b) "Recall test: narrowing words (Step B)" else
                                 if (step_c1) "Recall test: title search on its website (Step C1)" else
                                 "Recall test: title search on the whole web (Step C2)"
      if (nzchar(recall$`Same document on a new website?`[i])) {        # it has moved
        documents$Status[k] <- STATUS_MOVED
        documents$Notes[k] <- trimws(paste0(documents$Notes[k], " Moved ", update_name,
                                            if (nzchar(documents$Website[k])) paste0(" (was on: ", documents$Website[k], ").") else "."))
        documents$Website[k] <- website_of(link_found)
      }
      if (nzchar(link_found) && norm_url(link_found) != norm_url(documents$Link[k])) {   # remember where it is now
        if (nzchar(documents$Link[k])) {
          documents$Notes[k] <- trimws(paste0(documents$Notes[k], " Link updated ", update_name, " (was: ", documents$Link[k], ")."))
        }
        documents$Link[k] <- link_found
      }
    } else if (startsWith(recall$`Recorded link still works?`[i] %||% "", "Y")) {
      documents$Status[k] <- STATUS_FOUND
      documents$`Found by`[k] <- "Recall test: the recorded link still works (no search found it)"
    } else if (documents$Status[k] != STATUS_NO_SITE) {
      documents$Status[k] <- STATUS_NOT_FOUND
    }

    # a newer edition was seen: it gets its own row, and replaces this one
    newer_link <- recall$`Newer version link`[i]
    if (nzchar(newer_link)) {
      documents$Status[k] <- STATUS_REPLACED
      add <- documents[k, ]
      add$Document <- recall$`Newer version title`[i]
      add$Year <- as.character(latest_year(paste(add$Document, basename(newer_link))))
      add$Year[is.na(add$Year)] <- ""
      add$Link <- newer_link
      add$Status <- STATUS_NEW_EDITION
      add$`Found by` <- "Recall test: newer edition seen on the website"
      add$`Search that found it (copy into Google)` <- ""
      add$`In the list before this update?` <- "N"
      add$`Possibly outdated?` <- ""
      add$`Known since` <- update_name
      add$`PDF saved?` <- ""
      add$Notes <- paste0("Open the link to confirm. Newer edition of: ", documents$Document[k])
      add$key <- doc_key_of(web_link(add$Link), add$Website, add$Document)
      new_editions <- rbind(new_editions, add)
    }
  }
  cat(sprintf("Recall test: %d known documents matched.\n", sum(!is.na(row))))
} else {
  cat("No full recall test results yet (script 4): known documents are marked 'Not checked'.\n")
}
documents <- rbind(documents, new_editions[!new_editions$key %in% documents$key, ])


# ---- 4. Documents: the new ones from the all-countries search (marked Y while screening) --
screened <- read_screened_results(include_ai = INCLUDE_AI_YES)   # marked Y (+ the AI's unchecked Ys)
if (nrow(screened) > 0) {
  link    <- web_link(screened$Link)
  website <- vapply(link, website_of, character(1), USE.NAMES = FALSE)
  website <- ifelse(nzchar(website), website, sub("^.*\\((.*)\\)\\s*$", "\\1", screened$Website))
  title   <- ifelse(nzchar(trimws(screened$Title)), trimws(screened$Title), link)
  saved   <- screened$`Saved file name`
  key     <- doc_key_of(link, website, title)

  # already in the list: note that the all-countries search found it too
  known_row <- match(key, documents$key)
  for (i in which(!is.na(known_row))) {
    k <- known_row[i]
    if (!grepl("all-countries search", documents$`Found by`[k], ignore.case = TRUE))
      documents$`Found by`[k] <- if (nzchar(documents$`Found by`[k]))
        paste(documents$`Found by`[k], "+ all-countries search") else "All-countries search (script 5)"
    if (nzchar(saved[i])) documents$`PDF saved?`[k] <- "Y"
  }

  # new: one row per document (the same document can be found by several searches)
  is_new <- is.na(known_row) & !duplicated(key)
  n_known <- length(unique(known_row[!is.na(known_row)]))
  screened <- screened[is_new, ]; link <- link[is_new]; website <- website[is_new]
  title <- title[is_new]; saved <- saved[is_new]; key <- key[is_new]
  n <- nrow(screened)
  data_year <- trimws(screened$`Year of data (most recent)`)
  new_docs <- empty_documents(n)
  new_docs$Country <- screened$Country; new_docs$Document <- title
  new_docs$Year <- screened$`Year (from title, link or snippet)`
  ai_topics <- if ("AI topics" %in% names(screened)) screened$`AI topics` else rep("", n)
  new_docs$`What it is about` <- ifelse(nzchar(trimws(screened$Topics)), screened$Topics, ai_topics)   # the AI's topics if none were typed
  new_docs$Link <- link; new_docs$Website <- website
  new_docs$Organisation <- trimws(sub("\\s*\\(.*$", "", screened$Website))
  by_ai <- screened$`Decided by` == "AI"
  new_docs$Status <- ifelse(by_ai, STATUS_NEW_AI, STATUS_NEW)
  new_docs$`Found by` <- ifelse(by_ai, "All-countries search (script 5) + AI suggestion (no person has checked it yet)",
                                "All-countries search (script 5) + screening")
  new_docs$`Search that found it (copy into Google)` <- screened$`Google search used (copy into Google)`
  new_docs$`In the list before this update?` <- rep("N", n)
  new_docs$`Known since` <- rep(update_name, n); new_docs$`Last checked` <- rep(update_name, n)
  new_docs$`PDF saved?` <- ifelse(nzchar(saved), "Y", "")
  new_docs$Notes <- trimws(paste(ifelse(by_ai, "To check: the AI suggested this; mark Relevant? Y or N in the results spreadsheet.", ""),
                                  screened$Notes, ifelse(nzchar(data_year), paste0("Year of data: ", data_year, "."), "")))
  new_docs$key <- key
  documents <- rbind(documents, new_docs)
  cat(sprintf("Screening (%s): %d new document(s) added (%d marked Y by a person, %d suggested by the AI and not checked yet), %d already in the list.\n",
              basename(SCREENING_FILE), n, sum(!by_ai), sum(by_ai), n_known))
} else {
  cat("No results marked Y yet in '", basename(SCREENING_FILE), "': no new documents added.\n", sep = "")
}


# ---- 5. Stats: the previous numbers + this update's ----------------------------------------
stats_now <- if (file.exists(STATS_FILE)) read_csv_text(STATS_FILE) else data.frame()
if (nrow(stats_now) > 0) stats_now <- data.frame(Update = update_name, stats_now, check.names = FALSE, stringsAsFactors = FALSE)
stats_tab <- stack_tables(if (starts_from_master()) read_master_tab("Stats") else data.frame(), stats_now)
if (nrow(stats_now) > 0) {             # how many numbers were taken from each document (matched by link)
  source_keys <- vapply(stats_now$`Source: link`, norm_url, character(1), USE.NAMES = FALSE)
  n_rows <- vapply(documents$Link, function(l) if (nzchar(l)) sum(source_keys == norm_url(l)) else 0L,
                   integer(1), USE.NAMES = FALSE)
  documents$`Stats rows`[n_rows > 0] <- as.character(n_rows[n_rows > 0])
}


# ---- 6. Years old, and the order: country (coverage review order), then newest first --------
year_num <- vapply(documents$Year, latest_year, integer(1), USE.NAMES = FALSE)
documents$`Years old` <- ifelse(is.na(year_num), "", as.character(this_year - year_num))
country_order <- unique(c(websites$Country, sort(unique(documents$Country))))
documents <- documents[order(match(documents$Country, country_order), -ifelse(is.na(year_num), 0, year_num)), ]
documents$key <- NULL
documents <- with_google_link(documents, "Search that found it (copy into Google)")
websites  <- with_google_link(websites, "Search used on this website (copy into Google)")
if ("Country" %in% names(stats_tab) && nrow(stats_tab) > 0) {
  stats_tab <- stats_tab[order(match(stats_tab$Country, country_order)), ]
}


# ---- 7. The three reading views ----------------------------------------------------------
view_columns <- c("Country", "Document", "Year", "Years old", "Status", "Found by", "Link", "Website",
                  "Possibly outdated?", "Notes")
known_before <- documents$`In the list before this update?` == "Y"
still_online <- documents[known_before & documents$Status %in% c(STATUS_FOUND, STATUS_MOVED, STATUS_REPLACED), view_columns]
no_longer    <- documents[known_before & documents$Status == STATUS_NOT_FOUND, view_columns]
new_updated  <- documents[!known_before, c("Country", "Document", "Year", "Status", "Found by", "Link", "Website",
                                           "What it is about", "PDF saved?", "Stats rows", "Notes")]


# ---- 8. Updates: one line per update -------------------------------------------------------
recall_line <- ""
summary_file <- file.path(STEP3_FOLDER, "2_Full recall test", "LATEST_summary.txt")
if (file.exists(summary_file)) {
  s <- readLines(summary_file, warn = FALSE, encoding = "UTF-8")
  at <- grep("^All documents searched", s)
  if (length(at)) recall_line <- trimws(paste(s[at[1] + 1], s[at[1] + 2]))
}
this_update <- data.frame(
  Update = update_name, `Master built on` = format(Sys.Date()), By = UPDATED_BY,
  `Started from` = if (starts_from_master()) basename(START_FROM) else "the starting lists (step1)",
  `Websites to search` = sum(toupper(websites$`Search this website? (Y/N)`) != "N"),
  `Known documents checked` = sum(known_before & documents$`Last checked` == update_name),
  `Still online` = nrow(still_online), `No longer found` = nrow(no_longer),
  `New and updated` = nrow(new_updated), `Numbers extracted` = nrow(stats_now),
  `Recall (full recall test)` = recall_line, check.names = FALSE, stringsAsFactors = FALSE)
updates <- if (starts_from_master()) read_master_tab("Updates") else data.frame()
if (nrow(updates) > 0) updates <- updates[updates$Update != update_name, , drop = FALSE]   # rebuilt: replace this update's line
updates <- stack_tables(updates, this_update)


# ---- 9. README ---------------------------------------------------------------------------
readme <- c(
  paste0("GREY LITERATURE SITE SEARCH - MASTER FILE, UPDATE ", update_name),
  paste0("Made by 6_build_master.R on ", format(Sys.Date()), ". Do not rename the tabs or column headings of 'Websites', '",
         DOCUMENTS_TAB, "', 'Stats' and 'Updates': the R code reads them."),
  "This file is the result of this update AND the starting point of the next one:",
  "next time, put this file's path in START_FROM in 0_settings_for_this_update.R.",
  "",
  "WEBSITES          One row per website. The code searches every website marked Y.",
  "                  To add one: add a row (Website = the address without https://, e.g. health.govt.nz).",
  "                  To stop searching one: set 'Search this website? (Y/N)' to N (keep the row as a record).",
  "                  Type decides the list of search terms (input_lists/website_types.csv). Language decides the extra",
  "                  local-language search.",
  "                  Search used on this website = exactly what is typed into Google (one line per part: long searches",
  "                  are run in parts). Open in Google = click to run it (the first part). Both are rebuilt each time.",
  "",
  "ALL DOCUMENTS     One row per document ever found, sorted by country (coverage review order) and year.",
  "                  This is the list the code reads. Status says what happened to it in this update:",
  paste0("                    ", STATUS_FOUND, " - the recall test found it on its website"),
  paste0("                    ", STATUS_MOVED, " - not on its website any more, but found elsewhere (link updated)"),
  paste0("                    ", STATUS_NOT_FOUND, " - not found (removed, or no longer indexed by Google)"),
  paste0("                    ", STATUS_REPLACED, " - a newer edition was seen; it has its own row"),
  paste0("                    ", STATUS_NEW_EDITION, " - a newer edition of a known document"),
  paste0("                    ", STATUS_NEW, " - a new document from this update's all-countries search, marked Y by a person"),
  paste0("                    ", STATUS_NEW_AI, " - the AI suggested it and no person has checked it yet:"),
  "                      mark Relevant? Y or N in the results spreadsheet and run 6_build_master.R again",
  paste0("                    ", STATUS_NOT_CHECKED, " - not looked for in this update"),
  paste0("                    ", STATUS_NO_SITE),
  paste0("                  The next recall test looks for: ", paste(RECALL_STATUSES, collapse = ", "), "."),
  "                  Found by = how this update found it.  In the list before this update? = N for documents new this time.",
  "                  Search that found it = the Google search that found it this update; Open in Google = click to run it.",
  "                  Possibly outdated? = Yes (newer edition found), Likely (5+ years old and not found), Check (one sign only).",
  "",
  "STILL ONLINE      Reading view: known documents found again this update (or moved, or replaced), with their age.",
  "NO LONGER FOUND   Reading view: known documents that could not be found this update, with their age.",
  "NEW AND UPDATED   Reading view: documents new in this update - new documents and newer editions.",
  "                  The three views are rebuilt from 'All documents' each time: make changes in 'All documents'.",
  "",
  "STATS             (only if numbers were taken from documents) one row per number, with its source.",
  "UPDATES           One row per update: who, when, what it started from, and the headline numbers.",
  "",
  "How an update runs: the technical report in docs/.")


# ---- 10. Save the Excel file ---------------------------------------------------------------
wb <- openxlsx::createWorkbook()
heading <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#DCE6F1", wrapText = TRUE, valign = "top")
column_widths <- function(tab) {
  vapply(names(tab), function(col) {
    lengths <- nchar(c(col, head(tab[[col]], 500)))
    min(50, max(10, ceiling(stats::quantile(lengths, 0.9, names = FALSE)) + 2))
  }, numeric(1), USE.NAMES = FALSE)
}
add_tab <- function(name, tab) {
  if (ncol(tab) == 0) tab <- data.frame(Note = "Nothing yet.")
  openxlsx::addWorksheet(wb, name)
  openxlsx::writeData(wb, name, tab, headerStyle = heading, withFilter = TRUE)
  openxlsx::freezePane(wb, name, firstRow = TRUE)
  openxlsx::setColWidths(wb, name, cols = seq_len(ncol(tab)), widths = column_widths(tab))
  for (j in which(names(tab) == "Open in Google")) {         # clickable links
    for (r in which(grepl("^https?://", tab[[j]]))) {
      u <- tab[[j]][r]; names(u) <- "Open in Google"; class(u) <- "hyperlink"
      openxlsx::writeData(wb, name, u, startCol = j, startRow = r + 1)
    }
  }
}
openxlsx::addWorksheet(wb, "README")
openxlsx::writeData(wb, "README", data.frame(x = readme), colNames = FALSE)
openxlsx::setColWidths(wb, "README", cols = 1, widths = 140)
add_tab("Websites", websites)
add_tab(DOCUMENTS_TAB, documents)
add_tab("Still online", still_online)
add_tab("No longer found", no_longer)
add_tab("New and updated", new_updated)
if (nrow(stats_tab) > 0) add_tab("Stats", stats_tab)   # only when numbers were added
add_tab("Updates", updates)

dir.create(STEP4_FOLDER, recursive = TRUE, showWarnings = FALSE)
saved <- tryCatch({ openxlsx::saveWorkbook(wb, NEW_MASTER, overwrite = TRUE); TRUE },
                  error = function(e) { message("Could not save - is the master file open in Excel? Close it and run again."); FALSE })
if (saved) {
  cat(sprintf("\nSaved %s\n", normalizePath(NEW_MASTER)))
  cat(sprintf("  Websites: %d   All documents: %d   Still online: %d   No longer found: %d   New and updated: %d   Numbers: %d\n",
              nrow(websites), nrow(documents), nrow(still_online), nrow(no_longer), nrow(new_updated), nrow(stats_tab)))
  if (nrow(documents) > 0) print(table(documents$Status))
  cat("\nNext update: put this file's path in START_FROM (0_settings_for_this_update.R).\n")
}
