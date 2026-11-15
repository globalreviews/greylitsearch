# =============================================================================
# results_table.R  -  the results table (one row per document) and the short summary
# =============================================================================

# "@10" / "@50" / "@100" for a rank found within that depth
recall_level <- function(rank) {
  ifelse(is.na(rank), "",
  ifelse(rank <= 10, "@10", ifelse(rank <= 50, "@50", ifelse(rank <= 100, "@100", paste0("@", rank)))))
}

# Fill in the 'what happened' columns for each document.
#   docs must have the columns:
#     region, country, website_name, site, document, about, year, recorded_link, narrowing_words
#   and the search outcome columns (NA / "" when not found):
#     rank_a, link_a, title_a, lang_a, reply_a   (Step A: method search, no narrowing words)
#     rank_b, link_b, title_b, lang_b, reply_b   (Step B: method search + narrowing words)
#     newer_link, newer_title, newer_year        (a possible newer edition)
#     note
build_results_table <- function(docs, depth, step_b_depth, step_b_name = "+ narrowing words") {
  found_a <- !is.na(docs$rank_a)
  found_b <- !found_a & !is.na(docs$rank_b)
  found   <- found_a | found_b

  strategy <- ifelse(found_a,
    paste0("Method search (no narrowing words), found within ", recall_level(docs$rank_a)),
    ifelse(found_b,
      paste0("Method search to @", depth, ", not found; then ", step_b_name, " '", docs$narrowing_words,
             "', found within ", recall_level(docs$rank_b)),
      ifelse(nzchar(docs$narrowing_words),
        paste0("Method search to @", depth, " and ", step_b_name, " '", docs$narrowing_words,
               "' to @", step_b_depth, ": not found"),
        paste0("Method search to @", depth, ": not found (no narrowing words to try)"))))

  outdated <- outdated_check(docs$year, found, docs$newer_link)

  data.frame(
    `Region`                    = docs$region,
    `Country`                   = docs$country,
    `Website name`              = docs$website_name,
    `Website`                   = docs$site,
    `Document`                  = docs$document,
    `What it is about`          = docs$about,
    `Year`                      = docs$year,
    `Found? (Y/N)`              = ifelse(found, "Y", "N"),
    `Search strategy`           = strategy,
    `Recall level (method search alone)` = ifelse(found_a, recall_level(docs$rank_a), paste0("not in top ", depth)),
    `Rank`                      = ifelse(found_a, docs$rank_a, ifelse(found_b, docs$rank_b, "")),
    `Link found (proof)`        = ifelse(found_a, docs$link_a, ifelse(found_b, docs$link_b, "")),
    `Title as Google showed it` = ifelse(found_a, docs$title_a, ifelse(found_b, docs$title_b, "")),
    `Searched in`               = ifelse(found_a, docs$lang_a, ifelse(found_b, docs$lang_b, "")),
    `Possibly outdated?`        = outdated,
    `Newer version link`        = docs$newer_link,
    `Newer version title`       = docs$newer_title,
    `Link we had on record`     = docs$recorded_link,
    `Narrowing words`           = docs$narrowing_words,
    `Saved reply (proof file)`  = ifelse(found_a, docs$reply_a, ifelse(found_b, docs$reply_b, "")),
    `Notes`                     = docs$note,
    check.names = FALSE, stringsAsFactors = FALSE)
}

# ---------------------------------------------------------------- is the document outdated?

# Documents this many years old (or more) are flagged for a check.
OLD_AFTER_YEARS <- 5

# How sure are we that a document is outdated? Three levels, strongest first. The first
# that applies is shown; the evidence is in the other columns of the same row.
#   "☑ Yes"    a NEWER EDITION was found on the same website (link in 'Newer version link').
#              Proof, not a guess - but a person should still open it and confirm.
#   "☑ Likely" the document is OLD (OLD_AFTER_YEARS or more) AND could not be found at all,
#              not even with narrowing words: probably replaced, moved or taken down.
#   "? Check"  only one warning sign: it is old but still online, OR it is recent but
#              could not be found.
# Being found only WITH narrowing words is not counted: that says the website ranks the
# document low, not that it is out of date.
outdated_check <- function(year_text, found, newer_link) {
  this_year <- as.integer(format(Sys.Date(), "%Y"))
  year <- vapply(year_text, latest_year, integer(1), USE.NAMES = FALSE)
  old  <- !is.na(year) & year <= this_year - OLD_AFTER_YEARS
  age  <- paste0("from ", year, ", ", this_year - year, " years old")
  ifelse(nzchar(newer_link), "☑ Yes - a newer edition was found on the website",
  ifelse(old & !found,       paste0("☑ Likely - ", age, ", and no longer found"),
  ifelse(old,                paste0("? Check - ", age, " (still online)"),
  ifelse(!found,             "? Check - not found: may have moved or been removed", ""))))
}

# Recall numbers for a group of documents, as text: "9/18 (50%)"
share <- function(n, total) sprintf("%d/%d (%.0f%%)", n, total, if (total > 0) 100 * n / total else 0)

summary_lines <- function(table, label) {
  alone <- table$`Recall level (method search alone)`
  n <- nrow(table)
  c(sprintf("%s (%d documents)", label, n),
    sprintf("   Method search alone:  Recall@10 %s   Recall@50 %s   Recall@100 %s",
            share(sum(alone == "@10"), n), share(sum(alone %in% c("@10", "@50")), n),
            share(sum(alone %in% c("@10", "@50", "@100")), n)),
    sprintf("   Found at all (with narrowing words if needed): %s", share(sum(table$`Found? (Y/N)` == "Y"), n)),
    sprintf("   Possibly outdated:  newer edition found %d   likely (old and not found) %d   to check %d",
            sum(startsWith(table$`Possibly outdated?`, "\u2611 Yes")),
            sum(startsWith(table$`Possibly outdated?`, "\u2611 Likely")),
            sum(startsWith(table$`Possibly outdated?`, "?"))))
}

# Pick some columns from results tables and stack them (empty tables are skipped).
#   stack_results(list(A = a$results, B = b$results), KEEP_COLUMNS)  adds a 'step' column A / B
RESULT_COLUMNS <- c("site", "rank", "title", "snippet", "link", "on_site")
KEEP_COLUMNS   <- c("site", "label", "words", "rank", "title", "snippet", "link", "on_site", "saved_reply_file")
stack_results <- function(tables, columns) {
  pieces <- list()
  step_names <- names(tables) %||% rep("", length(tables))
  for (i in seq_along(tables)) {
    t <- tables[[i]]
    if (is.null(t) || nrow(t) == 0) next
    piece <- t[, columns, drop = FALSE]
    name <- step_names[i]
    if (nzchar(name)) piece <- cbind(step = name, piece, stringsAsFactors = FALSE)
    pieces[[length(pieces) + 1]] <- piece
  }
  if (length(pieces) == 0) {
    return(data.frame(site = character(0), rank = integer(0), title = character(0), snippet = character(0),
                      link = character(0), on_site = logical(0), stringsAsFactors = FALSE))
  }
  do.call(rbind, pieces)
}

# Save the table and summary in the run folder AND as LATEST_ copies in the test folder.
save_results <- function(table, summary, run_folder, test_folder, search_log, all_results, latest_csv = TRUE) {
  write_csv_excel(table, file.path(run_folder, "results_table.csv"))
  writeLines(summary, file.path(run_folder, "summary.txt"), useBytes = TRUE)
  if (nrow(search_log))  write_csv_excel(search_log, file.path(run_folder, "search_log.csv"))
  if (nrow(all_results)) write_csv_excel(all_results, file.path(run_folder, "all_search_results.csv"))
  save_code_copy(run_folder)
  if (latest_csv) {
    write_csv_excel(table, file.path(test_folder, "LATEST_results_table.csv"))
    writeLines(summary, file.path(test_folder, "LATEST_summary.txt"), useBytes = TRUE)
  }
  cat("\n", paste(summary, collapse = "\n"), "\n", sep = "")
}

# ---------------------------------------------------------------- the Excel results file

# One Excel file with a tab per table: filters on, top row frozen, links clickable,
# 'Found?' coloured (green Yes / amber Maybe / red No). 'sheets' is a named list of tables;
# a character vector becomes a tab of plain text (e.g. the summary, or how to read the file).
write_results_excel <- function(path, sheets) {
  wb   <- openxlsx::createWorkbook()
  head <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#DCE6F1", wrapText = TRUE,
                                valign = "top", border = "bottom")
  body <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  green <- openxlsx::createStyle(bgFill = "#C6EFCE", fontColour = "#006100")
  amber <- openxlsx::createStyle(bgFill = "#FFEB9C", fontColour = "#9C5700")
  red   <- openxlsx::createStyle(bgFill = "#FFC7CE", fontColour = "#9C0006")
  wide  <- c("Document", "What it is about", "How it was found", "Why not found", "Why this page", "Found?")
  for (name in names(sheets)) {
    x <- sheets[[name]]
    openxlsx::addWorksheet(wb, name)
    if (is.character(x)) {                                   # plain text
      x <- gsub("[\\x{01}-\\x{08}\\x{0B}\\x{0C}\\x{0E}-\\x{1F}]", " ", clean_text(x), perl = TRUE)
      openxlsx::writeData(wb, name, x, colNames = FALSE)
      openxlsx::setColWidths(wb, name, 1, 130)
      next
    }
    x[] <- lapply(x, function(v) {
      v <- clean_text(v)                                     # unreadable characters -> space, NA -> ""
      # hidden control characters (some websites send them) are not allowed in Excel files:
      # Excel would 'repair' the file by deleting all its text
      gsub("[\\x{01}-\\x{08}\\x{0B}\\x{0C}\\x{0E}-\\x{1F}]", " ", v, perl = TRUE)
    })
    n <- nrow(x)
    openxlsx::writeData(wb, name, x, withFilter = TRUE, headerStyle = head)
    openxlsx::freezePane(wb, name, firstRow = TRUE)
    if (n > 0) openxlsx::addStyle(wb, name, body, rows = 2:(n + 1), cols = seq_along(x), gridExpand = TRUE)
    widths <- ifelse(names(x) %in% wide, 45, ifelse(grepl("link|Link|search|master", names(x)), 40, 16))
    openxlsx::setColWidths(wb, name, seq_along(x), widths)
    for (j in seq_along(x)) {                                # clickable links
      is_url <- grepl("^https?://", x[[j]])
      if (!any(is_url)) next
      # write each unbroken run of links in one go (one cell at a time is far too slow for big files)
      runs   <- rle(is_url)
      ends   <- cumsum(runs$lengths)
      starts <- ends - runs$lengths + 1
      for (k in which(runs$values)) {
        idx <- starts[k]:ends[k]
        u <- x[[j]][idx]
        names(u) <- ifelse(startsWith(u, "https://www.google.com/search"), "Open in Google", u)
        class(u) <- "hyperlink"
        openxlsx::writeData(wb, name, u, startCol = j, startRow = idx[1] + 1)
      }
    }
    for (j in which(names(x) == "Found?" | startsWith(names(x), "In top 100") | startsWith(names(x), "In the top 100"))) {
      if (n == 0) next
      rows <- 2:(n + 1)
      openxlsx::conditionalFormatting(wb, name, cols = j, rows = rows, type = "beginsWith", rule = "Yes", style = green)
      openxlsx::conditionalFormatting(wb, name, cols = j, rows = rows, type = "beginsWith", rule = "Maybe", style = amber)
      openxlsx::conditionalFormatting(wb, name, cols = j, rows = rows, type = "beginsWith", rule = "No", style = red)
    }
  }
  ok <- tryCatch({ openxlsx::saveWorkbook(wb, path, overwrite = TRUE); TRUE },
                 error = function(e) { message("Could not save ", basename(path),
                   " - is it open in Excel? Close it and run again. (", conditionMessage(e), ")"); FALSE })
  if (ok) cat("\nOpen: ", normalizePath(path), "\n", sep = "")
}
