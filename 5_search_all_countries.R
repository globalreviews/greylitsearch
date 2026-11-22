# =============================================================================
#  5. SEARCH ALL COUNTRIES                         needs the paid credit pack
#
#  The real search. Searches every website on the list (2026: the Step 1 country
#  sites plus the global and regional sites such as EUDA, WHO and UNODC; later updates:
#  the Websites tab of last update's master file) and saves every result, so people
#  can look through them for NEW documents.
#
#  No narrowing words here: we don't know yet what we are looking for.
#  Each website is searched with the list of search terms its type gets (input_lists/website_types.csv;
#  in our example health websites get the prison words and prison websites the health words),
#  in English and in the website's own language (strings from script 2).
#
#  Estimated cost of the full run: about 5,600 credits (at most about 15,500).
#  Test first with LIMIT_SITES <- 5.
#
#  Results  results/<update>/All countries search <update> - results.xlsx
#  Then     screen the results (Relevant? Y/N); for each Y save the PDF and fill in Saved file
#           name, Year of data (most recent) and Topics; then run 6_build_master.R.
# =============================================================================

source("functions/0_load_all.R")


# ---------------- SETTINGS ----------------
DRY_RUN     <- TRUE     # TRUE = only show the plan and the cost. Nothing is searched.
LIMIT_SITES <- 0       # 0 = all websites; 5 = only the first 5 (a cheap test)
DEPTH       <- 100     # look as deep as this rank (100 = 10 pages of results)
MAX_CREDITS <- 300     # safety cap - raise it only after buying credits
CHECK_OPENS  <- FALSE    # try to open every result link from this computer (free; a few minutes)
PREVIEW_EN   <- FALSE    # TRUE = add an English preview of each result's title and Google preview (free:
                         #   Wikimedia MinT, then MyMemory; about 1 second per result, saved for next time)
USE_COUNTRY_SETTING <- FALSE  # FALSE = no "search as if from <country>" setting. With it, Google cut
                              # some websites off at 10 results (found in the recall tests).
# ------------------------------------------


# ---- 1. The websites ---------------------------------------------------------------------
sites <- read_site_list(include_global = TRUE)
if (LIMIT_SITES > 0) sites <- head(sites, LIMIT_SITES)


# ---- 2. The searches: English + each of the website's own languages --------------------
strings  <- read_search_strings()
per_site <- lapply(seq_len(nrow(sites)), function(i)
  method_searches_for_site(sites$site[i], sites$`Site type`[i], language_codes_in(sites$Language[i]),
                           paste0("site", i), strings))
all_searches <- do.call(rbind, lapply(seq_len(nrow(sites)), function(i)
  cbind(per_site[[i]]$searches, site_country = sites$Country[i], region = sites$Region[i],
        stringsAsFactors = FALSE)))
all_searches <- split_searches(all_searches)   # long lists of search terms are split so Serper can handle them
english_only <- unique(unlist(lapply(per_site, function(p) p$no_string)))


# ---- 3. The plan and the cost --------------------------------------------------------------
cat(sprintf("\nAll-countries search: %d websites.\n", nrow(sites)))
if (length(english_only) > 0) {
  cat("No translated search string yet for:", paste(english_only, collapse = ", "),
      "- those websites are searched in English only (run 2_translate_search_terms.R).\n")
}
print_cost(all_searches, DEPTH, max_credits = MAX_CREDITS)

if (DRY_RUN) {
  cat("\nDRY_RUN is TRUE, so nothing was searched. Set DRY_RUN <- FALSE and Source again.\n")
} else {

  # ---- 4. Search ---------------------------------------------------------------------------
  r <- run_searches(all_searches, DEPTH, MAX_CREDITS)
  make_update_templates()   # makes this update's results folder, if missing

  # ---- 5. Save every result, the search log and a summary ----------------------------------
  keep <- c("region", "site_country", "site", "label", "words", "rank", "title", "snippet",
            "link", "on_site", "saved_reply_file")
  results <- if (nrow(r$results) > 0) r$results[, keep] else data.frame()
  summary <- c(sprintf("All-countries search, %s (Serper)", format(Sys.time(), "%Y-%m-%d %H:%M")),
               sprintf("Websites: %d   Searches: %d   Results: %d (%d on the searched website)",
                       nrow(sites), nrow(all_searches), nrow(results),
                       if (nrow(results) > 0) sum(results$on_site) else 0),
               sprintf("Credits used for these results: %d (1 per page read, paid in this run or earlier)",
                       if (nrow(r$log) > 0) sum(r$log$status != "error") else 0L),
               sprintf("Credits spent this run: %d (searches already saved are free)", r$credits))

  run_folder <- make_run_folder(STEP4_FOLDER)
  write_csv_excel(results, file.path(run_folder, "all_results.csv"))
  write_csv_excel(r$log, file.path(run_folder, "search_log.csv"))
  writeLines(summary, file.path(run_folder, "summary.txt"), useBytes = TRUE)
  save_code_copy(run_folder)

  # ---- 6. The Excel file to screen: one row per result on the searched website -----------------
  site_no   <- as.integer(sub("^site([0-9]+)-.*$", "\\1", all_searches$label))
  site_info <- function(col, s) sites[[col]][site_no[match(s, all_searches$site)]]
  if (nrow(results) > 0) {
    res <- results[results$on_site, , drop = FALSE]
    res$title   <- clean_text(res$title)      # some websites send text in an old encoding
    res$snippet <- clean_text(res$snippet)
    res$query  <- google_query(res$words, res$site)
    res$key    <- vapply(res$link, norm_url, character(1), USE.NAMES = FALSE)
    res <- res[order(res$key, res$rank), , drop = FALSE]
    found_by <- tapply(res$query, res$key, function(q) paste(unique(q), collapse = "   |   "))
    res <- res[!duplicated(res$key), , drop = FALSE]            # each page once (its best rank)
    # already known? (a document in the starting list / last master file with the same link)
    kd <- known_documents(read_site_list(include_global = TRUE))
    known_links <- unique(vapply(c(kd$docs$recorded_link, kd$no_site$recorded_link), norm_url, character(1)))
    known_links <- known_links[nzchar(known_links)]
    # the year: from the title or file name, else from Google's snippet (e.g. "12 May 2023")
    title_file <- paste(res$title, basename(vapply(res$link, safe_urldecode, character(1), USE.NAMES = FALSE)))
    year_tf    <- vapply(title_file, latest_year, integer(1), USE.NAMES = FALSE)
    year_snip  <- vapply(res$snippet, latest_year, integer(1), USE.NAMES = FALSE)
    res$year   <- ifelse(!is.na(year_tf), year_tf, year_snip)
    # a newer version of the same document among the other results from the same website
    # (similar title, later year in its title or file name - see newer_edition() in match_documents.R)
    rows_by_site <- split(seq_len(nrow(res)), res$site)   # compare only with results from the same website
    res$newer <- vapply(seq_len(nrow(res)), function(i) {
      if (is.na(year_tf[i])) return("")
      others <- setdiff(rows_by_site[[res$site[i]]], i)
      same_site <- res[others, , drop = FALSE]
      n <- newer_edition(same_site, res$title[i], res$link[i], year_tf[i])
      if (is.null(n)) "" else paste0(n$year, ": ", n$link)
    }, character(1))
    # does the link open from this computer? and an English preview of Google's title + snippet
    res$opens <- if (CHECK_OPENS) opens_from_here(res$link) else ""
    res$preview <- ""
    if (PREVIEW_EN) {
      local    <- !grepl("-english", res$label) | grepl("[^ -~]", paste(res$title, res$snippet))
      # each result's language: the language of its search, or (English search) the website's own language
      search_lang <- sub("^.*-", "", sub("#[0-9]+$", "", res$label))
      site_lang   <- vapply(res$site, function(s) c(setdiff(language_codes_in(site_info("Language", s) %||% ""), "en"), "")[1],
                            character(1), USE.NAMES = FALSE)
      from     <- ifelse(search_lang == "english", site_lang, search_lang)
      title_en <- to_english(res$title, local, from); snip_en <- to_english(res$snippet, local, from)
      # in English when translated; otherwise the original words for now (marked), and English next run
      translated <- nzchar(title_en) | nzchar(snip_en)
      res$preview <- ifelse(translated, paste0(title_en, "  -  ", snip_en),
                            paste0("[not translated yet] ", res$title, "  -  ", res$snippet))
    }
    full_search <- vapply(res$site, function(s) paste(unique(google_query(all_searches$words[all_searches$site == s], s)),
                                                      collapse = "   |   "), character(1))
    screen <- data.frame(
      Region                                 = site_info("Region", res$site),
      Country                                = res$site_country,
      Website                                = ifelse(nzchar(site_info("Site name / label", res$site) %||% ""),
                                                      paste0(site_info("Site name / label", res$site), " (", res$site, ")"), res$site),
      `Website type`                         = site_info("Site type", res$site),
      Rank                                   = res$rank,
      `Year (from title, link or snippet)`   = ifelse(is.na(res$year), "", as.character(res$year)),
      Title                                  = res$title,
      `What Google showed`                   = res$snippet,
      `Preview in English`                   = res$preview,
      Link                                   = res$link,
      `Opens from here?`                     = res$opens,
      `Already known?`                       = ifelse(res$key %in% known_links, "Yes - already in the master list", ""),
      `Newer version in this list`           = res$newer,
      `Searched in`                          = ifelse(grepl("-english", res$label), "English", "local language"),
      `Google search used (copy into Google)` = unname(found_by[res$key]),
      `Open that search in Google`           = google_link(res$query),
      `Full general search for this website` = full_search,
      `Relevant? (Y/N)`                      = "",
      `Notes`                                = "",
      check.names = FALSE, stringsAsFactors = FALSE)
    screen <- screen[order(screen$Region, screen$Country, screen$Website, screen$Rank), , drop = FALSE]
  } else screen <- data.frame(Note = "No results")

  # one row per website: what was searched and how much came back
  per_site <- do.call(rbind, lapply(unique(all_searches$site), function(s) {
    lg <- r$log[r$log$site == s, , drop = FALSE]
    data.frame(Region = site_info("Region", s), Country = site_info("Country", s), Website = s,
               `Website type` = site_info("Site type", s),
               `Full general search for this website` = paste(unique(google_query(all_searches$words[all_searches$site == s], s)), collapse = "   |   "),
               `Searches run` = length(unique(lg$label)), `Pages of results read` = nrow(lg),
               `Results on the website` = sum(lg$on_site),
               `Credits used (1 per page read)` = nrow(lg[lg$status != "error", , drop = FALSE]),
               `Credits spent this run` = sum(lg$credits), check.names = FALSE, stringsAsFactors = FALSE)
  }))
  write_results_excel(file.path(STEP4_FOLDER, paste0("All countries search ", UPDATE_NAME, " - results.xlsx")), list(
    `Results to screen` = screen,
    `Websites searched` = per_site,
    `Summary`           = summary,
    `How to read this`  = c(
      "ALL-COUNTRIES SEARCH - every result Google gave for each website's general search (no narrowing words).",
      "",
      "Results to screen tab - one row per page or file found ON the searched website (each page once, at its best rank):",
      "  Rank: 1 = first result on Google.  Title / What Google showed: Google's title and snippet.",
      "  Year: the latest year in the title or file name, else in Google's snippet (blank = no year shown; open it to check).",
      "    Old documents can still be relevant: the reviews use the most recent NATIONAL data, so an old report is",
      "    used when nothing newer exists for that country (note the year).",
      "  Preview in English (only with PREVIEW_EN <- TRUE): Google's title and snippet translated by Wikimedia's",
      "    free translator (MinT), or MyMemory. '[not translated yet]' = no translation yet, so the original words are",
      "    shown; run the script again later and they turn into English (translations are saved). English results",
      "    are shown as they are.",
      "  Opens from here?: whether the link opened from this computer when the script ran. 'Could not open from here'",
      "    usually means the website blocks visitors from abroad or did not answer - try another network (e.g. phone data)",
      "    or note it; the search itself is not affected.",
      "  Already known?: 'Yes' if the link is already in the master file - no need to screen it again.",
      "  Newer version in this list: another result from the same website with a similar title and a later year",
      "    (e.g. 'Annual report 2012' -> 'Annual report 2023'). Only results from this search are compared.",
      "  Google search used: exactly what was typed into Google - click 'Open in Google' to run it.",
      "    Long searches (more than 10 words) and searches with two-word phrases are run in parts, because of limits",
      "    of the search service; this shows the part(s) that found the page. Full general search shows the whole search.",
      "  Relevant? (Y/N) and Notes: for you to fill in while screening. For each Y, save the document as a PDF",
      "    and fill in three columns at the far right (add them if they are not there yet): Saved file name,",
      "    Year of data (most recent) and Topics. 6_build_master.R adds every Y row to the master file.",
      "",
      "Websites searched tab: one row per website - the search, how many results came back, and the credits.",
      "  Credits used: what the searches for this website cost (1 credit per page of 10 results), whether paid",
      "    in this run or an earlier one. Credits spent this run: 0 when the replies were already saved (free).",
      "",
      "Use the filter buttons in the top row, e.g. Already known? = blank, or one country.",
      "Google's results change over time and with location, so a search run today may rank things a little differently.")))
  writeLines(summary, file.path(STEP4_FOLDER, "LATEST_summary.txt"), useBytes = TRUE)
  cat("\n", paste(summary, collapse = "\n"), "\n", sep = "")
}

