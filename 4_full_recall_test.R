# =============================================================================
#  4. FULL RECALL TEST                           costs credits - start small
#
#  Are the documents we already know about still findable?
#  The same test as script 3, but on every known document:
#    2026: the 2023-24 search, the 2025 update and the EUDA/UNAIDS documents (Step 1 lists)
#    later updates: the 'All documents' tab of the previous master file
#  (which one is set by START_FROM in 0_settings_for_this_update.R).
#
#  Each document is searched for on its own website:
#    - with a web link: on the website that link is on, and recognised by the link;
#    - with only a title: on its organisation's website, and recognised by the title;
#    - with neither: only the whole-web title search (Step C2) is possible.
#
#  Step A  the METHOD SEARCH (as in 2023-24 and script 3): the website + its list of search terms
#          (in our example the prison or health words), top 10 -> 50 -> 100 while a document is missing. This gives the recall.
#  Step B  for documents Step A missed: the same search + 1-3 NARROWING WORDS (as in script 3),
#          made from the document's link or title, e.g. "lithuania visit 2024".
#  Step C  (optional) for documents still missing: a TITLE SEARCH, as a person would do it -
#          first on the document's own website, then on the whole web. Tells 'still on its
#          website', 'moved to another website' and 'gone' apart. Not counted in recall.
#  The words are saved in narrowing_words.csv; to use your own narrowing words for a
#  document, see input_lists/full_recall_narrowing_words.csv.
#
#  The results tell each document's status for the next master file (6_build_master.R):
#  found again, not found, or replaced by a newer edition.
#
#  Results  results/<update>/recall tests/2_Full recall test/LATEST_results_table.csv
# =============================================================================

source("functions/0_load_all.R")

# ---------------- SETTINGS ----------------
DRY_RUN        <- TRUE     # TRUE = only show the plan and the cost. Nothing is searched.
LIMIT_SITES    <- 0      # 0 = all websites; 5 = only the first 5 (a cheap test)
ONLY_COUNTRIES <- c()    # e.g. c("Lithuania", "Hungary") to test some countries only
DEPTH          <- 100    # Step A: look as deep as this rank (10, 50 or 100)
STEP_B_DEPTH   <- 10     # Step B: how deep to look in the narrowing-word searches
CHECK_LINKS    <- TRUE   # also open every recorded link to see if it still works (free, a few minutes)
CLICK_THROUGH  <- FALSE  # for documents with a recorded link that no search found: open the website's
                         # pages from its home page to see if a person could click through to the
                         # document (free, no credits; up to 2 minutes per website the first time)
STEP_C         <- TRUE   # also look for documents still missing ANYWHERE on the web, by title
                         # (about 1 credit each; NOT counted in recall - see below)
MAX_CREDITS    <- 3000   # safety cap: the run stops if it reaches this many credits
REDO_CUT_OFF   <- TRUE   # Google's country setting (e.g. "search as if from Hong Kong") cut some
                         # method searches off early - aids.gov.hk stopped at 10 results. TRUE =
                         # search THOSE again without the country setting (only on websites where
                         # a document is still missing). Everything else is reused from the
                         # saved searches, so only the re-searched pages cost credits.
REDO_MAX_CREDITS <- 800  # safety cap for the re-searching
USE_COUNTRY_SETTING <- TRUE   # (leave as TRUE: REDO_CUT_OFF above decides when it is switched off)
# ------------------------------------------

TEST_FOLDER <- file.path(STEP3_FOLDER, "2_Full recall test")
sites <- read_site_list(include_global = TRUE)


# ---- 1. The known documents, and the website to search each one on ----------------------
# (how the website is chosen: known_documents() in functions/master_file.R)
known   <- known_documents(sites, ONLY_COUNTRIES)
docs    <- known$docs
no_site <- known$no_site       # no link and no known website: cannot be searched for
if (nrow(docs) == 0 && nrow(no_site) == 0) {   # added 14 Dec 2026
  stop("There are no known documents in the All documents tab of your master file, so the recall test ",
       "has nothing to check. That is fine for a first search: go on to 5_search_all_countries.R.", call. = FALSE)
}


# ---- 2. The words for Steps B and C ---------------------------------------------------------
# Step B, narrowing words: 1-3 words from the document's link or title (narrowing_words_from_link()
#   in functions/build_searches.R). Your own words in input_lists/full_recall_narrowing_words.csv
#   replace the automatic ones.
# Step C, title words: what a person would type - the whole title (no notes in brackets, plus the
#   year if the title has none), or for the 2025 rows,
#   which hold descriptions rather than titles, the words of the web address (document_search_words()).
docs$narrowing_words <- as.character(mapply(narrowing_words_from_link, docs$link, docs$document, USE.NAMES = FALSE))
docs$title_words     <- as.character(mapply(function(title, link, real, year)
                                              document_search_words(title, link, title_is_real = real, year = year),
                                            docs$document, docs$link, docs$known_since != "2025", docs$year,
                                            USE.NAMES = FALSE))
own_words_file <- file.path(INPUT_FOLDER, "full_recall_narrowing_words.csv")
if (file.exists(own_words_file)) {
  own <- read_csv_text(own_words_file)
  row <- match(docs$doc_key, own$doc_key)
  use <- !is.na(row) & nzchar(own$narrowing_words[row])
  docs$narrowing_words[use] <- own$narrowing_words[row[use]]
  if (any(use)) cat(sprintf("Using your own narrowing words for %d document(s).\n", sum(use)))
}

# Save the list, so you can check the words before spending anything
# (to change one: copy its row into input_lists/full_recall_narrowing_words.csv and edit it).
dir.create(TEST_FOLDER, recursive = TRUE, showWarnings = FALSE)
# (the first 3 columns are in the same order as in full_recall_narrowing_words.csv)
write_csv_excel(data.frame(doc_key = docs$doc_key, document = docs$document, narrowing_words = docs$narrowing_words,
                           title_search_words = docs$title_words, country = docs$country, link = docs$link,
                           stringsAsFactors = FALSE),
                file.path(TEST_FOLDER, "narrowing_words.csv"))
cat(sprintf("Narrowing words and title-search terms for all %d documents saved in narrowing_words.csv\n", nrow(docs)))


# ---- 3. The websites to search -----------------------------------------------------------
# The websites to search, in the order they first appear (LIMIT_SITES keeps the first few).
site_list <- unique(docs$site)
if (LIMIT_SITES > 0) site_list <- head(site_list, LIMIT_SITES)
if (length(site_list) == 0) stop("No documents to look for with these settings - check ONLY_COUNTRIES.")
docs <- docs[docs$site %in% site_list, ]
docs$site_id <- match(docs$site, site_list)


# ---- 4. How each document is recognised in the results ------------------------------------
# By its link(s). Documents known since 2023-24 also by their recorded title (the 2025 rows
# hold short descriptions, not titles). Documents with no link by a similar title.
doc_links <- lapply(seq_len(nrow(docs)), function(k) {
  l <- c(docs$link_web[k], docs$link_pdf[k])
  unique(vapply(l[nzchar(l)], norm_url, character(1), USE.NAMES = FALSE))
})
doc_texts <- lapply(seq_len(nrow(docs)), function(k) {
  if (docs$known_since[k] != "2025" && nchar(docs$document[k]) >= 25) tolower(docs$document[k]) else character(0)
})
doc_titles <- ifelse(docs$title_only, docs$document, "")

# The ORIGIN PAGE - the same method as the gold standard test (script 3): for each document,
# the page on the website that lists it (e.g. the Hong Kong report PDF is listed on
# .../surveillance/off_surreport.html). Found = the document itself OR its origin page.
# The origin pages are in input_lists/known_documents_origins.csv (one row per document).
# Script 4 adds a row for any document not in it yet, filled in from:
#   1. the gold standard (input_lists/gold_standard_origins.csv), for the same file;
#   2. else the web page recorded in the starting list (the page the document was found on);
#   3. else (the recorded link is a PDF or other file): left for you to fill in - meanwhile a page
#      in the same folder as the file, or the folder above, counts automatically;
#   4. else (no web link in the starting list, saved file only): left for you to fill in.
# Rows you edit by hand are kept. None of this comes from the search results, so it is a fair test.
origins_file   <- file.path(INPUT_FOLDER, "known_documents_origins.csv")
ORIGIN_COLUMNS <- c("doc_key", "country", "document", "year", "step1_list", "link_in_step1_master",
                    "origin_page", "origin_match", "why_this_page")
origins <- if (file.exists(origins_file)) read_csv_text(origins_file) else data.frame()
for (col in setdiff(ORIGIN_COLUMNS, names(origins))) origins[[col]] <- rep("", nrow(origins))
new_k <- which(!docs$doc_key %in% origins$doc_key)
if (length(new_k) > 0) {
  if (file.exists(file.path(INPUT_FOLDER, "gold_standard_origins.csv"))) {     # optional
    gold_docs <- read_csv_text(file.path(INPUT_FOLDER, "gold_standard_documents.csv"))
    gold_orig <- read_csv_text(file.path(INPUT_FOLDER, "gold_standard_origins.csv"))
  } else {
    gold_docs <- data.frame(doc_id = character(0), file_name = character(0))
    gold_orig <- data.frame(doc_id = character(0), origin_page = character(0), origin_match = character(0),
                            why_this_page = character(0))
  }
  gold_row  <- match(gold_docs$doc_id[match(docs$file_name[new_k], gold_docs$file_name)], gold_orig$doc_id)
  link      <- docs$recorded_link[new_k]
  is_file   <- grepl(FILE_ENDINGS, sub("[?#].*$", "", link), ignore.case = TRUE)
  from_gold <- !is.na(gold_row) & nzchar(docs$file_name[new_k])
  page      <- !from_gold & nzchar(link) & !is_file
  add <- data.frame(
    doc_key = docs$doc_key[new_k], country = docs$country[new_k], document = docs$document[new_k],
    year = docs$year[new_k], step1_list = docs$Round[new_k],
    link_in_step1_master = ifelse(nzchar(link), link,
                           ifelse(nzchar(docs$file_name[new_k]), paste0("No web link (saved file only: ", docs$file_name[new_k], ")"), "No web link")),
    origin_page  = ifelse(from_gold, gold_orig$origin_page[gold_row], ifelse(page, link, "")),
    origin_match = ifelse(from_gold, gold_orig$origin_match[gold_row],
                   ifelse(page, paste0(vapply(link, norm_url, character(1), USE.NAMES = FALSE), "*"), "")),
    why_this_page = ifelse(from_gold, paste("From the gold standard check (23 Sep 2026):", gold_orig$why_this_page[gold_row]),
                    ifelse(page, "The web page recorded in the starting list",
                    ifelse(is_file, "The recorded link is a file: a page in the same folder or the folder above counts automatically. Add the page that lists it if you find it.",
                           "No web link in the starting list (saved file only). Add the page that lists it if you find it."))),
    stringsAsFactors = FALSE)
  origins <- stack_tables(origins[, ORIGIN_COLUMNS, drop = FALSE], add)
  write_csv_excel(origins, origins_file)
  cat(sprintf("Origin pages: %d new document(s) added to input_lists/known_documents_origins.csv\n", length(new_k)))
}
row_origin <- match(docs$doc_key, origins$doc_key)
docs$origin_page <- ifelse(is.na(row_origin), "", origins$origin_page[row_origin])
docs$origin_why  <- ifelse(is.na(row_origin), "", origins$why_this_page[row_origin])
docs$step1_link  <- ifelse(is.na(row_origin), "", origins$link_in_step1_master[row_origin])
origin_links <- lapply(seq_len(nrow(docs)), function(k)
  c(doc_links[[k]], if (!is.na(row_origin[k])) links_from_cell(origins$origin_match[row_origin[k]])))


# ---- 5. Step A searches: the method search on each website --------------------------------
# A gold-standard website: the hand searches word for word (already saved, so free).
# Any other website: in English, plus its own language if script 2 has made a string for it.
hand_file_g <- file.path(INPUT_FOLDER, "gold_standard_searches.csv")    # optional
hand <- if (file.exists(hand_file_g)) read_csv_text(hand_file_g) else
  data.frame(search_type = character(0), query = character(0))
hand <- hand[startsWith(hand$search_type, "method"), ]
hand$site <- vapply(hand$query, site_in_query, character(1), USE.NAMES = FALSE)
strings  <- read_search_strings()

# the website's own language: the one named most often in the 2025 searches and the site list
main_language <- function(s) {
  codes <- language_codes_in(c(docs$language_2025[docs$site == s], sites$Language[sites$site == s]))
  codes <- codes[codes != "en"]
  if (length(codes) == 0) return(character(0))
  names(sort(table(codes), decreasing = TRUE))[1]
}

searches_for_website <- function(i) {
  s <- site_list[i]
  t <- hand[hand$site == s, ]
  if (nrow(t) > 0) {
    hand_searches <- data.frame(site = s, words = words_without_site(t$query),
                               label = paste0("site", i, "-", sub("method_", "", t$search_type)),
                               country = t$country_code, lang = t$lang, stringsAsFactors = FALSE)
    return(list(searches = hand_searches, no_string = character(0)))
  }
  method_searches_for_site(s, docs$site_type[docs$site == s][1], main_language(s), paste0("site", i), strings)
}
per_site <- lapply(seq_along(site_list), searches_for_website)
method_searches <- do.call(rbind, lapply(seq_along(per_site), function(i) cbind(per_site[[i]]$searches, site_id = i)))
step_a <- split_searches(method_searches)   # long lists of search terms are split so Serper can handle them

site_notes <- vapply(per_site, function(p) if (length(p$no_string) == 0) "" else
  paste0("Searched in English only: no ", paste(p$no_string, collapse = "/"),
         " search string yet (run 2_translate_search_terms.R). "), character(1))
names(site_notes) <- site_list

# the Step A searches that could find document k (the ones on its website)
step_a_labels <- function(k) unique(method_searches$label[method_searches$site_id == docs$site_id[k]])


# ---- 6. Step B searches: the method search + the document's narrowing words -------------
step_b_for_doc <- function(k) {
  m <- method_searches[method_searches$site_id == docs$site_id[k], ]
  if (!nzchar(docs$narrowing_words[k]) || nrow(m) == 0) return(NULL)
  data.frame(site = m$site, words = paste(m$words, docs$narrowing_words[k]),
             label = paste0("doc", k, "-", sub("^site[0-9]+-", "", m$label)),
             country = m$country, lang = m$lang, doc_k = k, stringsAsFactors = FALSE)
}
make_step_b <- function(which_docs) {
  rows <- do.call(rbind, lapply(which_docs, step_b_for_doc))
  if (is.null(rows)) data.frame() else split_searches(rows)
}
step_b_labels <- function(k) unique(paste0("doc", k, "-", sub("^site[0-9]+-", "", step_a_labels(k))))


# ---- 7. The plan and the cost ------------------------------------------------------------
cat("\nWHAT THIS RUN LOOKS FOR (documents we already know, and the website searched for each):\n")
for (i in seq_along(site_list)) {
  cat(sprintf("  Site %d: %s\n", i, site_list[i]))
  d <- docs[docs$site_id == i, ]
  cat(sprintf("      - %s [%s, %s%s]\n          narrowing words (Step B): %s\n",
              substr(d$document, 1, 80), d$country, d$Round,
              ifelse(d$title_only, ", matched by title", ""),
              ifelse(nzchar(d$narrowing_words), d$narrowing_words, "(none)")), sep = "")
}
cat(sprintf("\nDocuments: %d on %d websites (%d recognised by title only).\n",
            nrow(docs), length(site_list), sum(docs$title_only)))
cat(sprintf("Cannot be searched for (no link and no known website): %d\n", nrow(no_site)))
cat(sprintf("Websites searched in English only (no translated string yet): %d\n\n", sum(nzchar(site_notes))))
print_cost(step_a, DEPTH, nrow(make_step_b(seq_len(nrow(docs)))), STEP_B_DEPTH, MAX_CREDITS)
if (REDO_CUT_OFF) cat(sprintf("Re-searching cut-off searches without the country setting: up to %d credits (REDO_MAX_CREDITS).\n", REDO_MAX_CREDITS))
if (STEP_C) cat(sprintf("Step C: up to %d more credits (at most 2 per document still missing at the end).\n",
                        2 * nrow(docs) + nrow(no_site)))

if (DRY_RUN) {
  cat("\nDRY_RUN is TRUE, so nothing was searched. Set DRY_RUN <- FALSE and Source again.\n")
} else {

  # ---- 8. Step A: the method search ------------------------------------------------------
  cat("\nStep A: method searches (no narrowing words)\n")
  site_still_missing_a_doc <- function(results, rows) {     # only these go deeper
    missing <- vapply(seq_len(nrow(docs)), function(k)
      is.null(best_hit(results, step_a_labels(k), doc_links[[k]], doc_texts[[k]], doc_titles[k])), logical(1))
    rows$site_id %in% docs$site_id[missing]
  }
  USE_COUNTRY_SETTING <- TRUE        # as searched before: saved, so free
  a <- run_searches(step_a, DEPTH, MAX_CREDITS, site_still_missing_a_doc)

  # Step A again for the searches Google cut off early (fewer than 10 results on the last page,
  # before rank DEPTH) on websites where a document is still missing: WITHOUT the country setting.
  redo <- step_a[0, ]
  if (REDO_CUT_OFF && nrow(a$log) > 0) {
    last_page <- a$log[a$log$status != "error", ]
    last_page <- last_page[!duplicated(last_page$label, fromLast = TRUE), ]
    cut_off   <- last_page$label[last_page$results < RESULTS_PER_PAGE & last_page$first_rank + 9 < DEPTH]
    redo <- step_a[step_a$label %in% cut_off, , drop = FALSE]
    if (nrow(redo) > 0) redo <- redo[site_still_missing_a_doc(a$results, redo), , drop = FALSE]
  }
  if (nrow(redo) > 0) {
    cat(sprintf("\nStep A again WITHOUT the country setting: %d search(es) Google cut off early (cap %d credits)\n",
                nrow(redo), REDO_MAX_CREDITS))
    USE_COUNTRY_SETTING <- FALSE
    still_missing_both <- function(results, rows) site_still_missing_a_doc(stack_tables(a$results, results), rows)
    a2 <- run_searches(redo, DEPTH, REDO_MAX_CREDITS, still_missing_both)
    USE_COUNTRY_SETTING <- TRUE      # Steps B and C as searched before (saved, so free)
    a <- list(results = stack_tables(a$results, a2$results), log = rbind(a$log, a2$log),
              credits = a$credits + a2$credits)
  }
  MATCH_HOLDING_PAGE <- FALSE   # 'a' = the document itself ...
  docs <- record_hits(docs, a$results, "a", seq_len(nrow(docs)), step_a_labels, doc_links, doc_texts, doc_titles)
  MATCH_HOLDING_PAGE <- TRUE    # ... 'origin' = the document OR the page that lists it
  docs <- record_hits(docs, a$results, "origin", seq_len(nrow(docs)), step_a_labels, origin_links, doc_texts, doc_titles)
  origin_only <- is.na(docs$rank_a) & !is.na(docs$rank_origin)

  # ---- 9. Step B: + narrowing words, for the documents Step A missed ----------------------
  b_docs <- which(is.na(docs$rank_origin))     # not found as the document or the page that lists it
  cat(sprintf("\nStep B: method search + narrowing words for %d document(s)\n", length(b_docs)))
  doc_still_missing <- function(results, rows) vapply(rows$doc_k, function(k)
    is.null(best_hit(results, step_b_labels(k), doc_links[[k]], doc_texts[[k]], doc_titles[k])), logical(1))
  b <- run_searches(make_step_b(b_docs), STEP_B_DEPTH, max(MAX_CREDITS - a$credits, 0), doc_still_missing)
  docs <- record_hits(docs, b$results, "b", b_docs, step_b_labels, doc_links, doc_texts, doc_titles)

  # ---- 10. Step C (optional): a title search, as a person would do it ----------------------
  # Not part of recall. For documents still missing: (1) the title on the document's own website,
  # then (2) for those still missing, the title on the whole web. Tells 'still on its website',
  # 'moved to another website' and 'gone' apart, and shows websites not on our list yet.
  docs[c("c_found", "c_link", "c_title", "c_listed", "c_step", "c_query", "c_rank")] <- ""
  no_site[c("c_found", "c_link", "c_title", "c_listed", "c_step", "c_query", "c_rank")] <- rep(list(character(nrow(no_site))), 7)
  no_site$site <- rep("", nrow(no_site))
  c_run <- list(results = data.frame(), log = data.frame(), credits = 0)
  if (STEP_C) {
    too_general <- function(w) {                                  # e.g. "hiv in prisons 2021"
      m <- length(main_words(w))
      m < 2 || (m == 2 && length(years_in(w)) == 0)                 # 2 words are enough with a year
    }
    words_none  <- as.character(mapply(function(title, year) document_search_words(title, year = year),
                                       no_site$document, no_site$year, USE.NAMES = FALSE))
    still_missing <- which(is.na(docs$rank_origin) & is.na(docs$rank_b))
    general_docs  <- vapply(docs$title_words, too_general, logical(1), USE.NAMES = FALSE)
    general_none  <- vapply(words_none, too_general, logical(1), USE.NAMES = FALSE)
    docs$c_found[still_missing[general_docs[still_missing]]] <- "title too general to check"
    no_site$c_found[general_none] <- "title too general to check"
    todo_docs <- still_missing[!general_docs[still_missing]]
    todo_none <- which(!general_none)
    spent <- a$credits + b$credits
    title_search <- function(sites, words, labels) {
      n <- length(words)                     # paste0("C1-doc", integer(0)) gives "C1-doc", so no
      if (n == 0) labels <- character(0)     # documents to search must give an empty table
      data.frame(site = sites, words = words, label = labels, country = rep("", n), lang = rep("", n),
                 stringsAsFactors = FALSE)
    }

    # (1) on the document's own website
    cat(sprintf("\nStep C1: title search on the document's own website for %d document(s)\n", length(todo_docs)))
    c1 <- run_searches(title_search(docs$site[todo_docs], docs$title_words[todo_docs], paste0("C1-doc", todo_docs)),
                       10, max(MAX_CREDITS - spent, 0))
    docs <- record_found_anywhere(docs, c1$results, todo_docs, function(k) paste0("C1-doc", k),
                                  function(k) doc_links[[k]], sites)
    docs$c_step[todo_docs[docs$c_found[todo_docs] == "Y"]] <- "C1"
    spent <- spent + c1$credits

    # (2) on the whole web, for those still missing (and the documents with no known website)
    todo_web <- todo_docs[docs$c_found[todo_docs] != "Y"]
    cat(sprintf("\nStep C2: title search on the whole web for %d document(s)\n", length(todo_web) + length(todo_none)))
    c2 <- run_searches(title_search(rep("", length(todo_web) + length(todo_none)),
                                    c(docs$title_words[todo_web], words_none[todo_none]),
                                    c(paste0("C2-doc", todo_web), paste0("C2-nosite", todo_none))),
                       10, max(MAX_CREDITS - spent, 0))
    docs    <- record_found_anywhere(docs, c2$results, todo_web, function(k) paste0("C2-doc", k),
                                     function(k) doc_links[[k]], sites)
    no_site <- record_found_anywhere(no_site, c2$results, todo_none, function(k) paste0("C2-nosite", k),
                                     function(k) character(0), sites)
    docs$c_step[todo_web[docs$c_found[todo_web] == "Y"]] <- "C2"
    no_site$c_step[no_site$c_found == "Y"] <- "C2"
    c_run <- list(results = stack_results(list(c1$results, c2$results), KEEP_COLUMNS),
                  log = rbind(c1$log, c2$log), credits = c1$credits + c2$credits)
  }

  # ---- 10b. Do the recorded links still work? (free: no searching) --------------------------
  docs$link_ok <- ""
  if (CHECK_LINKS) {
    cat(sprintf("\nChecking %d recorded links (free) ...\n", sum(nzchar(docs$recorded_link))))
    docs$link_ok <- check_links(docs$recorded_link)
  }

  # ---- 10c. Can a person click through to it? (free: no searching) ------------------------
  docs$click_page <- ""; docs$click_clicks <- ""
  if (CLICK_THROUGH) {
    not_found_yet <- which(is.na(docs$rank_origin) & is.na(docs$rank_b) & docs$c_step == "" &
                           nzchar(docs$recorded_link))
    if (length(not_found_yet) > 0) {
      cat(sprintf("\nClicking through the websites for %d document(s) no search found (free) ...\n", length(not_found_yet)))
      cl <- crawl_for_documents(docs$recorded_link[not_found_yet], docs$site[not_found_yet])
      docs$click_page[not_found_yet] <- cl$page; docs$click_clicks[not_found_yet] <- cl$clicks
    }
  }

  # ---- 11. Possibly outdated? (a newer edition among the results from the same website) ---
  docs <- add_newer_editions(docs, stack_results(list(a$results, b$results), RESULT_COLUMNS))
  # not found by Step A or B? the most likely match among their results (moved link, title
  # shown differently) - for a person to check, not counted as found
  docs <- add_possible_matches(docs, stack_results(list(a$results, b$results), RESULT_COLUMNS),
                               !is.na(docs$rank_origin) | !is.na(docs$rank_b))

  # ---- 12. Notes ---------------------------------------------------------------------------
  docs$note <- paste0(docs$Round, ". ", site_notes[docs$site])
  not_found <- is.na(docs$rank_origin) & is.na(docs$rank_b)
  docs$note[not_found] <- paste0(docs$note[not_found], "Not found: it may have moved, been removed or not be indexed. Check by hand.")

  # ---- 13. The summary (from the detailed table) -------------------------------------------
  detailed <- build_results_table(docs, DEPTH, STEP_B_DEPTH)
  detailed <- data.frame(`Round` = docs$Round, detailed, `Document key` = docs$doc_key, check.names = FALSE)
  summary <- c(sprintf("Full recall test, %s (Serper)", format(Sys.time(), "%Y-%m-%d %H:%M")),
               sprintf("Credits spent this run: %d (searches already saved are free)", a$credits + b$credits + c_run$credits),
               sprintf("Websites searched: %d%s", length(site_list), if (LIMIT_SITES > 0) " (LIMIT_SITES is on: a test run)" else ""),
               sprintf("Documents recognised by title only (no link on record): %d", sum(docs$title_only)),
               sprintf("No link and no known website (only the title search on the whole web is possible): %d", nrow(no_site)), "")
  for (r in unique(docs$Round)) summary <- c(summary, summary_lines(detailed[docs$Round == r, ], r), "")
  summary <- c(summary, summary_lines(detailed, "All documents searched"), "",
    sprintf("Method search, top %d: the document itself %d of %d; the document OR the page that lists it %d of %d",
            DEPTH, sum(!is.na(docs$rank_a)), nrow(docs), sum(!is.na(docs$rank_origin)), nrow(docs)), "")
  if (STEP_C) {
    summary <- c(summary,
      "Title search (the document's title on its own website, then on the whole web) for documents still missing (NOT counted in recall)",
      sprintf("   Still missing after the method search and narrowing words: %d", sum(docs$c_found != "")),
      sprintf("   Title search found it on its own website: %d   on another website: %d (on a website not on our list: %d)",
              sum(docs$c_step == "C1"), sum(docs$c_step == "C2"), sum(docs$c_step == "C2" & startsWith(docs$c_listed, "no - "))),
      sprintf("   Not found by any step: %d   title too general to search: %d", sum(docs$c_found == "N"),
              sum(docs$c_found == "title too general to check")),
      sprintf("   No link and no known website: %d, of which the title search found %d", nrow(no_site), sum(no_site$c_step == "C2")),
      "")
  }
  if (CHECK_LINKS) {
    not_searched_out <- is.na(docs$rank_origin) & is.na(docs$rank_b) & docs$c_step == ""
    summary <- c(summary, "Link check - opening each recorded link directly (free; NOT counted in recall)",
      sprintf("   Recorded links that still work: %d of %d", sum(docs$link_ok == "Y"), sum(nzchar(docs$recorded_link))),
      sprintf("   Not found by any search, but the recorded link still works: %d", sum(not_searched_out & docs$link_ok == "Y")), "")
  }
  summary <- c(summary, sprintf("Settings: DEPTH %d, STEP_B_DEPTH %d, LIMIT_SITES %d, STEP_C %s, CHECK_LINKS %s, REDO_CUT_OFF %s (%d search(es) re-done without the country setting)",
                                DEPTH, STEP_B_DEPTH, LIMIT_SITES, STEP_C, CHECK_LINKS, REDO_CUT_OFF, nrow(redo)))

  # ---- 14. The results table: one row per document, one column per step ---------------------
  yn <- function(x) ifelse(x, "Y", "N")
  rank_words <- function(rank) ifelse(is.na(rank), "n/a",
                                      paste0(sub("@", "top ", recall_level(rank)), " (rank ", rank, ")"))
  step_c_value <- function(found_here, found_before) {     # (one value per document)
    if (!STEP_C) return(ifelse(found_before, "-", "not run"))
    ifelse(found_before, "-", ifelse(docs$c_found == "title too general to check", "title too general", yn(found_here)))
  }
  found_a <- !is.na(docs$rank_origin)   # Step A found the document or the page that lists it
  found_b <- !found_a & !is.na(docs$rank_b)
  found_c1 <- docs$c_step == "C1"
  found_c2 <- docs$c_step == "C2"
  new_site <- found_c2 & !startsWith(docs$c_listed, "yes - the same")
  outdated <- detailed$`Possibly outdated?`
  outdated[(found_c1 | found_c2) & startsWith(outdated, "\u2611 Likely")] <- "? Check - found only by the title search"
  results <- data.frame(
    Round                                    = docs$Round,
    Country                                  = docs$country,
    `Website name`                           = docs$website_name,
    `Website link`                           = paste0("https://", docs$site),
    Document                                 = docs$document,
    `What it is about`                       = docs$about,
    Year                                     = docs$year,
    `Found in Step A? (method search)`       = yn(found_a),
    `Recall rank (Step A)`                   = rank_words(docs$rank_origin),
    `Found in Step B? (narrowing words)`     = ifelse(found_a, "-", ifelse(nzchar(docs$narrowing_words), yn(found_b), "no words")),
    `Found in Step C1? (title, own website)` = step_c_value(found_c1, found_a | found_b),
    `Found in Step C2? (title, whole web)`   = step_c_value(found_c2, found_a | found_b | found_c1),
    `Link found`                             = ifelse(!is.na(docs$rank_a), docs$link_a, ifelse(found_a, docs$link_origin,
                                               ifelse(found_b, docs$link_b, docs$c_link))),
    `Same document on a new website?`        = ifelse(new_site, "\u2611", ""),
    `New website`                            = ifelse(new_site, ifelse(startsWith(docs$c_listed, "no - "),
                                                 paste(sub("^no - ", "", docs$c_listed), "(not on our list)"),
                                                 paste(sub("^yes - ", "", docs$c_listed), "(on our list)")), ""),
    `Possibly outdated?`                     = outdated,
    `Newer version link`                     = docs$newer_link,
    `Newer version title`                    = docs$newer_title,
    `Link we had on record`                  = docs$recorded_link,
    `Recorded link still works?`             = if (CHECK_LINKS) ifelse(nzchar(docs$recorded_link), docs$link_ok, "no link") else "not checked",
    `Document key (used by script 6)`        = docs$doc_key,
    check.names = FALSE, stringsAsFactors = FALSE)

  # the documents with no link and no known website: only Step C2 was possible
  n <- nrow(no_site)
  none_found <- no_site$c_step == "C2"
  none_rows <- data.frame(
    Round = no_site$Round, Country = no_site$country, `Website name` = no_site$organisation,
    `Website link` = rep("", n), Document = no_site$document, `What it is about` = no_site$about, Year = no_site$year,
    `Found in Step A? (method search)` = rep("- (no website)", n), `Recall rank (Step A)` = rep("n/a", n),
    `Found in Step B? (narrowing words)` = rep("- (no website)", n), `Found in Step C1? (title, own website)` = rep("- (no website)", n),
    `Found in Step C2? (title, whole web)` = if (!STEP_C) rep("not run", n) else
                                               ifelse(no_site$c_found == "title too general to check", "title too general", yn(none_found)),
    `Link found` = no_site$c_link,
    `Same document on a new website?` = ifelse(none_found, "\u2611", ""),
    `New website` = ifelse(none_found, ifelse(startsWith(no_site$c_listed, "no - "),
                                              paste(sub("^no - ", "", no_site$c_listed), "(not on our list)"),
                                              paste(sub("^yes - ", "", no_site$c_listed), "(on our list)")), ""),
    `Possibly outdated?` = rep("", n), `Newer version link` = rep("", n), `Newer version title` = rep("", n),
    `Link we had on record` = rep("", n), `Recorded link still works?` = rep("no link", n),
    `Document key (used by script 6)` = no_site$doc_key,
    check.names = FALSE, stringsAsFactors = FALSE)
  results <- rbind(results, none_rows)

  # ---- 14b. The simple table (LATEST_results_table.csv): one row per document --------------
  # In plain words, with the exact Google search that found each document (no "Step A/B/C").
  is_y   <- function(col) results[[col]] == "Y"
  row_d  <- match(results$`Document key (used by script 6)`, docs$doc_key)
  row_n  <- match(results$`Document key (used by script 6)`, no_site$doc_key)
  from_d <- function(col) ifelse(is.na(row_d), NA, docs[[col]][row_d])
  doc_in_top    <- !is.na(from_d("rank_a"))
  origin_in_top <- !doc_in_top & !is.na(from_d("rank_origin"))
  in_top        <- doc_in_top | origin_in_top
  by_b   <- !in_top & is_y("Found in Step B? (narrowing words)")
  by_c1  <- !in_top & !by_b & is_y("Found in Step C1? (title, own website)")
  by_c2  <- !in_top & !by_b & !by_c1 & is_y("Found in Step C2? (title, whole web)")
  c_q    <- ifelse(!is.na(row_d), from_d("c_query"), ifelse(is.na(row_n), "", no_site$c_query[row_n]))
  c_r    <- ifelse(!is.na(row_d), from_d("c_rank"),  ifelse(is.na(row_n), "", no_site$c_rank[row_n]))
  step1_link <- results$`Link we had on record`
  link_state <- results$`Recorded link still works?`
  works      <- startsWith(link_state, "Y")
  broken     <- grepl("error (404|410)", link_state)                  # the page is gone
  unsure     <- startsWith(link_state, "N") & !broken                 # 403, 503, no answer: the website
                                                                      # blocked or ignored the check
  maybe      <- ifelse(is.na(row_d), "", from_d("maybe_link"))
  file_name  <- ifelse(!is.na(row_d), from_d("file_name"), ifelse(is.na(row_n), "", no_site$file_name[row_n]))
  found <- in_top | by_b | by_c1 | by_c2
  query <- ifelse(doc_in_top, from_d("query_a"), ifelse(origin_in_top, from_d("query_origin"),
           ifelse(by_b, from_d("query_b"), ifelse(by_c1 | by_c2, c_q, ""))))
  rank  <- ifelse(doc_in_top, from_d("rank_a"), ifelse(origin_in_top, from_d("rank_origin"),
           ifelse(by_b, from_d("rank_b"), ifelse(by_c1 | by_c2, c_r, NA))))
  link  <- ifelse(doc_in_top, from_d("link_a"), ifelse(origin_in_top, from_d("link_origin"),
           ifelse(by_b, from_d("link_b"), ifelse(by_c1 | by_c2, results$`Link found`, ""))))
  how <- ifelse(doc_in_top,    "The general search (the website's list of search terms) found the document itself",
         ifelse(origin_in_top, "The general search found the page that lists it",
         ifelse(by_b,          "Found only after adding words from its title to the general search",
         ifelse(by_c1,         "Found by searching its title on its own website",
         ifelse(by_c2,         paste0("Found by searching its title on the whole web",
                                      ifelse(nzchar(results$`New website`), paste0(" - now on ", results$`New website`), "")),
         ifelse(nzchar(maybe),  "Not found for sure - a possible match is in 'Link found': check it", ""))))))
  how <- ifelse(nzchar(how) & found, paste0(how, " (rank ", rank, ")"), how)
  # found by clicking through the website by hand (input_lists/known_documents_found_by_hand.csv):
  # NOT recall - the search did not find these - but they are not lost either
  hand_file <- file.path(INPUT_FOLDER, "known_documents_found_by_hand.csv")
  hand_at <- rep("", nrow(results)); hand_how <- rep("", nrow(results))
  if (file.exists(hand_file)) {
    hb <- read_csv_text(hand_file)
    for (i in seq_len(nrow(hb))) {
      hit <- grepl(tolower(hb$link_contains[i]), tolower(step1_link), fixed = TRUE) & !nzchar(hand_at) & !found
      hand_at[hit]  <- hb$found_at[i]
      hand_how[hit] <- paste0("Not found by any search, but reachable by clicking through its website: ", hb$how[i],
                              " (checked by hand, ", hb$checked_on[i], ")")
    }
  }
  # ... or found automatically by clicking through the website (step 10c)
  auto_page   <- ifelse(is.na(row_d), "", from_d("click_page"))
  auto_clicks <- ifelse(is.na(row_d), "", from_d("click_clicks"))
  auto <- !found & !nzchar(hand_at) & nzchar(auto_page)
  hand_at[auto]  <- auto_page[auto]
  hand_how[auto] <- paste0("Not found by any search, but reachable by clicking through its website: ",
                           ifelse(auto_clicks[auto] == "0", "linked from the home page",
                                  paste0(auto_clicks[auto], " click(s) from the home page, on this page: ", auto_page[auto])),
                           " (checked automatically)")
  by_hand <- nzchar(hand_at)
  # Found?: three answers only. The detail goes in 'How it was found', 'Why not found' and 'Note'.
  found_text <- ifelse(found | by_hand, "Yes", ifelse(nzchar(maybe), "Maybe", "No"))
  how_cat <- ifelse(by_hand, "5. By clicking through its website (not a search)",
             ifelse(in_top, "1. General search",
             ifelse(by_b,   "2. General search + words from its title",
             ifelse(by_c1,  "3. Title search on its own website",
             ifelse(by_c2,  "4. Title search on the whole web", "")))))
  why_not <- ifelse(found_text != "No", ifelse(found_text == "Maybe", "Possible match: check the link in 'Link found'", ""),
             ifelse(works, "Still online, but the search missed it",
             ifelse(!nzchar(step1_link), "No link on record: search the title by hand",
             ifelse(broken, "Page no longer online (404)",
                    "Website blocked the automatic check: open the link by hand"))))
  note <- ifelse(origin_in_top & !by_hand, "Found the page that lists the document, not the document itself", "")
  note <- ifelse(found & broken, trimws(paste(note, "The recorded link is broken; the document is at a new link.")), note)
  note <- ifelse(!found & !by_hand & unsure, trimws(paste(note, "The website blocked the automatic link check: the page may well still be there.")), note)
  link  <- ifelse(found, link, ifelse(by_hand, hand_at, maybe))
  how   <- ifelse(by_hand, hand_how, how)
  note  <- ifelse(by_hand, trimws(paste(note, hand_how)), note)
  # remarks from checking documents by hand (input_lists/known_documents_remarks.csv): a row
  # applies when its link_contains text is in the document's recorded link (documents not found only)
  remarks_file <- file.path(INPUT_FOLDER, "known_documents_remarks.csv")
  remark <- rep("", nrow(results))
  if (file.exists(remarks_file)) {
    rm_tab <- read_csv_text(remarks_file)
    for (i in seq_len(nrow(rm_tab))) {
      hit <- grepl(tolower(rm_tab$link_contains[i]), tolower(step1_link), fixed = TRUE) & !nzchar(remark) & !found
      remark[hit] <- paste0(rm_tab$remark[i], " (checked by hand, ", rm_tab$checked_on[i], ")")
    }
    note <- ifelse(nzchar(remark), trimws(paste(note, remark)), note)
  }
  has_site <- nzchar(results$`Website link`)
  from_list <- function(round) ifelse(grepl("EUDA", round), "EUDA / UNAIDS (2023-24)",
                              ifelse(startsWith(round, "2025"), "2025 update",
                              ifelse(startsWith(round, "2023-24"), "2023-24 search", round)))
  host_shown <- sub("^https://", "", results$`Website link`)
  simple <- data.frame(
    Country                                   = results$Country,
    Document                                  = results$Document,
    Year                                      = results$Year,
    `Found?`                                  = found_text,
    `How it was found`                        = how_cat,
    `Found on`                                = ifelse(!(found | by_hand), "", ifelse(by_c2 & nzchar(results$`New website`), results$`New website`,
                                                       vapply(link, function(u) if (nzchar(u)) host_of(u) else "", character(1), USE.NAMES = FALSE))),
    `Why not found`                           = why_not,
    `Link found`                              = link,
    `Link in the starting list`               = ifelse(nzchar(step1_link), step1_link,
                                                ifelse(nzchar(file_name), paste0("NO LINK (saved file only: ", file_name, ")"), "NO LINK")),
    `Recorded link still works?`                = ifelse(!nzchar(step1_link), "", ifelse(works, "Yes",
                                                ifelse(broken, "No - page not found (404)", "Could not check (website blocked the check)"))),
    Note                                      = note,
    # the details, to the right
    Website                                   = ifelse(!has_site, "No known website",
                                                ifelse(!nzchar(results$`Website name`) | results$`Website name` == host_shown, host_shown,
                                                       paste0(results$`Website name`, " (", host_shown, ")"))),
    `From (starting list)`                      = from_list(results$Round),
    `What it is about`                        = results$`What it is about`,
    Rank                                      = ifelse(found & !is.na(rank), as.character(rank), ""),
    `In the top 100 of the general search? (recall)` = ifelse(in_top, "Yes", ifelse(has_site, "No", "No website to search")),
    `Probably outdated?`                      = ifelse(startsWith(results$`Possibly outdated?`, "\u2611"), results$`Possibly outdated?`, ""),
    `New version link`                        = results$`Newer version link`,
    `Google search used (copy into Google)`   = query,
    `Open that search in Google`              = google_link(query),
    `Full general search for this website`    = ifelse(is.na(row_d), "", vapply(ifelse(is.na(row_d), 0L, docs$site_id[row_d]), function(i)
                                                  paste(unique(google_query(method_searches$words[method_searches$site_id == i],
                                                                            method_searches$site[method_searches$site_id == i])), collapse = "   |   "),
                                                  character(1))),
    check.names = FALSE, stringsAsFactors = FALSE)
  # leave out columns that are empty for every document; sort by list, country, document
  simple <- simple[, vapply(simple, function(x) any(nzchar(trimws(as.character(x)))), logical(1)), drop = FALSE]
  simple <- simple[order(match(simple$`Found?`, c("No", "Maybe", "Yes")), simple$Country, simple$Document), , drop = FALSE]
  rank_shown <- ifelse(found, as.character(rank), ""); link_shown <- link

  # ---- 15. The documents not found by any step, and why ------------------------------------
  found_any <- results$`Found in Step A? (method search)` == "Y" | results$`Found in Step B? (narrowing words)` == "Y" |
               results$`Found in Step C1? (title, own website)` == "Y" | results$`Found in Step C2? (title, whole web)` == "Y"
  missing <- results[!found_any, ]
  no_website <- !nzchar(missing$`Website link`)
  general    <- missing$`Found in Step C2? (title, whole web)` == "title too general" |
                missing$`Found in Step C1? (title, own website)` == "title too general"
  link_ok <- startsWith(missing$`Recorded link still works?`, "Y")
  missing$`Why not found` <- ifelse(link_ok, "STILL ONLINE: the recorded link works, but no search found it (Google does not show it for these searches)",
    ifelse(no_website & general, "No link and no known website, and the title is too general to search for",
    ifelse(no_website, "No link and no known website; a title search of the whole web did not find it either",
    ifelse(general, "Not found by the method search or narrowing words; the title is too general for a title search",
    ifelse(!STEP_C, "Not found by the method search or narrowing words (title search not run)",
    "Not found by any search (method, narrowing words, title on its website and on the whole web), and the recorded link does not work or there is none: probably removed")))))
  # a newer edition seen on the same website: worth checking - the old one may simply have been replaced
  missing$`Newer version identified? (check)` <- ifelse(nzchar(missing$`Newer version link`), "\u2611 check", "")
  row_doc <- match(missing$`Document key (used by script 6)`, docs$doc_key)
  missing$`Possible match (check by hand)` <- ifelse(is.na(row_doc), "", docs$maybe_link[row_doc])
  missing$`Possible match title`           <- ifelse(is.na(row_doc), "", docs$maybe_title[row_doc])
  row_res <- match(missing$`Document key (used by script 6)`, results$`Document key (used by script 6)`)
  missing$`Found by clicking through the website` <- ifelse(is.na(row_res), "", hand_at[row_res])
  missing <- missing[, c("Round", "Country", "Website name", "Website link", "Document", "Year",
                         "Link we had on record", "Recorded link still works?",
                         "Newer version link", "Newer version title",
                         "Possible match (check by hand)", "Possible match title",
                         "Found by clicking through the website", "Why not found")]

  missing <- missing[, vapply(missing, function(x) any(nzchar(trimws(as.character(x)))), logical(1)), drop = FALSE]

  # ---- 16. Save -------------------------------------------------------------------------------
  run_folder <- make_run_folder(TEST_FOLDER)
  write_csv_excel(detailed, file.path(run_folder, "results_table_detailed.csv"))   # every column, for checking
  write_csv_excel(missing, file.path(run_folder, "not_found.csv"))
  # ---- 14c. The updated known documents (like Gold_standard_updated.csv) -------------------
  # For each document: the link in the starting list and the updated link the test looks for
  # (its origin page), from input_lists/known_documents_origins.csv. Not from the search results.
  updated <- data.frame(
    Country                                  = docs$country,
    Website                                  = paste0(docs$website_name, " (", docs$site, ")"),
    Document                                 = docs$document,
    Year                                     = docs$year,
    `From (starting list)`                     = ifelse(grepl("EUDA", docs$Round), "EUDA / UNAIDS (2023-24)",
                                               ifelse(startsWith(docs$Round, "2025"), "2025 update", "2023-24 search")),
    `Link in the starting list`              = docs$step1_link,
    `Updated link (origin page)`             = docs$origin_page,
    `Why this page`                          = docs$origin_why,
    check.names = FALSE, stringsAsFactors = FALSE)
  write_csv_excel(updated, file.path(run_folder, "known_documents_updated.csv"))

  # every step's column, for the master file (6_build_master.R reads this one)
  dir.create(file.path(TEST_FOLDER, "for script 6 - no need to open"), showWarnings = FALSE)
  results$`Google search used` <- query        # the search that found it (script 6 shows it with an 'Open in Google' link)
  write_csv_excel(results, file.path(TEST_FOLDER, "for script 6 - no need to open", "LATEST_results_all_steps.csv"))
  save_results(simple, summary, run_folder, TEST_FOLDER, rbind(a$log, b$log, c_run$log),
               stack_results(list(A = a$results, B = b$results, C = c_run$results), KEEP_COLUMNS), latest_csv = FALSE)
  write_results_excel(file.path(TEST_FOLDER, "Full recall test - results.xlsx"), list(
    `Results`                      = simple,
    `Not found`                    = missing,
    `Origin pages`                 = updated[order(updated$`From (starting list)`, updated$Country), , drop = FALSE],
    `Summary`                      = summary,
    `How to read this`             = c(
      "FULL RECALL TEST - can the automated search find the documents we already know (from the master file or the starting list)?",
      "",
      "Results tab - one row per known document. Documents not found come first.",
      "  Found?: Yes (green) / Maybe (amber): a possible match, check it / No (red).",
      "  How it was found (Yes rows): 1. General search  2. General search + words from its title",
      "    3. Title search on its own website  4. Title search on the whole web",
      "    5. By clicking through its website (not a search). 'Found on' = the website it was found on.",
      "  Why not found (No rows): Still online, but the search missed it / Website blocked the automatic check:",
      "    open the link by hand / Page no longer online (404) / No link on record: search the title by hand.",
      "  Link in the starting list: the link recorded there, or NO LINK (the document was only saved as a file).",
      "  Recorded link still works?: Yes / No - page not found (404) / Could not check (the website blocked the",
      "    automatic check - the page may well still be there; open it to see).",
      "  Note: anything else worth knowing, e.g. the search found the page that lists the document.",
      "  The columns from Website onwards are details: the rank (1 = first result on Google), the searches used, etc.",
      "  Full general search for this website: the whole search for the website (English | local language).",
      "  Google search used: exactly what was typed into Google - copy it, or click 'Open in Google' to run it.",
      "    Long searches (more than 10 words in the OR list) and searches with two-word phrases are run in parts",
      "    (each phrase on its own, e.g. výkon trestu), because of limits of the search service; this shows the",
      "    part that found the document. The site counts as found if any part has it in its top 100.",
      "    The general search = the list of search terms each website gets (input_lists/website_types.csv), in English and",
      "    the website's own language, e.g. (prison OR criminal OR ... OR custody) site:aids.gov.hk in our example.",
      "    If that did not find it: words from the document's title were added, then the title was searched on its",
      "    own website, then on the whole web.",
      "  In the top 100 of the general search? (recall): the number used for recall in the report.",
      "  Probably outdated?: a newer edition was seen on the website, or the document is old and no longer found.",
      "",
      "  From (starting list): 2023-24 search / EUDA / UNAIDS (2023-24) / 2025 update - filter on it to see one list.",
      "",
      "Not found tab: the documents no search found, with more detail on why - whether the recorded link still works, a newer",
      "  version or a possible match if one was seen. Add your own remarks as Excel comments.",
      "",
      "Origin pages tab: for each document, the page on its website that lists it (its 'origin page') and why.",
      "  To add an origin page you find by hand: input_lists/known_documents_origins.csv.",
      "",
      "Use the filter buttons in the top row, e.g. Found? = No, or one country.",
      "Google's results change over time and with location, so a search run today may rank things a little differently.")))
}

