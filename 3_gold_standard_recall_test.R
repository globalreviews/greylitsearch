# =============================================================================
#  3. GOLD STANDARD RECALL TEST                  optional
#
#  Optional. Can the automated search find a small set of documents someone found by hand
#  (a "gold standard")? Our worked example: 21 documents on 16 websites.
#
#  Step A  Search each website the normal way (the 2023-24 "method search").
#          Look at the top 10 results; only while a document is still missing,
#          go on to the top 50, then the top 100.
#  Step B  For any document still missing: search again with a few extra words
#          about that document ("narrowing words", e.g. "surveillance 2021").
#
#  Uses     input_lists/gold_standard_documents.csv   the 21 documents
#           input_lists/gold_standard_searches.csv    the searches done by hand
#  Results  results/<update>/recall tests/1_Gold standard recall test/LATEST_results_table.csv
# =============================================================================

source("functions/0_load_all.R")
if (starts_from_master() || !file.exists(file.path(INPUT_FOLDER, "gold_standard_documents.csv"))) {
  stop("This optional test is set up for the worked example only (START_FROM <- \"step1\"). ",
       "For your own search, 4_full_recall_test.R checks whether the documents in your master file are found.")
}

# ---------------- SETTINGS ----------------
DRY_RUN      <- TRUE        # TRUE = only show the plan and the cost. Nothing is searched.
DEPTH        <- 100        # Step A: look as deep as this rank (10, 50 or 100)
STEP_B_DEPTH <- 100        # Step B: the same, for the searches with narrowing words
MAX_CREDITS  <- 600        # safety cap: the run stops if it reaches this many credits
STEP_B_FOR   <- "none"     # "missed" = Step B only for documents Step A missed; "all" = every one;
                           # "none" = switch Step B off (method search only)
USE_COUNTRY_SETTING <- FALSE  # FALSE = search without Google's country/language setting
                              # (with it, aids.gov.hk stopped at 10 results). Costs new credits once.
# ------------------------------------------

TEST_FOLDER <- file.path(STEP3_FOLDER, "1_Gold standard recall test")


# ---- 1. The 21 documents, and how to recognise each one ---------------------------------
docs      <- read_csv_text(file.path(INPUT_FOLDER, "gold_standard_documents.csv"))
doc_links <- lapply(docs$target_urls, links_from_cell)   # its known web links
doc_texts <- lapply(docs$target_text, texts_from_cell)   # words that only its title contains
# Where each document comes from: the ORIGIN PAGE on the website that links to it (e.g. the
# Hong Kong report PDF is listed on .../surveillance/off_surreport.html). From the hand check of
# 23 Sep 2026: input_lists/gold_standard_origins.csv. If the document itself is not in the
# top 100, the test checks whether its origin page is.
origins <- read_csv_text(file.path(INPUT_FOLDER, "gold_standard_origins.csv"))
row_origin       <- match(docs$doc_id, origins$doc_id)
docs$origin_page   <- ifelse(is.na(row_origin), "", origins$origin_page[row_origin])
docs$origin_why    <- ifelse(is.na(row_origin), "", origins$why_this_page[row_origin])
docs$document_link <- ifelse(is.na(row_origin), "", origins$document_link[row_origin])
origin_links     <- lapply(ifelse(is.na(row_origin), "", origins$origin_match[row_origin]), links_from_cell)
no_texts         <- replicate(nrow(docs), character(0), simplify = FALSE)
MATCH_HOLDING_PAGE <- FALSE   # 'document found' means the file itself; the origin page is a separate column


# ---- 2. Describe each document for the results table ------------------------------------
# Region from the Step 1 site list; 'what it is about' and the year from Step 1 'Documents found'.
hand      <- read_csv_text(file.path(INPUT_FOLDER, "gold_standard_searches.csv"))
sites    <- read_site_list()
recorded <- read_csv_text(file.path(STEP1_FOLDER, "csv", "documents_found.csv"))

row_site <- vapply(paste0("https://", docs$site, "/"), site_row_for_link, integer(1), sites = sites, USE.NAMES = FALSE)
row_hand  <- match(docs$site_no, hand$site_no)
row_rec  <- match(docs$file_name, recorded$`File name`)
row_rec[!nzchar(docs$file_name)] <- NA

docs$region       <- ifelse(is.na(row_site), "", sites$Region[row_site])
docs$country      <- hand$country[row_hand]
docs$website_name <- hand$organisation[row_hand]
docs$about        <- ifelse(is.na(row_rec), "", recorded$Notes[row_rec])
docs$year         <- ifelse(is.na(row_rec), "", recorded$Year[row_rec])

# no recorded year: take it from the title ("... 2021 Update" -> 2021)
no_year <- is.na(docs$year) | !nzchar(docs$year) | docs$year == "NA"
docs$year[no_year] <- vapply(docs$document[no_year], function(d) as.character(latest_year(d)), character(1))
docs$year[is.na(docs$year)] <- ""

# the link we had on record (the first known link, unless it is a * pattern)
first_link <- function(cell) {
  first <- trimws(strsplit(cell, "|", fixed = TRUE)[[1]])[1]
  if (is.na(first) || grepl("*", first, fixed = TRUE)) "" else paste0("https://", first)
}
docs$recorded_link   <- vapply(docs$target_urls, first_link, character(1), USE.NAMES = FALSE)
docs$narrowing_words <- trimws(paste(docs$narrowing_en, docs$narrowing_local))


# ---- 3. Step A searches: the hand method searches, word for word ----------------------------
method <- hand[startsWith(hand$search_type, "method"), ]
method_searches <- data.frame(
  site        = vapply(method$query, site_in_query, character(1), USE.NAMES = FALSE),
  words       = words_without_site(method$query),
  label       = paste0(method$site_no, "-", method$search_type),
  country     = method$country_code,
  lang        = method$lang,
  site_no     = method$site_no,
  search_type = method$search_type,
  stringsAsFactors = FALSE)
step_a <- split_searches(method_searches)   # long lists of search terms are split so Serper can handle them

# the Step A searches that could find document k (the ones on its website)
step_a_labels <- function(k) unique(method_searches$label[method_searches$site_no == docs$site_no[k]])


# ---- 4. Step B searches: the hand method search + the document's narrowing words ------------
step_b_for_doc <- function(k) {
  m <- method_searches[method_searches$site_no == docs$site_no[k] &
                       method_searches$search_type %in% c("method_english", "method_local"), ]
  m <- m[!duplicated(m$search_type), ]
  narrowing <- ifelse(m$search_type == "method_english", docs$narrowing_en[k], docs$narrowing_local[k])
  keep <- nzchar(narrowing)
  if (!any(keep)) return(NULL)
  m <- m[keep, ]
  data.frame(site = m$site, words = paste(m$words, narrowing[keep]),
             label = paste0("doc", docs$doc_id[k], "-", sub("method_", "", m$search_type)),
             country = m$country, lang = m$lang, doc_k = k, stringsAsFactors = FALSE)
}
make_step_b <- function(which_docs) {
  rows <- do.call(rbind, lapply(which_docs, step_b_for_doc))
  if (is.null(rows)) data.frame() else split_searches(rows)
}
step_b_labels <- function(k) paste0("doc", docs$doc_id[k], c("-english", "-local"))


# ---- 5. The plan and the cost --------------------------------------------------------------
cat(sprintf("\nGold-standard recall test: %d documents on %d websites.\n",
            nrow(docs), length(unique(step_a$site))))
print_cost(step_a, DEPTH, nrow(make_step_b(seq_len(nrow(docs)))), STEP_B_DEPTH, MAX_CREDITS)

if (DRY_RUN) {
  cat("\nDRY_RUN is TRUE, so nothing was searched. Set DRY_RUN <- FALSE and Source again.\n")
} else {

  # ---- 6. Step A: the method search ------------------------------------------------------
  cat("\nStep A: method searches (no narrowing words)\n")
  site_still_missing_a_doc <- function(results, rows) {     # only these go deeper
    missing <- vapply(seq_len(nrow(docs)), function(k)
      is.null(best_hit(results, step_a_labels(k), doc_links[[k]], doc_texts[[k]])), logical(1))
    rows$site_no %in% docs$site_no[missing]
  }
  a <- run_searches(step_a, DEPTH, MAX_CREDITS, site_still_missing_a_doc)
  docs <- record_hits(docs, a$results, "a", seq_len(nrow(docs)), step_a_labels, doc_links, doc_texts)
  docs <- record_hits(docs, a$results, "origin", seq_len(nrow(docs)), step_a_labels, origin_links, no_texts)

  # ---- 7. Step B: + narrowing words, for the documents Step A missed ----------------------
  b_docs <- if (STEP_B_FOR == "all") seq_len(nrow(docs)) else if (STEP_B_FOR == "none") integer(0) else which(is.na(docs$rank_a))
  cat(sprintf("\nStep B: method search + narrowing words for %d document(s)\n", length(b_docs)))
  doc_still_missing <- function(results, rows) vapply(rows$doc_k, function(k)
    is.null(best_hit(results, step_b_labels(k), doc_links[[k]], doc_texts[[k]])), logical(1))
  b <- run_searches(make_step_b(b_docs), STEP_B_DEPTH, max(MAX_CREDITS - a$credits, 0), doc_still_missing)
  docs <- record_hits(docs, b$results, "b", b_docs, step_b_labels, doc_links, doc_texts)

  # ---- 8. Possibly outdated? (a newer edition among the results from the same website) ----
  docs <- add_newer_editions(docs, stack_results(list(a$results, b$results), RESULT_COLUMNS))
  # not found? the most likely match among the results (moved link, title shown differently)
  docs <- add_possible_matches(docs, a$results, !is.na(docs$rank_a) | !is.na(docs$rank_origin))

  # ---- 9. Notes ---------------------------------------------------------------------------
  docs$note <- rep("", nrow(docs))
  not_found <- is.na(docs$rank_a) & is.na(docs$rank_b)
  docs$note[not_found] <- paste0(docs$note[not_found],
    "Not found even with narrowing words: it may have moved, been removed, or not be indexed by Google. Check by hand.")

  # ---- 10. Save the table and the summary -------------------------------------------------
  table <- build_results_table(docs, DEPTH, STEP_B_DEPTH)
  summary <- c(sprintf("Gold-standard recall test, %s (Serper)", format(Sys.time(), "%Y-%m-%d %H:%M")),
               sprintf("Credits spent this run: %d (searches already saved are free)", a$credits + b$credits), "",
               summary_lines(table, sprintf("Gold standard (%d documents, from the check document of 23 Sep 2026)", nrow(docs))), "",
               "Method search alone (no narrowing words), top 100:",
               sprintf("   The document itself:                         %d/%d", sum(!is.na(docs$rank_a)), nrow(docs)),
               sprintf("   The updated gold standard (document OR origin page): %d/%d", sum(!is.na(docs$rank_a) | !is.na(docs$rank_origin)), nrow(docs)), "",
               sprintf("Settings: DEPTH %d, STEP_B_DEPTH %d, STEP_B_FOR %s, USE_COUNTRY_SETTING %s", DEPTH, STEP_B_DEPTH, STEP_B_FOR, USE_COUNTRY_SETTING))
  # FILE 1: the updated gold standard - for each document, the link the test now looks for:
  # its origin page (the page on the website that links to it), or the document itself.
  updated <- data.frame(
    `Country`                                  = docs$country,
    `Website`                                  = paste0(docs$website_name, " (", docs$site, ")"),
    `Document`                                 = docs$document,
    `Year`                                     = docs$year,
    `Link in the check document (23 Sep 2026)` = docs$document_link,
    `Updated gold standard link (origin page)` = docs$origin_page,
    `Why this page`                            = docs$origin_why,
    check.names = FALSE, stringsAsFactors = FALSE)

  # FILE 2 (LATEST_results_table.csv): is each updated gold standard link in the top 100 of
  # the method search (no narrowing words)? Either the document or its origin page counts.
  rank_doc    <- ifelse(is.na(docs$rank_a), Inf, docs$rank_a)
  rank_origin <- ifelse(is.na(docs$rank_origin), Inf, docs$rank_origin)
  use_origin  <- rank_origin < rank_doc
  found       <- is.finite(pmin(rank_doc, rank_origin))
  simple <- data.frame(
    `Country`                                  = docs$country,
    `Website`                                  = paste0(docs$website_name, " (", docs$site, ")"),
    `Document`                                 = docs$document,
    `Year`                                     = docs$year,
    `Updated gold standard link (origin page)` = docs$origin_page,
    `In top 100? (method search, no narrowing words)` = ifelse(found, "Yes", "No"),
    `Rank`                                     = ifelse(found, pmin(rank_doc, rank_origin), ""),
    `Link found`                               = ifelse(!found, "", ifelse(use_origin, docs$link_origin, docs$link_a)),
    `Found as`                                 = ifelse(!found, "", ifelse(use_origin, "origin page", "the document itself")),
    `Full general search for this website`     = vapply(docs$site_no, function(s) paste(method$query[method$site_no == s], collapse = "   |   "), character(1)),
    `Google search used (copy into Google)`    = ifelse(!found, "", ifelse(use_origin, docs$query_origin, docs$query_a)),
    `Open that search in Google`               = google_link(ifelse(!found, "", ifelse(use_origin, docs$query_origin, docs$query_a))),
    `If not found: possible match (check by hand)` = docs$maybe_link,
    `Possible match title`                     = docs$maybe_title,
    `Possible match rank`                      = docs$maybe_rank,
    `Probably outdated?`                       = ifelse(startsWith(table$`Possibly outdated?`, "\u2611"), table$`Possibly outdated?`, ""),   # only Yes / Likely (the "? Check" notes stay in the detailed table)
    `New version link`                         = table$`Newer version link`,
    check.names = FALSE, stringsAsFactors = FALSE)
  # leave out columns that are empty for every document (e.g. no possible matches this run)
  simple <- simple[, vapply(simple, function(x) any(nzchar(trimws(as.character(x)))), logical(1)), drop = FALSE]
  run_folder <- make_run_folder(TEST_FOLDER)
  write_csv_excel(table, file.path(run_folder, "results_table_detailed.csv"))   # every column, for checking
  write_csv_excel(updated, file.path(run_folder, "gold_standard_updated.csv"))
  save_results(simple, summary, run_folder, TEST_FOLDER, rbind(a$log, b$log),
               stack_results(list(A = a$results, B = b$results), KEEP_COLUMNS), latest_csv = FALSE)
  write_results_excel(file.path(TEST_FOLDER, "Gold standard recall test - results.xlsx"), list(
    `Results`               = simple,
    `Updated gold standard` = updated,
    `Summary`               = summary,
    `How to read this`      = c(
      "GOLD STANDARD RECALL TEST - can the automated search find the documents in the gold standard (found by hand)?",
      "",
      "Updated gold standard tab: each document, the link in the check document, and the link the test looks for -",
      "  its ORIGIN PAGE = the page on the website that lists it (e.g. Hong Kong: the surveillance reports page,",
      "  not the PDF). Edit input_lists/gold_standard_origins.csv to change one.",
      "",
      "Results tab: is the document, or its origin page, in the top 100 of the general search (no narrowing words)?",
      "  Rank: 1 = first result on Google. Found as: the document itself, or its origin page.",
      "  Google search used: exactly what was typed into Google - copy it, or click 'Open in Google' to run it.",
      "",
      "Google's results change over time and with location, so a search run today may rank things a little differently.")))
}

