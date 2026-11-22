# =============================================================================
#  1. CHECK SETUP                                                       free
#
#  Run this first, and again any time something seems wrong.
#  It installs the R packages, checks your Serper key is saved (without showing
#  it), and tests the code on examples we already know the answers to.
#
#  Every line should say PASS. If one says FAIL, send the output to whoever
#  looks after the code.
# =============================================================================

LIVE_TEST <- FALSE   # TRUE = also run 1 real search (1 credit) to prove the key works

# ---- 1. Packages --------------------------------------------------------------------------
needed  <- c("httr2", "jsonlite", "readr", "openssl", "openxlsx")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) install.packages(missing)

source("functions/0_load_all.R")

n_failed <- 0
check <- function(what, ok) {
  cat(sprintf("%-4s %s\n", if (isTRUE(ok)) "PASS" else "FAIL", what))
  if (!isTRUE(ok)) n_failed <<- n_failed + 1
}

# ---- 2. Key and this update's settings --------------------------------------------------
cat("\nKey and settings:\n")
check("SERPER_API_KEY is set (in ~/.Renviron)", nzchar(Sys.getenv("SERPER_API_KEY")))
cat(sprintf("     Update %s, by %s, starting from: %s\n", UPDATE_NAME, UPDATED_BY,
            if (starts_from_master()) START_FROM else "the starting lists of the worked example (examples/prison-health-2026)"))
if (starts_from_master()) {
  check("the starting master file exists (START_FROM)", file.exists(START_FROM))
  if (!file.exists(START_FROM)) {
    cat("     Not found:", START_FROM, "\n     Check the spelling and the folder in 0_settings_for_this_update.R",
        "(the path starts from the folder with GreyLitSearch.Rproj; use / not \\).\n")
  } else check("its Websites tab can be read", nrow(read_site_list()) > 0)
}

# ---- 3. Cleaning web links -----------------------------------------------------------------
cat("\nCleaning web links:\n")
check("https://www.health.govt.nz/ -> health.govt.nz", normalise_site("https://www.health.govt.nz/") == "health.govt.nz")
check("a section of a big site is kept (gov.br/senappen)", normalise_site("https://www.gov.br/senappen/") == "gov.br/senappen")
check("a language folder is dropped (/en)", normalise_site("https://sehiyye.gov.az/en/") == "sehiyye.gov.az")
check("a page address becomes its website", normalise_site("https://www.aids.gov.hk/english/surveillance/off_surreport.html") == "aids.gov.hk")
check("two links in one cell", identical(split_site_cell("https://sehiyye.gov.az/en/ , https://www.isim.az/az"),
                                         c("sehiyye.gov.az", "isim.az")))
check("a sub-domain counts as on the site", on_site("https://file.hpsc.ie/a/b.pdf", "hpsc.ie"))
check("another website is not on the site", !on_site("https://www.oecd.org/x", "health.govt.nz"))
check("%20 in links is decoded", norm_url("https://www.hpsc.ie/a/Drug%20related.pdf") == "hpsc.ie/a/drug related.pdf")

# ---- 4. Building searches -------------------------------------------------------------------
cat("\nBuilding searches:\n")
word_lists <- read_csv_text(file.path(INPUT_FOLDER, "english_search_terms.csv"))
longest <- word_lists$search_words[which.max(nchar(word_lists$search_words))]   # your longest list of search terms
parts <- split_search(paste(longest, "2021"))
n_words <- vapply(parts, function(p) length(strsplit(sub("\\).*$", "", p), " OR ", fixed = TRUE)[[1]]), integer(1))
check("the longest list of search terms is split into searches of at most 10 words", all(n_words <= MAX_TERMS))
placeholders <- c(word_lists$search_words, read_csv_text(file.path(INPUT_FOLDER, "core_terms_to_translate.csv"))$term_en,
                  read_csv_text(file.path(INPUT_FOLDER, "website_types.csv"))$type_contains)
check("your lists of search terms are filled in (no REPLACE rows left in input_lists)", !any(grepl("REPLACE", placeholders, fixed = TRUE)))
check("no quoted phrase is left inside brackets", !any(grepl('\\(.*".*\\)', parts)))
check("every part keeps the narrowing word", all(endsWith(parts, "2021")))
check("a short list is left exactly as it is",
      split_search("(prison OR jail) 2021") == "(prison OR jail) 2021")
check("narrowing words from a link",
      narrowing_words_from_link("https://kalejimai.lrv.lt/en/news/report-on-cpt-visit-to-lithuania-2024-published") ==
        "lithuania visit 2024")

check("language names -> codes", identical(language_codes_in("English / French"), c("en", "fr")))
check("a document's key is its cleaned link", doc_key_of("https://www.who.int/a/B.pdf", "who.int", "T") == "who.int/a/b.pdf")

# ---- 5. Recognising documents in real saved replies ---------------------------------------
cat("\nRecognising documents (real Serper replies from the September trials):\n")
gold_docs_file <- file.path(INPUT_FOLDER, "gold_standard_documents.csv")
docs <- if (file.exists(gold_docs_file)) read_csv_text(gold_docs_file) else NULL
rank_in_saved_reply <- function(file, site, doc_file) {
  reply <- fromJSON(read_text_utf8(file), simplifyVector = FALSE)
  if (is.null(reply$organic)) reply <- reply[[1]]
  rows <- read_serper_reply(reply, 1)
  rows$on_site <- vapply(rows$link, on_site, logical(1), site = site, USE.NAMES = FALSE)
  rows$label <- "x"
  d <- docs[docs$file_name == doc_file, ]
  hit <- best_hit(rows, "x", links_from_cell(d$target_urls), texts_from_cell(d$target_text))
  if (is.null(hit)) NA else hit$rank
}
trials <- "manual tests"
if (dir.exists(trials) && !is.null(docs)) {
  check("New Zealand report found at rank 5 (as found by hand)",
        isTRUE(rank_in_saved_reply(file.path(trials, "2026-09-29_serper_health.govt.nz_en.json"),
                                   "health.govt.nz", "NZL_MHASReport.pdf") == 5))
  check("Hong Kong surveillance page found at rank 1 (as found by hand)",
        isTRUE(rank_in_saved_reply(file.path(trials, "2026-09-30_serper_aids.gov.hk_zh-tw.json"),
                                   "aids.gov.hk", "HKG_HIV_2021.pdf") == 1))
}

# ---- 6. Saved replies: will re-running cost anything? ----------------------------------------
cat("\nSaved replies:\n")
gold_file <- file.path(INPUT_FOLDER, "gold_standard_searches.csv")
if (file.exists(gold_file)) {
gold <- read_csv_text(gold_file)
gold <- gold[startsWith(gold$search_type, "method"), ]
step_a <- split_searches(data.frame(site = vapply(gold$query, site_in_query, character(1), USE.NAMES = FALSE),
                                    words = words_without_site(gold$query), label = gold$search_type,
                                    country = gold$country_code, lang = gold$lang, stringsAsFactors = FALSE))
saved <- file.exists(saved_reply_path(step_a$site, step_a$words, 1, step_a$country, step_a$lang))
cat(sprintf("     %d saved replies in %s\n", length(list.files(SAVED_REPLIES_FOLDER)), SAVED_REPLIES_FOLDER))
cat(sprintf("     gold-standard searches already saved this update (re-running script 3 is free): %d of %d\n",
            sum(saved), length(saved)))
} else cat("     no gold standard (input_lists/gold_standard_searches.csv): fine, it is optional\n")

# ---- 7. Optional live test (1 credit) --------------------------------------------------------
if (LIVE_TEST) {
  cat("\nLive test:\n")
  test_words <- paste("annual report", format(Sys.time(), "%H%M%S"))   # new words each time, so it is a real search
  r <- tryCatch(search_site("health.govt.nz", test_words, 1, "nz", "en"), error = function(e) e)
  check("Serper answers with your key (1 credit)", !inherits(r, "error"))
}

cat(sprintf("\n%s\n", if (n_failed == 0) "All checks passed." else
  paste(n_failed, "check(s) failed - send this output to whoever looks after the code.")))

