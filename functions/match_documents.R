# =============================================================================
# match_documents.R  -  is this search result the document we are looking for?
#                       and is there a newer edition of it?
# =============================================================================

# How a document is recognised. Each document has:
#   links  - its known link(s). A * means "anything here", e.g. aihw.gov.au/reports/prisoners/*
#   texts  - words that only appear in its title, e.g. "hiv surveillance report - 2021 update"
#   title  - (only for documents we have no link for) the recorded title
# A result counts as the document when it is on the searched site AND
#   its link is one of the known links (or matches a * pattern), OR
#   it is a PDF with the same file name, OR
#   its title or snippet contains one of the texts, OR
#   (no link known) its title - or the words in its web address - share most of the recorded
#   title's main words (all of them if 3 or 4, else 75%), and the years agree.

# "a | b | c" in a CSV cell -> the cleaned list of links/patterns
links_from_cell <- function(cell) {
  links <- trimws(strsplit(cell %||% "", "|", fixed = TRUE)[[1]])
  links <- links[nzchar(links)]
  vapply(links, function(u) {
    if (grepl("*", u, fixed = TRUE)) tolower(sub("^www\\.", "", sub("^https?://", "", u))) else norm_url(u)
  }, character(1), USE.NAMES = FALSE)
}

# "a | b" in a CSV cell -> lower-case list of identifying texts
texts_from_cell <- function(cell) {
  texts <- tolower(trimws(strsplit(cell %||% "", "|", fixed = TRUE)[[1]]))
  texts[nzchar(texts)]
}

is_the_document <- function(link, title, snippet, result_on_site, links, texts, doc_title = "") {
  if (!isTRUE(result_on_site)) return(FALSE)
  n <- norm_url(link)
  for (known in links) {
    if (grepl("*", known, fixed = TRUE)) {
      if (grepl(utils::glob2rx(known), n)) return(TRUE)
    } else {
      if (n == known) return(TRUE)
      if (endsWith(known, ".pdf") && endsWith(n, ".pdf") && basename(n) == basename(known)) return(TRUE)
    }
  }
  if (MATCH_HOLDING_PAGE && is_page_holding_file(n, links, title, doc_title)) return(TRUE)
  words <- tolower(paste(title, snippet))
  if (any(vapply(texts, function(t) grepl(t, words, fixed = TRUE), logical(1)))) return(TRUE)
  nzchar(doc_title) && title_matches(title, doc_title, link) && years_match(title, link, doc_title) &&
    countries_match(title, link, doc_title)
}

# Is the result the web page that holds the document's file? e.g. the file is
#   aids.gov.hk/english/surveillance/sur_report/hiv21.pdf
# and the result is the page listing the reports, in the same folder or the folder above:
#   aids.gov.hk/english/surveillance/off_surreport.html
# Only for files (PDF, Word, Excel), only web pages (not other files), at least two folders deep,
# and the page title must share a main word with the document's title (when we have one).
MATCH_HOLDING_PAGE <- TRUE   # the gold standard test switches this off: it checks the origin page separately
FILE_ENDINGS <- "\\.(pdf|docx?|xlsx?|pptx?)$"
is_page_holding_file <- function(result, links, result_title = "", doc_title = "") {
  if (grepl(FILE_ENDINGS, result, ignore.case = TRUE)) return(FALSE)
  folder_of <- function(u) sub("/[^/]*$", "", u)
  result_folder <- folder_of(result)
  # at least two folders deep (site/english/surveillance/...): pages higher up are too general
  if (lengths(regmatches(result_folder, gregexpr("/", result_folder))) < 2) return(FALSE)
  for (known in links) {
    if (grepl("*", known, fixed = TRUE) || !grepl(FILE_ENDINGS, known, ignore.case = TRUE)) next
    file_folder <- folder_of(known)
    if (result_folder %in% c(file_folder, folder_of(file_folder))) {
      if (!nzchar(doc_title)) return(TRUE)
      if (any(main_words(without_brackets(doc_title)) %in%
              main_words(paste(result_title, words_in(result))))) return(TRUE)
    }
  }
  FALSE
}

# Do two titles name the same document? Most of the recorded title's main words must appear
# in the result's title: all of them when there are 3 or 4, else at least 75%.
#   "Albania National Drug Report 2017" vs "Albania - National Drug Report 2017 | www.euda..." -> yes
similar_title <- function(result_title, doc_title) {
  doc_words <- main_words(without_brackets(doc_title))
  n <- length(doc_words)
  if (n < 3) return(FALSE)
  shared <- sum(doc_words %in% main_words(result_title))
  shared >= if (n <= 4) n else max(3, ceiling(0.75 * n))
}

# Does a search result name the document? Google often cuts long titles short ("..."), so
#   1. the title as Google showed it, or
#   2. the words in the result's web address - which usually spell out the full title, e.g.
#      .../national-prison-entrants-bloodborne-virus-and-risk-behaviour-survey-report-2004-...-2016
#   3. or, for a cut-short title, every main word shown is in the document's title.
title_matches <- function(result_title, doc_title, link = "") {
  if (similar_title(result_title, doc_title)) return(TRUE)
  if (nzchar(link)) {
    path <- safe_urldecode(sub("[?#].*$", "", sub("^[A-Za-z]+://[^/]*", "", link)))
    if (similar_title(paste(words_in(path), collapse = " "), doc_title)) return(TRUE)
  }
  doc_words <- main_words(without_brackets(doc_title))
  shown_words <- main_words(paste(result_title, safe_urldecode(sub("[?#].*$", "", link))))
  year_confirmed <- length(years_in(doc_title)) > 0 &&
                    any(years_in(doc_title) %in% years_in(paste(result_title, basename(link))))
  # 3 or 4 main words: one may be missing if the year is confirmed too
  #   ("Thailand AIDS Response Progress Report 2017" = ".../THA_2017_countryreport.pdf",
  #    titled "thailand progress report prevention and control of aids")
  if (length(doc_words) %in% 3:4 && year_confirmed && sum(doc_words %in% shown_words) >= length(doc_words) - 1) return(TRUE)
  # a short title (2 main words, e.g. "HIV Surveillance Report - 2021 Update"): both words and the year
  if (length(doc_words) == 2 && all(doc_words %in% main_words(paste(result_title, link))) &&
      length(years_in(doc_title)) > 0 && any(years_in(doc_title) %in% years_in(paste(result_title, basename(link))))) return(TRUE)
  if (!grepl("(\\.\\.\\.|\u2026)\\s*$", result_title)) return(FALSE)
  shown <- main_words(result_title)
  length(shown) >= 3 && all(shown %in% doc_words)
}

# Years must agree: if the document's title has years, and the result's title or file name
# shows years, at least one must be the same. This keeps editions apart ("... Report 2014" is
# not "... 2010 Country Progress Report"). Folder dates in links are ignored.
years_in <- function(text) {
  text <- text %||% ""
  y <- as.integer(regmatches(text, gregexpr("(19|20)[0-9]{2}", text))[[1]])
  pairs <- regmatches(text, gregexpr("(19|20)[0-9]{2}[/-][0-9]{2}\\b", text))[[1]]   # 2017/18 -> also 2018
  y2 <- as.integer(paste0(substr(pairs, 1, 2), substr(pairs, 6, 7)))
  y <- c(y, y2)
  unique(y[!is.na(y) & y >= 1990 & y <= 2029])
}
years_match <- function(result_title, link, doc_title) {
  doc_years <- years_in(doc_title)
  if (length(doc_years) == 0) return(TRUE)
  shown <- years_in(paste(result_title, basename(safe_urldecode(sub("[?#].*$", "", link)))))
  length(shown) == 0 || any(doc_years %in% shown)
}

# Countries must agree: if the document's title names a country, the result's title or web
# address must name it too ("... Progress Report Germany" is not "... Progress Report Georgia").
# The country names come from the Step 1 country list.
.country_cache <- new.env()
country_names <- function() {
  if (is.null(.country_cache$names)) {
    f <- file.path(STEP1_FOLDER, "csv", "sites_by_country.csv")
    n <- if (file.exists(f)) read_csv_text(f)$Country else character(0)
    n <- tolower(trimws(gsub("\\([^)]*\\)", "", n)))
    .country_cache$names <- setdiff(unique(n[nchar(n) >= 4]), c("global", "regional"))
  }
  .country_cache$names
}
# Country codes used at the start of file names (GEO_ = Georgia, DEU_ = Germany, MYS_ = Malaysia),
# learned from the Step 1 file names (e.g. "GEO_AIDSProgressReport2020.pdf" for Georgia).
country_codes <- function() {
  if (is.null(.country_cache$codes)) {
    files <- file.path(STEP1_FOLDER, "csv", c("documents_found.csv", "euda_unaids_docs_2023.csv"))
    pairs <- do.call(rbind, lapply(files[file.exists(files)], function(f) {
      d <- read_csv_text(f); data.frame(file = basename(d$`File name`), country = d$Country, stringsAsFactors = FALSE) }))
    code <- toupper(sub("_.*$", "", pairs$file))
    ok   <- grepl("^[A-Z]{3}$", code) & grepl("_", pairs$file)
    name <- tolower(trimws(gsub("\\([^)]*\\)", "", pairs$country[ok])))
    .country_cache$codes <- tapply(name, code[ok], function(x) names(sort(table(x), decreasing = TRUE))[1])
  }
  .country_cache$codes
}

countries_match <- function(result_title, link, doc_title) {
  doc <- tolower(doc_title)
  named <- Filter(function(c) grepl(paste0("\\b", c, "\\b"), doc), country_names())
  if (length(named) == 0) return(TRUE)
  shown <- tolower(paste(result_title, safe_urldecode(link)))
  if (any(vapply(named, function(c) grepl(c, shown, fixed = TRUE), logical(1)))) return(TRUE)
  # the file name starts with ANOTHER country's code (e.g. GEO_ for a document about Germany): reject
  file <- basename(safe_urldecode(sub("[?#].*$", "", link)))
  if (grepl("^[A-Za-z]{3}_", file)) {
    of <- country_codes()[toupper(substr(file, 1, 3))]
    if (!is.na(of) && !(of %in% named)) return(FALSE)
  }
  # our country is not shown (UNAIDS files say MYS_, MUS_ ...): reject only if ANOTHER country is named
  others <- setdiff(country_names(), named)
  !any(vapply(others, function(c) grepl(paste0("\\b", c, "\\b"), shown), logical(1)))
}

# The best (highest) rank at which the document appears among the results of the
# searches whose labels are given. Gives back that result row, or NULL if not found.
best_hit <- function(results, labels, links, texts, doc_title = "") {
  if (nrow(results) == 0) return(NULL)
  r <- results[base_label(results$label) %in% labels, , drop = FALSE]
  if (nrow(r) == 0) return(NULL)
  is_doc <- mapply(is_the_document, r$link, r$title, r$snippet, r$on_site,
                   MoreArgs = list(links = links, texts = texts, doc_title = doc_title))
  r <- r[is_doc, , drop = FALSE]
  if (nrow(r) == 0) return(NULL)
  r[which.min(r$rank), , drop = FALSE]
}

# ---------------------------------------------------------------- newer editions

# The latest year (1990-2029) written in a text, or NA.  "Report 2016-18" -> 2018
latest_year <- function(text) {
  y <- regmatches(text, gregexpr("(19|20)[0-9]{2}", text))[[1]]
  y <- as.integer(y)
  y <- y[y >= 1990 & y <= 2029]
  if (length(y)) max(y) else NA_integer_
}

# The main words of a title (4+ letters, no numbers, no filler words; plurals made singular).
main_words <- function(text) {
  w <- words_in(text %||% "")
  w <- w[nchar(w) >= 4 & !grepl("[0-9]", w) & !(w %in% COMMON_WORDS)]
  unique(ifelse(nchar(w) > 4 & endsWith(w, "s") & !endsWith(w, "ss"), substr(w, 1, nchar(w) - 1), w))   # addictions = addiction
}

# Is there a NEWER edition of this document among the results?
# A result counts as a newer edition only when ALL of these are true:
#   1. it is on the same site and is not the same link;
#   2. its TITLE shares most of the document's main title words (at least 2, and at least 75%).
#      Snippets are not used: a home page's snippet mentions everything on the site;
#   3. its title or FILE NAME has a later year than the document. Folder dates in links
#      (e.g. .../2024-02/...) are ignored, as they are upload dates, not editions.
# This is a hint for a person to check, not a decision.
# Gives back the newest such result (title, link, year), or NULL.
newer_edition <- function(results, doc_title, doc_link, doc_year) {
  if (is.na(doc_year) || nrow(results) == 0) return(NULL)
  doc_words <- main_words(doc_title)
  if (length(doc_words) < 2) doc_words <- main_words(basename(safe_urldecode(doc_link)))
  if (length(doc_words) < 2) return(NULL)
  r <- results[results$on_site, , drop = FALSE]
  if (nrow(r) == 0) return(NULL)
  title_and_file <- paste(r$title, basename(vapply(r$link, safe_urldecode, character(1))))
  r$year   <- vapply(title_and_file, latest_year, integer(1))
  r$shared <- vapply(title_and_file, function(t) sum(doc_words %in% main_words(t)), numeric(1))
  not_same_link <- vapply(r$link, norm_url, character(1)) != norm_url(doc_link)
  newer <- r[!is.na(r$year) & r$year > doc_year & r$shared >= 2 &
             r$shared / length(doc_words) >= 0.75 & not_same_link, , drop = FALSE]
  if (nrow(newer) == 0) return(NULL)
  newer[order(-newer$year, newer$rank)[1], c("title", "link", "year")]
}

# ---------------------------------------------------------------- filling in the results

# Look for each document among a step's results, and note where it was found.
# Adds these columns to docs (NA / "" when not found), e.g. for step = "a":
#   rank_a, link_a, title_a, lang_a (English or local language), reply_a (the proof file)
#   which_docs   the row numbers of the documents to look for
#   labels_for   a function: labels_for(k) = the searches that could have found document k
# The search exactly as typed into Google, and a link that opens it in Google.
google_query <- function(words, site) ifelse(nzchar(site %||% ""), paste0(words, " site:", site), words)
google_link  <- function(query) ifelse(nzchar(query), paste0("https://www.google.com/search?q=",
                                       vapply(query, utils::URLencode, character(1), reserved = TRUE, USE.NAMES = FALSE)), "")

record_hits <- function(docs, results, step, which_docs, labels_for, links, texts,
                        titles = rep("", nrow(docs))) {
  col <- function(name) paste0(name, "_", step)
  docs[[col("rank")]] <- NA_integer_
  docs[[col("link")]] <- ""; docs[[col("title")]] <- ""; docs[[col("lang")]] <- ""; docs[[col("reply")]] <- ""
  docs[[col("query")]] <- ""
  for (k in which_docs) {
    hit <- best_hit(results, labels_for(k), links[[k]], texts[[k]], titles[k])
    if (is.null(hit)) next
    docs[[col("rank")]][k]  <- hit$rank
    docs[[col("link")]][k]  <- hit$link
    docs[[col("title")]][k] <- hit$title
    docs[[col("lang")]][k]  <- if (grepl("shared", hit$label)) "English (both lists of search terms)" else
                               if (grepl("english", hit$label)) "English" else "local language"
    docs[[col("reply")]][k] <- hit$saved_reply_file
    docs[[col("query")]][k] <- google_query(hit$words %||% "", hit$site %||% "")
  }
  docs
}

# For each document, look for a newer edition among all the results from its website.
# Adds the columns newer_link, newer_title, newer_year ("" when none was seen).
add_newer_editions <- function(docs, results) {
  docs$newer_link <- ""; docs$newer_title <- ""; docs$newer_year <- ""
  for (k in seq_len(nrow(docs))) {
    newer <- newer_edition(results[results$site == docs$site[k], , drop = FALSE],
                           docs$document[k], docs$recorded_link[k], latest_year(docs$year[k]))
    if (is.null(newer)) next
    docs$newer_link[k]  <- newer$link
    docs$newer_title[k] <- newer$title
    docs$newer_year[k]  <- as.character(newer$year)
  }
  docs
}

# ---------------------------------------------------------------- Step C: anywhere on the web

# The best whole-web result that is the document (same title, same link, or a PDF with the
# same file name), or NULL.
found_anywhere <- function(results, doc_title, links = character(0)) {
  if (nrow(results) == 0) return(NULL)
  same_title <- mapply(function(title, link) title_matches(title, doc_title, link) && years_match(title, link, doc_title) &&
                         countries_match(title, link, doc_title),
                       results$title, results$link, USE.NAMES = FALSE)
  n <- vapply(results$link, norm_url, character(1), USE.NAMES = FALSE)
  pdfs <- links[endsWith(links, ".pdf")]
  same_link <- n %in% links | (endsWith(n, ".pdf") & basename(n) %in% basename(pdfs))
  hit <- results[same_title | same_link, , drop = FALSE]
  if (nrow(hit) == 0) return(NULL)
  hit[which.min(hit$rank), , drop = FALSE]
}

# Record the Step C result for each document: c_found ("Y" / "N"), c_link, c_title, and
# c_listed - is that website on our list of websites?
#   which_docs  the row numbers looked for;  label_of(k) = the Step C search label for row k
record_found_anywhere <- function(docs, results, which_docs, label_of, links_of, sites) {
  for (k in which_docs) {
    r <- if (nrow(results) > 0) results[results$label == label_of(k), , drop = FALSE] else results
    hit <- found_anywhere(r, docs$document[k], links_of(k))
    if (is.null(hit)) { docs$c_found[k] <- "N"; next }
    row <- site_row_for_link(hit$link, sites)
    same_site <- nzchar(docs$site[k] %||% "") && on_site(hit$link, docs$site[k])
    docs$c_found[k]  <- "Y"
    docs$c_link[k]   <- hit$link
    docs$c_title[k]  <- hit$title
    if ("c_query" %in% names(docs)) docs$c_query[k] <- google_query(hit$words %||% "", hit$site %||% "")
    if ("c_rank" %in% names(docs))  docs$c_rank[k]  <- as.character(hit$rank)
    docs$c_listed[k] <- if (same_site) "yes - the same website (still there; missed by Steps A and B)" else
                        if (!is.na(row)) paste0("yes - ", sites$site[row]) else paste0("no - ", host_of(hit$link))
  }
  docs
}

# ---------------------------------------------------------------- possible matches

# A document NOT found may still be among the results under a different link (it moved,
# e.g. the Ireland 2018 report moved to file.hpsc.ie/uploads/...) or a title Google shows
# differently (no year). This looks for the most likely one, for a person to check:
#   1. on the same website and not a newer edition;
#   2. its title or file name shares the document's main title words (all of them when
#      there are 3 or 4, else at least 75%, and at least 2);
#   3. if it shows a year, the year is the document's year (a different year is another
#      edition - those go in 'Newer version link').
# Gives back the best-ranked such result (title, link, rank), or NULL. Not counted as found.
possible_match <- function(results, doc_title, doc_year) {
  doc_words <- main_words(without_brackets(doc_title))
  if (length(doc_words) < 2 || nrow(results) == 0) return(NULL)
  r <- results[results$on_site, , drop = FALSE]
  if (nrow(r) == 0) return(NULL)
  text <- paste(r$title, words_in(basename(vapply(r$link, safe_urldecode, character(1)))))
  shared <- vapply(text, function(x) sum(doc_words %in% main_words(x)), numeric(1))
  needed <- if (length(doc_words) <= 4) length(doc_words) else max(2, ceiling(0.75 * length(doc_words)))
  year_ok <- vapply(paste(r$title, basename(r$link)), function(x) {
    y <- years_in(x); length(y) == 0 || is.na(doc_year) || doc_year %in% y }, logical(1))
  maybe <- r[shared >= needed & year_ok, , drop = FALSE]
  if (nrow(maybe) == 0) return(NULL)
  maybe <- maybe[order(maybe$rank), , drop = FALSE][1, ]
  list(title = maybe$title, link = maybe$link, rank = maybe$rank)
}

# For each document not found, add maybe_link, maybe_title, maybe_rank ("" when none).
add_possible_matches <- function(docs, results, found) {
  docs$maybe_link <- ""; docs$maybe_title <- ""; docs$maybe_rank <- ""
  for (k in which(!found)) {
    m <- possible_match(results[results$site == docs$site[k], , drop = FALSE],
                        docs$document[k], latest_year(docs$year[k]))
    if (is.null(m)) next
    docs$maybe_link[k] <- m$link; docs$maybe_title[k] <- m$title; docs$maybe_rank[k] <- as.character(m$rank)
  }
  docs
}
