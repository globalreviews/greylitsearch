# =============================================================================
# build_searches.R  -  turning term lists into the search strings sent to Serper
#
# The 2023-24 method, kept here: each website is searched with the words it does NOT already
# cover. In our worked example (health in prisons):
#   * a HEALTH website is searched with the PRISON words  (the site already covers health)
#   * a PRISON website is searched with the HEALTH words  (the site already covers prisons)
# For another topic, set your own lists in english_search_terms.csv and website_types.csv.
# The English search termss are in input_lists/english_search_terms.csv.
# =============================================================================

# Which list of search terms does a site need? Read from input_lists/website_types.csv (added 5 Nov 2026):
# each row says "a website whose Type contains <type_contains> gets the list of search terms <word_list>".
# The first matching row wins; the row with type_contains = * is for every other website.
# The names of the lists must match the term_set names in english_search_terms.csv and
# core_terms_to_translate.csv. The file is required: it is where your project says which
# kind of website gets which words.
term_set_for_site <- function(site_type) {
  rules_file <- file.path(INPUT_FOLDER, "website_types.csv")
  if (!file.exists(rules_file)) {
    stop("input_lists/website_types.csv is missing. It says which list of search terms each type of website ",
         "is searched with (see the technical report, Step 1).")
  }
  rules   <- read_csv_text(rules_file)
  rules   <- rules[nzchar(trimws(rules$type_contains)), , drop = FALSE]
  default <- rules$word_list[trimws(rules$type_contains) == "*"][1]
  rules   <- rules[trimws(rules$type_contains) != "*", , drop = FALSE]
  keys    <- tolower(trimws(rules$type_contains))
  vapply(tolower(site_type %||% ""), function(t) {
    hit <- which(vapply(keys, function(k) grepl(k, t, fixed = TRUE), logical(1)))
    if (length(hit) > 0) rules$word_list[hit[1]] else default
  }, character(1), USE.NAMES = FALSE)
}

# The English OR-list for a list of search terms, e.g. "(prison OR criminal OR ... OR custody)".
english_terms <- function(term_set) {
  terms <- read_csv_text(file.path(INPUT_FOLDER, "english_search_terms.csv"))
  terms$search_words[match(term_set, terms$term_set)]
}

# Remove "site:xxx" from a search string, leaving only the words.
#   "(prison OR jail) site:aids.gov.hk 2021"  ->  "(prison OR jail) 2021"
words_without_site <- function(query) trimws(gsub("\\s+", " ", sub("site:\\S+", " ", query)))
site_in_query      <- function(query) sub("^site:", "", regmatches(query, regexpr("site:\\S+", query)))

# ---------------------------------------------------------------- making searches Serper can handle

# Two problems found on 7 Oct 2026, and the fix for each:
#  1. Google ignores words after about the 32nd, so a long OR-list loses its site: part.
#     -> the list is split into searches of at most MAX_TERMS words each.
#  2. Through Serper, a "quoted phrase" INSIDE the brackets makes the search return nothing.
#     -> each quoted phrase gets its own search (without quotes or brackets), and quotes
#        round single words are dropped: "OST" -> OST.
# Anything after the brackets (narrowing words) is kept on every part.
#   "(a OR b OR \"c d\" OR e) 2021"  ->  "(a OR b OR e) 2021"  and  "c d 2021"
MAX_TERMS <- 10

split_search <- function(words, max_terms = MAX_TERMS) {
  if (!startsWith(words, "(")) return(words)
  close <- regexpr(")", words, fixed = TRUE)
  if (close < 0) return(words)
  terms <- trimws(strsplit(substr(words, 2, close - 1), " OR ", fixed = TRUE)[[1]])
  after_brackets <- trimws(substr(words, close + 1, nchar(words)))

  quoted  <- grepl('^".*"$', terms)
  no_quot <- gsub('"', "", terms, fixed = TRUE)
  phrase  <- quoted & grepl(" ", no_quot)                  # "milieu carcéral"  (2+ words)
  terms[quoted & !phrase] <- no_quot[quoted & !phrase]     # "OST" -> OST
  phrases <- no_quot[phrase]
  terms   <- terms[!phrase]

  groups <- list(terms)
  if (length(terms) > max_terms) {
    n_groups <- ceiling(length(terms) / max_terms)
    groups <- split(terms, ceiling(seq_along(terms) / max_terms))
    if (length(groups[[n_groups]]) < 4) {                    # avoid a tiny last group
      groups <- split(terms, cut(seq_along(terms), n_groups, labels = FALSE))
    }
  }
  out <- vapply(groups, function(g) trimws(paste0("(", paste(g, collapse = " OR "), ") ", after_brackets)),
                character(1), USE.NAMES = FALSE)
  out <- out[lengths(groups) > 0]
  if (length(phrases) > 0) out <- c(out, trimws(paste(phrases, after_brackets)))
  out[nzchar(gsub("[() ]", "", out))]                        # never send an empty search
}

# Apply split_search() to a whole table of searches. A search that becomes several parts
# gets labels ending #1, #2 ...
split_searches <- function(searches) {
  if (nrow(searches) == 0) return(searches)
  parts <- lapply(seq_len(nrow(searches)), function(i) {
    pieces <- split_search(searches$words[i])
    rows <- searches[rep(i, length(pieces)), , drop = FALSE]
    rows$words <- pieces
    if (length(pieces) > 1) rows$label <- paste0(rows$label, "#", seq_along(pieces))
    rows
  })
  out <- do.call(rbind, parts)
  rownames(out) <- NULL
  out
}

# The label without its #1/#2 part ending.
base_label <- function(label) sub("#[0-9]+$", "", label)

# A 2-letter country code for Google, guessed from the website's ending:
#   bv.gov.hu -> "hu",  gov.uk -> "gb",  health.govt.nz -> "nz",  bop.gov -> ""
country_from_site <- function(site) {
  ending <- sub("^.*\\.", "", sub("/.*$", "", site))
  if (nchar(ending) != 2) return("")
  if (ending == "uk") return("gb")
  ending
}

# ---------------------------------------------------------------- narrowing words

# Narrowing words = 1-3 extra words that pick out ONE known document.
# For the full recall test they are made automatically from the document's link, because a
# link usually contains the title. The longest (most specific) words are kept, plus the year:
#   ".../news/report-on-cpt-visit-to-lithuania-2024-published"     ->  "lithuania visit 2024"
#   ".../2024-02/15thPrisonerSurveyRemandBulletin_2015_Research.pdf" ->  "prisoner bulletin 2015"
# If the link gives too little (e.g. ".../node/6129"), words from the recorded title are used.
# You can replace any of them by hand: see input_lists/full_recall_narrowing_words.csv.
COMMON_WORDS <- c(
  # web words
  "http", "https", "www", "html", "htm", "php", "aspx", "pdf", "doc", "docx", "files", "file", "default",
  "sites", "site", "media", "images", "uploads", "upload", "content", "download", "downloads", "index",
  "page", "pages", "news", "noticias", "novini", "aktualno", "hirek", "public", "canonical", "view",
  "documents", "document", "data", "publications", "publication", "resources", "attachments", "static",
  "published", "article", "articles", "post", "posts", "node", "item", "detail", "details", "category",
  # English filler words
  "the", "and", "for", "with", "from", "that", "this", "into", "about", "their", "have", "were", "will",
  "over", "also", "after", "which", "under", "between", "through", "during", "people", "report", "reports",
  # more short filler words (titles are compared on words of 4+ letters)
  "than", "what", "when", "been", "they", "them", "such", "each", "both", "your", "year", "years",
  "more", "most", "some", "only", "html", "info", "home", "main", "gov"
)
# Plus the words every page on YOUR topic has anyway (e.g. "prison" in our worked example), from
# input_lists/common_topic_words.csv. They are never used to pick out one document.
TOPIC_WORDS_FILE <- file.path(INPUT_FOLDER, "common_topic_words.csv")
if (file.exists(TOPIC_WORDS_FILE)) {
  COMMON_WORDS <- c(COMMON_WORDS, tolower(trimws(read_csv_text(TOPIC_WORDS_FILE)$word)))
}

words_in <- function(text) {
  text <- clean_text(text)                                        # unreadable characters -> space
  text <- gsub("([[:lower:]])([[:upper:]])", "\\1 \\2", text)   # CamelCase -> Camel Case
  pieces <- strsplit(tolower(text), "[^[:alnum:]]+")[[1]]
  pieces[nzchar(pieces)]
}

narrowing_words_from_link <- function(link, title = "", max_words = 3) {
  path <- safe_urldecode(sub("[?#].*$", "", sub("^[A-Za-z]+://[^/]*", "", link)))  # drop the website part
  pieces <- words_in(path)
  words <- pieces[nchar(pieces) >= 4 & !grepl("[0-9]", pieces) & !(pieces %in% COMMON_WORDS)]
  # the year: prefer one in the last part of the link (the file or page name) over a folder date
  last_part <- words_in(basename(path))
  years <- last_part[grepl("^(19|20)[0-9]{2}$", last_part)]
  if (length(years) == 0) years <- pieces[grepl("^(19|20)[0-9]{2}$", pieces)]

  if (length(words) < 2 && nzchar(title)) {                     # link too short: use the title
    t <- words_in(title)
    words <- c(words, t[nchar(t) >= 5 & !grepl("[0-9]", t) & !(t %in% COMMON_WORDS)])
    years <- c(years, t[grepl("^(19|20)[0-9]{2}$", t)])
  }
  words <- unique(words)
  keep  <- max_words - (length(years) > 0)                      # leave room for the year
  words <- words[order(-nchar(words))][seq_len(min(length(words), keep))]
  trimws(paste(c(words, if (length(years)) max(years) else character(0)), collapse = " "))
}

# ---------------------------------------------------------------- languages

# Language names from the site list -> Google language codes.
#   c("English / Hungarian", "French")  ->  c("en", "hu", "fr")
# Blanks, "N/A" and names not in input_lists/language_codes.csv are left out.
language_codes_in <- function(cells) {
  codes <- read_csv_text(file.path(INPUT_FOLDER, "language_codes.csv"))
  names <- tolower(trimws(unlist(strsplit(cells, "/|,| and "))))
  found <- codes$google_code[match(names, tolower(trimws(codes$language)))]
  found[!is.na(found) & nzchar(found)]
}

# The finished search strings for each language (made by 2_translate_search_terms.R).
# An empty table if script 2 has not been run yet.
read_search_strings <- function() {
  file <- file.path(INPUT_FOLDER, "search_strings_by_language.csv")
  if (file.exists(file)) return(read_csv_text(file))
  data.frame(lang_code = character(0), term_set = character(0), query_terms = character(0))
}

# The method searches for ONE website: one in English, plus one in each of its own
# languages that has a search string. Gives back:
#   searches   a table (site, words, label, country, lang)
#   no_string  the languages that have no search string yet (searched in English only)
# Example: method_searches_for_site("bv.gov.hu", "Prison service", "hu", "site3", strings)
method_searches_for_site <- function(site, site_type, lang_codes, label, strings) {
  term_set <- term_set_for_site(site_type)
  country  <- country_from_site(site)
  one_search <- function(words, label_end, lang) {
    data.frame(site = site, words = words, label = paste0(label, "-", label_end),
               country = country, lang = lang, stringsAsFactors = FALSE)
  }
  searches  <- one_search(english_terms(term_set), "english", "en")
  no_string <- character(0)
  for (code in setdiff(unique(lang_codes), "en")) {
    local <- strings$query_terms[strings$lang_code == code & strings$term_set == term_set]
    if (length(local) == 0) {
      no_string <- c(no_string, code)
    } else {
      searches <- rbind(searches, one_search(local[1], code, tolower(code)))
    }
  }
  list(searches = searches, no_string = no_string)
}

# ---------------------------------------------------------------- searching for one known document

# The words to search for ONE known document - what a person would type: its whole title
# (up to 30 words, without quotes), without notes in brackets such as "(original)" or "(cs)",
# plus its year if the title has none. A document without a real title (the 2025 rows hold
# short descriptions, not titles) uses the words of its file or page name instead, e.g.
#   ".../report-on-cpt-visit-to-lithuania-2024-published" -> "report on cpt visit to lithuania 2024 published"
document_search_words <- function(title, link = "", title_is_real = TRUE, year = "", max_words = 30) {
  clean <- without_brackets(title)
  if (title_is_real && length(main_words(clean)) >= 2) {
    w <- head(words_in(clean), max_words)
    y <- latest_year(year %||% "")
    if (!is.na(y) && !(as.character(y) %in% w)) w <- c(head(w, max_words - 1), as.character(y))
    return(paste(w, collapse = " "))
  }
  path <- safe_urldecode(sub("[?#].*$", "", sub("^[A-Za-z]+://[^/]*", "", link %||% "")))
  w <- words_in(basename(path))
  w <- w[!(w %in% c("pdf", "html", "htm", "php", "aspx", "doc", "docx", "en"))]
  if (length(w) < 2) w <- setdiff(words_in(path), COMMON_WORDS)
  paste(head(w, max_words), collapse = " ")
}

# Notes in brackets are not part of a title: "Country Progress Report - Tajikistan (original)"
without_brackets <- function(text) trimws(gsub("\\s+", " ", gsub("\\([^)]*\\)", " ", text %||% "")))
