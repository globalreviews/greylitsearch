# =============================================================================
#  2. TRANSLATE SEARCH TERMS                       free (no Serper credits)
#
#  Makes the prison and health word lists in each website's own language, so a
#  Hungarian website is searched in Hungarian as well as English.
#  Scripts 4 and 5 use what this makes. Run it once, and again only if new
#  languages are added to the site list.
#
#  What it does
#    1. Finds the languages needed, from the list of websites (and in 2026 the 2025 searches).
#    2. Reuses the strings already written in Step 1 (Chinese, French, Spanish ...).
#    3. Translates the short word lists into every other language with Google
#       Translate, then back into English. A word whose meaning changed is marked
#       'check', for someone who speaks the language to look at.
#
#  Saves 3 files in input_lists/
#    languages_needed.csv             which languages, and what was done for each
#    translated_search_terms.csv      every word, its translation, and the 'check' mark
#    search_strings_by_language.csv   the finished search strings (used by scripts 4 and 5)
# =============================================================================

source("functions/0_load_all.R")

# ---------------- SETTINGS ----------------
DRY_RUN <- FALSE      # TRUE = only list the languages and what would be translated
SERVICE <- "auto"    # "auto"         = Google Cloud if you have a key, else the free service
                     # "google_cloud" = needs GOOGLE_TRANSLATE_API_KEY in your .Renviron
                     #                  (free up to 500,000 characters a month; this job is ~10,000)
                     # "free"         = Google Translate's free web service (fine for drafts)
# ------------------------------------------


# ---- 1. The two translation services ----------------------------------------------------
translate_google_cloud <- function(words, to, from = "en") {
  reply <- request("https://translation.googleapis.com/language/translate/v2") |>
    req_url_query(key = Sys.getenv("GOOGLE_TRANSLATE_API_KEY")) |>
    req_body_json(list(q = as.list(words), source = from, target = to, format = "text")) |>
    req_retry(max_tries = 3) |> req_perform()
  vapply(resp_body_json(reply)$data$translations, function(x) x$translatedText, character(1))
}
# Google Translate's free web service. All the words of a list go in ONE request, one word per
# line (one request per word made Google block the computer with 'error 429: too many requests').
# If the lines do not come back one-for-one, it falls back to one request per word.
free_request <- function(text, to, from) {
  Sys.sleep(2)                                   # be gentle: the free service blocks fast requests
  reply <- request("https://translate.googleapis.com/translate_a/single") |>
    req_url_query(client = "gtx", sl = from, tl = to, dt = "t", q = text) |>
    req_retry(max_tries = 4, is_transient = function(r) resp_status(r) %in% c(429, 503),
              backoff = function(i) 30 * i) |>   # 'too many requests': wait 30, 60, 90 seconds
    req_perform()
  parts <- fromJSON(resp_body_string(reply, encoding = "UTF-8"), simplifyVector = FALSE)[[1]]
  paste(vapply(parts, function(p) p[[1]] %||% "", character(1)), collapse = "")
}
translate_free <- function(words, to, from = "en") {
  lines <- trimws(strsplit(free_request(paste(words, collapse = "\n"), to, from), "\n")[[1]])
  lines <- lines[nzchar(lines)]
  if (length(lines) == length(words)) return(lines)
  vapply(words, function(w) trimws(free_request(w, to, from)), character(1), USE.NAMES = FALSE)
}
use_cloud <- SERVICE == "google_cloud" || (SERVICE == "auto" && nzchar(Sys.getenv("GOOGLE_TRANSLATE_API_KEY")))
translate <- if (use_cloud) translate_google_cloud else translate_free
method_name <- if (use_cloud) "Google Cloud Translation API" else "Google Translate free web service (draft)"

# ---- 2. Which languages are needed ---------------------------------------------------------
codes   <- read_csv_text(file.path(INPUT_FOLDER, "language_codes.csv"))
code_of <- setNames(codes$google_code, tolower(trimws(codes$language)))
sites   <- read_site_list()

# "English / Arabic", "Armenian and English" -> separate languages; "N/A" and blanks are ignored
split_languages <- function(cell) {
  if (toupper(trimws(cell)) %in% c("", "N/A", "NA")) return(character(0))
  l <- trimws(strsplit(cell, "/|,| and ")[[1]])
  l[nzchar(l)]
}

# every language named in the site list, with the word list its websites need
langs_of_site <- lapply(sites$Language, split_languages)
pairs <- data.frame(language = as.character(unlist(langs_of_site)),
                    term_set = rep(term_set_for_site(sites$`Site type`), lengths(langs_of_site)),
                    source   = "site list", stringsAsFactors = FALSE)

# 2026 only (starting from Step 1): plus the languages Vani searched in 2025, for documents on
# a listed website. (Later updates: add a missing language to the Websites tab of the master.)
if (!starts_from_master()) {
  recorded <- read_csv_text(file.path(STEP1_FOLDER, "csv", "documents_found.csv"))
  link <- ifelse(grepl("^https?://", recorded$`Link to web page`), recorded$`Link to web page`, recorded$`Link to PDF`)
  row  <- vapply(link, function(l) if (grepl("^https?://", l)) site_row_for_link(l, sites) else NA_integer_,
                 integer(1), USE.NAMES = FALSE)
  langs_2025 <- lapply(recorded$`Language searched (2025)`[!is.na(row)], split_languages)
  pairs <- rbind(pairs, data.frame(
    language = as.character(unlist(langs_2025)),
    term_set = rep(term_set_for_site(sites$`Site type`[row[!is.na(row)]]), lengths(langs_2025)),
    source   = "2025 searches", stringsAsFactors = FALSE))
}

pairs$code <- unname(code_of[tolower(pairs$language)])
pairs$code[is.na(pairs$code)] <- ""
needed <- aggregate(source ~ language + code + term_set, data = pairs,
                    FUN = function(x) paste(sort(unique(x)), collapse = " + "))
needed$n_sites <- aggregate(source ~ language + code + term_set, data = pairs, FUN = length)$source

# ---- 3. Strings already written in Step 1 (reused, not re-translated) ----------------------------
gold  <- read_csv_text(file.path(INPUT_FOLDER, "gold_standard_searches.csv"))
local <- gold[gold$search_type == "method_local", ]
eng   <- gold[gold$search_type == "method_english", ]
step1 <- data.frame(
  lang_code   = ifelse(tolower(local$lang) == "zh-tw", "zh-TW", local$lang),
  term_set    = ifelse(startsWith(eng$query[match(local$site_no, eng$site_no)], "(prison"), "carceral", "health"),
  query_terms = words_without_site(local$query),
  source      = "Step 1 search strings (Sep 2026)", stringsAsFactors = FALSE)
step1 <- step1[!duplicated(step1[, c("lang_code", "term_set")]), ]

needed$status <- ifelse(needed$code == "en", "English - no translation needed",
                 ifelse(needed$code == "", "Not a known language - fix the site list or add it to language_codes.csv",
                 ifelse(paste(needed$code, needed$term_set) %in% paste(step1$lang_code, step1$term_set),
                        "Reused from Step 1", "To translate")))
needed <- needed[order(needed$status, -needed$n_sites), c("language", "code", "term_set", "n_sites", "source", "status")]
write_csv_excel(needed, file.path(INPUT_FOLDER, "languages_needed.csv"))

core  <- read_csv_text(file.path(INPUT_FOLDER, "core_terms_to_translate.csv"))
to_do <- unique(needed[needed$status == "To translate", c("code", "term_set")])
cat(sprintf("Languages x word lists: %d. Reused from Step 1: %d. To translate: %d. Not a known language: %d.\n",
            nrow(needed), sum(needed$status == "Reused from Step 1"), nrow(to_do), sum(needed$code == "")))
cat("Translation service:", method_name, "\n")
print(needed, row.names = FALSE)

if (DRY_RUN) {
  cat("\nDRY_RUN is TRUE, so nothing was translated. Set DRY_RUN <- FALSE and Source again.\n")
} else {

  # ---- 4. Translate what is new (anything already translated is kept) --------------------------
  out_file <- file.path(INPUT_FOLDER, "translated_search_terms.csv")
  done <- if (file.exists(out_file)) read_csv_text(out_file) else
    data.frame(lang_code = character(0), term_set = character(0), term_en = character(0),
               term_translated = character(0), back_translation = character(0), flag = character(0),
               method = character(0), date = character(0), checked_by = character(0), notes = character(0))
  for (i in seq_len(nrow(to_do))) {
    code <- to_do$code[i]; term_set <- to_do$term_set[i]
    words <- setdiff(core$term_en[core$term_set == term_set],
                     done$term_en[done$lang_code == code & done$term_set == term_set])
    if (length(words) == 0) next
    cat(sprintf("Translating %d %s words into %s ...\n", length(words), term_set, code))
    translated <- tryCatch(translate(words, code), error = function(e) { message("  failed: ", conditionMessage(e)); NULL })
    if (is.null(translated)) {
      message("  (it will be tried again next time you run this script; waiting 60 seconds before the next language)")
      Sys.sleep(60); next
    }
    back <- tryCatch(translate(translated, "en", from = code), error = function(e) rep("", length(words)))
    done <- rbind(done, data.frame(
      lang_code = code, term_set = term_set, term_en = words, term_translated = trimws(translated),
      back_translation = trimws(back), flag = ifelse(tolower(trimws(back)) == tolower(words), "", "check"),
      method = method_name, date = format(Sys.Date()), checked_by = "", notes = "", stringsAsFactors = FALSE))
    write_csv_excel(done, out_file)                 # saved after every language: nothing is lost
  }

  # ---- 5. One OR-string per language and word list ------------------------------------------------
  quote_if_phrase <- function(x) ifelse(grepl(" ", x), paste0('"', gsub('"', "", x), '"'), x)
  built <- lapply(split(done, paste(done$lang_code, done$term_set)), function(g) {
    terms <- unique(g$term_translated[nzchar(g$term_translated)])
    data.frame(lang_code = g$lang_code[1], term_set = g$term_set[1],
               query_terms = paste0("(", paste(quote_if_phrase(terms), collapse = " OR "), ")"),
               source = g$method[1], stringsAsFactors = FALSE)
  })
  english <- read_csv_text(file.path(INPUT_FOLDER, "english_search_terms.csv"))
  strings <- rbind(data.frame(lang_code = "en", term_set = english$term_set, query_terms = english$search_words,
                              source = "2023-24 method (Step 1)", stringsAsFactors = FALSE),
                   step1, do.call(rbind, built))
  strings <- strings[!duplicated(strings[, c("lang_code", "term_set")]), ]
  write_csv_excel(strings, file.path(INPUT_FOLDER, "search_strings_by_language.csv"))
  cat(sprintf("\nSaved %d translated words and %d search strings in input_lists/.\n", nrow(done), nrow(strings)))
  cat("Next: ask a speaker to check the words flagged 'check' in translated_search_terms.csv,\n",
      "correct term_translated if needed, put their name in checked_by, then run this script again.\n")
}

