# =============================================================================
#  2. TRANSLATE SEARCH TERMS                       free (no Serper credits)
#
#  Makes the lists of search terms (in our example: prison and health) in each website's own language, so a
#  Hungarian website is searched in Hungarian as well as English.
#  Scripts 4 and 5 use what this makes. Run it once, and again only if new
#  languages are added to the site list.
#
#  What it does
#    1. Finds the languages needed, from the list of websites (and, in our worked example,
#       the languages of the earlier hand searches).
#    2. Reuses any search strings already written by hand (gold_standard_searches.csv, if you
#       have one; in our example Chinese, French, Spanish ...).
#    3. Translates the short lists of search terms into every other language (Wikimedia's free
#       translator first, then MyMemory), then back into English. A word
#       whose meaning changed is marked 'check', for someone who speaks the language to look at.
#
#  No key needed: both services are free.
#
#  Saves 4 files in input_lists/
#    languages_needed.csv             which languages, and what was done for each
#    Translated search terms.xlsx     every word, its translation, and the 'check' mark
#                                     (rows still to check are yellow; correct them here)
#    search_strings_by_language.csv   the finished search strings (used by scripts 4 and 5)
#    translations_to_check.txt        what still needs checking by a person: words marked 'check',
#                                     words that could not be translated, languages not recognised.
#                                     Ready to paste into an AI chat or send to a speaker.
# =============================================================================

source("functions/0_load_all.R")

# ---------------- SETTINGS ----------------
DRY_RUN <- FALSE      # TRUE = only list the languages and what would be translated
# The translation services are tried in this order (no setting needed), word by word:
#   1. Wikimedia's free translator (MinT), through the R package polyglotr: free, no key.
#   2. MyMemory (mymemory.translated.net): free, no key. About 5,000 characters a day;
#      put MYMEMORY_EMAIL=you@example.org in .Renviron for about 50,000.
#   A translation that looks wrong (only numbers, brackets that were not in the word, far too
#   long) is not used: the next service is tried for that word.
# ------------------------------------------


# ---- The file people check: Translated search terms.xlsx ---------------------------------
# One row per word. Rows marked 'check' that nobody has checked yet are yellow.
TRANSLATION_COLUMNS <- c("lang_code", "term_set", "term_en", "term_translated", "back_translation",
                         "flag", "method", "date", "checked_by", "notes")
read_translations <- function(file) {
  t <- tryCatch(openxlsx::read.xlsx(file, sheet = 1, colNames = TRUE, check.names = FALSE, skipEmptyRows = TRUE),
                error = function(e) NULL)                     # an empty file (headings only) reads as nothing
  if (is.null(t)) t <- data.frame()
  t[] <- lapply(t, function(x) { x <- as.character(x); x[is.na(x)] <- ""; trimws(x) })
  for (col in setdiff(TRANSLATION_COLUMNS, names(t))) t[[col]] <- rep("", nrow(t))
  t[, TRANSLATION_COLUMNS, drop = FALSE]
}
write_translations <- function(t, file) {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Translations")
  openxlsx::writeData(wb, 1, t, headerStyle = openxlsx::createStyle(textDecoration = "bold", fgFill = "#E7E6E6"))
  openxlsx::freezePane(wb, 1, firstRow = TRUE)
  openxlsx::addFilter(wb, 1, rows = 1, cols = seq_along(t))
  openxlsx::setColWidths(wb, 1, cols = seq_along(t), widths = c(10, 12, 22, 26, 22, 8, 22, 12, 16, 40)[seq_along(t)])
  open_rows <- which(grepl("check", t$flag) & !nzchar(trimws(t$checked_by)) & !grepl("^Checked", trimws(t$notes)))
  if (length(open_rows) > 0)
    openxlsx::addStyle(wb, 1, openxlsx::createStyle(fgFill = "#FFE699"), rows = open_rows + 1,
                       cols = seq_along(t), gridExpand = TRUE)
  ok <- tryCatch({ openxlsx::saveWorkbook(wb, file, overwrite = TRUE); TRUE }, error = function(e) FALSE)
  if (!ok) stop("Could not save ", file, ". Close it in Excel, then run this script again.", call. = FALSE)
}


# ---- 1. The translation services ---------------------------------------------------------
UA <- "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120 Safari/537.36"
# MyMemory: one word per request, with a short pause.
translate_mymemory <- function(words, to, from = "en") {
  code <- function(x) { m <- c(iw = "he", jw = "jv"); if (x %in% names(m)) m[[x]] else x }   # a few Google codes differ
  vapply(words, function(w) {
    Sys.sleep(1)
    req <- request("https://api.mymemory.translated.net/get") |>
      req_url_query(q = w, langpair = paste0(code(from), "|", code(to))) |> req_user_agent(UA)
    if (nzchar(Sys.getenv("MYMEMORY_EMAIL"))) req <- req_url_query(req, de = Sys.getenv("MYMEMORY_EMAIL"))
    reply <- fromJSON(resp_body_string(req_perform(req), encoding = "UTF-8"), simplifyVector = FALSE)
    if (!identical(as.integer(reply$responseStatus), 200L))
      stop("MyMemory: ", reply$responseDetails %||% "no translation", call. = FALSE)
    trimws(reply$responseData$translatedText %||% "")
  }, character(1), USE.NAMES = FALSE)
}
# The R package polyglotr (installed the first time it is needed): Wikimedia's translator and Google.
need_polyglotr <- function() {
  if (!requireNamespace("polyglotr", quietly = TRUE)) {
    message("  Installing the R package polyglotr (once) ...")
    utils::install.packages("polyglotr", repos = "https://cloud.r-project.org", quiet = TRUE)
  }
}
translate_wikimedia <- function(words, to, from = "en") {
  need_polyglotr()
  vapply(words, function(w) {
    Sys.sleep(0.5)
    trimws(as.character(polyglotr::wmcloud_translate(w, target_language = to, source_language = from))[1])
  }, character(1), USE.NAMES = FALSE)
}
translate_polyglotr <- function(words, to, from = "en") {
  need_polyglotr()
  vapply(words, function(w) {
    Sys.sleep(1)
    trimws(as.character(polyglotr::google_translate(w, target_language = to, source_language = from))[1])
  }, character(1), USE.NAMES = FALSE)
}
# Google Cloud Translation: only with your own key (GOOGLE_TRANSLATE_API_KEY in .Renviron).
translate_google_cloud <- function(words, to, from = "en") {
  reply <- request("https://translation.googleapis.com/language/translate/v2") |>
    req_url_query(key = Sys.getenv("GOOGLE_TRANSLATE_API_KEY")) |>
    req_body_json(list(q = as.list(words), source = from, target = to, format = "text")) |>
    req_retry(max_tries = 3) |> req_perform()
  vapply(resp_body_json(reply)$data$translations, function(x) x$translatedText, character(1))
}
# A translation that looks wrong is not used (e.g. "2022." for "prisoners", "(Invented) name").
looks_wrong <- function(out, word) {
  out <- trimws(out %||% "")
  n_words <- function(x) lengths(strsplit(trimws(x), "\\s+"))
  is.na(out) | !nzchar(out) | !grepl("[[:alpha:]]", out) |
    (grepl("[()]", out) & !grepl("[()]", word)) | grepl("[:;]", out) |
    (grepl("[0-9/]", out) & !grepl("[0-9/]", word)) |           # e.g. "eu/1/07/431/062" for "syringe"
    nchar(out) > 3 * nchar(word) + 15 | n_words(out) > n_words(word) + 3
}
# Search terms do not need an article: "la prisión" -> "prisión", "las cárceles" -> "cárceles".
without_article <- function(out, word) {
  articles <- "^(the|la|las|el|los|le|les|l'|il|lo|gli|i|der|die|das|den|dem|des|o|os|as|a|un|una|une|ein|eine) "
  ifelse(grepl("^(the|a|an) ", tolower(word)), out, sub(articles, "", out, ignore.case = TRUE))
}
# Does the back-translation mean the same as the English word? Lenient: articles, plurals,
# punctuation and case are ignored; the same start (detained ~ detainees) or one inside the other
# (harm reduction ~ reduction of harm is not caught, but correction ~ correctional is) counts;
# and a translation that is almost the English word itself (HIV, AIDS, metadon, buprenorfin)
# counts as the same meaning.
same_meaning <- function(back, word, translated) {
  norm <- function(x) {
    x <- tolower(trimws(gsub("[*.,;:!?\"'()]", " ", x)))
    x <- sub("^(the|a|an) ", "", gsub("\\s+", " ", x))
    sub("(es|s)$", "", x)
  }
  near <- function(a, b) {
    a <- tolower(a); b <- tolower(b)
    d <- mapply(function(x, y) utils::adist(x, y)[1, 1], a, b)
    d / pmax(nchar(a), nchar(b), 1) <= 0.35
  }
  if (length(word) == 0) return(logical(0))
  b <- norm(back); w <- norm(word)
  same_stem <- nchar(b) >= 5 & nchar(w) >= 5 & substr(b, 1, 5) == substr(w, 1, 5)   # detained ~ detainees
  inside    <- nchar(b) >= 4 & nchar(w) >= 4 & (mapply(grepl, w, b, fixed = TRUE) | mapply(grepl, b, w, fixed = TRUE))
  # a lower-case word that comes back unchanged ("syringe") may simply not have been translated:
  # it is checked (MyMemory's second opinion clears it if it agrees, e.g. "heroin" in Czech)
  unchanged <- tolower(trimws(translated)) == tolower(word) & word == tolower(word) & nchar(word) > 3
  (nzchar(trimws(back)) & (b == w | same_stem | inside) & !unchanged) | (near(translated, word) & !unchanged)
}
# Word by word: each service is tried for the words still without a good translation.
# last_methods records which service translated each word (it goes in the 'method' column).
SERVICE_NAMES <- c(wikimedia    = "Wikimedia MinT via the polyglotr R package (draft)",
                   mymemory     = "MyMemory free translation service (draft)",
                   polyglotr    = "Google Translate via the polyglotr R package (draft)",
                   google_cloud = "Google Cloud Translation API")
SERVICE_FUNCTIONS <- list(wikimedia = translate_wikimedia, mymemory = translate_mymemory,
                          polyglotr = translate_polyglotr, google_cloud = translate_google_cloud)
service_order <- c("wikimedia", "mymemory")    # Google is not used: it refused too often
translate <- function(words, to, from = "en") {
  out <- rep(NA_character_, length(words)); used <- rep("", length(words))
  for (s in service_order) {
    todo <- which(is.na(out))
    if (length(todo) == 0) break
    got <- tryCatch(SERVICE_FUNCTIONS[[s]](words[todo], to, from), error = function(e) {
      message("  ", SERVICE_NAMES[[s]], " did not answer (", conditionMessage(e), ") - trying the next one"); NULL })
    if (is.null(got)) next
    ok <- !looks_wrong(got, words[todo])
    lower <- ok & words[todo] == tolower(words[todo])          # keep lower case for lower-case words
    got[lower] <- tolower(got[lower])
    got[ok] <- without_article(got[ok], words[todo][ok])
    out[todo[ok]] <- got[ok]; used[todo[ok]] <- SERVICE_NAMES[[s]]
  }
  if (all(is.na(out))) stop("no translation service answered", call. = FALSE)
  last_methods <<- used
  ifelse(is.na(out), "", out)
}
method_name <- paste(SERVICE_NAMES[service_order], collapse = ", then ")

# A second opinion for the words still marked 'check': MyMemory translates them too.
#   - both services give the same word        -> not marked (note: "MinT and MyMemory agree")
#   - MyMemory's word translates back right    -> MyMemory's word is used instead
#   - otherwise                                -> still marked 'check', with MyMemory's word in notes
second_opinion <- function(words, translated, back, method, code) {
  ok <- same_meaning(back, words, translated); notes <- rep("", length(words))
  for (i in which(!ok)) {
    mm <- tryCatch(translate_mymemory(words[i], code), error = function(e) NA_character_)
    if (is.na(mm) || looks_wrong(mm, words[i])) next
    if (words[i] == tolower(words[i])) mm <- tolower(mm)
    mm <- without_article(mm, words[i])
    if (tolower(mm) == tolower(translated[i])) {
      ok[i] <- TRUE; notes[i] <- "MinT and MyMemory agree"
    } else {
      mm_back <- tryCatch(translate_mymemory(mm, "en", from = code), error = function(e) "")
      if (!looks_wrong(mm_back, mm) && same_meaning(mm_back, words[i], mm)) {
        notes[i] <- paste0("MyMemory's translation used (MinT gave: ", translated[i], ")")
        translated[i] <- mm; back[i] <- mm_back; method[i] <- SERVICE_NAMES[["mymemory"]]; ok[i] <- TRUE
      } else notes[i] <- paste0("MyMemory suggests: ", mm)
    }
  }
  list(translated = translated, back = back, method = method, ok = ok, notes = notes)
}
last_methods <- character(0)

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

# every language named in the site list, with the list of search terms its websites need
langs_of_site <- lapply(sites$Language, split_languages)
pairs <- data.frame(language = as.character(unlist(langs_of_site)),
                    term_set = rep(term_set_for_site(sites$`Site type`), lengths(langs_of_site)),
                    source   = "site list", stringsAsFactors = FALSE)

# Worked example only (START_FROM <- "step1"): plus the languages of the earlier hand searches, for documents on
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

# ---- 3. Search strings already written by hand (reused, not re-translated) ----------------------------
# (only if there is a gold standard; the list of search terms of each string is found from its English twin)
gold_file <- file.path(INPUT_FOLDER, "gold_standard_searches.csv")
gold  <- if (file.exists(gold_file)) read_csv_text(gold_file) else
  data.frame(site_no = character(0), search_type = character(0), query = character(0), lang = character(0))
local <- gold[gold$search_type == "method_local", ]
eng   <- gold[gold$search_type == "method_english", ]
english_lists <- read_csv_text(file.path(INPUT_FOLDER, "english_search_terms.csv"))
list_of_query <- function(q) {                       # which English search terms a search string uses
  w <- words_without_site(q %||% "")
  hit <- english_lists$term_set[vapply(english_lists$search_words, function(s) nzchar(s) && startsWith(w, s), logical(1))]
  if (length(hit) > 0) hit[1] else NA_character_
}
step1 <- data.frame(
  lang_code   = ifelse(tolower(local$lang) == "zh-tw", "zh-TW", local$lang),
  term_set    = vapply(eng$query[match(local$site_no, eng$site_no)], list_of_query, character(1), USE.NAMES = FALSE),
  query_terms = if (nrow(local) > 0) words_without_site(local$query) else character(0),
  source      = rep("Written by hand (gold-standard searches)", nrow(local)), stringsAsFactors = FALSE)
step1 <- step1[!is.na(step1$term_set) & !duplicated(step1[, c("lang_code", "term_set")]), ]

needed$status <- ifelse(needed$code == "en", "English - no translation needed",
                 ifelse(needed$code == "", "Not a known language - fix the site list or add it to language_codes.csv",
                 ifelse(paste(needed$code, needed$term_set) %in% paste(step1$lang_code, step1$term_set),
                        "Reused (written by hand)", "To translate")))
needed <- needed[order(needed$status, -needed$n_sites), c("language", "code", "term_set", "n_sites", "source", "status")]
write_csv_excel(needed, file.path(INPUT_FOLDER, "languages_needed.csv"))

core  <- read_csv_text(file.path(INPUT_FOLDER, "core_terms_to_translate.csv"))
to_do <- unique(needed[needed$status == "To translate", c("code", "term_set")])
cat(sprintf("Languages x lists of search terms: %d. Reused (written by hand): %d. To translate: %d. Not a known language: %d.\n",
            nrow(needed), sum(needed$status == "Reused (written by hand)"), nrow(to_do), sum(needed$code == "")))
cat("Translation service:", method_name, "\n")
print(needed, row.names = FALSE)

if (DRY_RUN) {
  cat("\nDRY_RUN is TRUE, so nothing was translated. Set DRY_RUN <- FALSE and Source again.\n")
} else {

  # ---- 4. Translate what is new (anything already translated is kept) --------------------------
  out_file <- file.path(INPUT_FOLDER, "Translated search terms.xlsx")
  old_csv  <- file.path(INPUT_FOLDER, "translated_search_terms.csv")   # before 19 Nov 2026
  done <- if (file.exists(out_file)) read_translations(out_file) else
          if (file.exists(old_csv)) read_csv_text(old_csv) else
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
    method_used <- last_methods                      # which service translated each word
    keep <- nzchar(trimws(translated))               # words no service translated well: tried again next run
    if (any(!keep)) message("  no good translation yet for: ", paste(words[!keep], collapse = ", "))
    words <- words[keep]; translated <- translated[keep]; method_used <- method_used[keep]
    if (length(words) == 0) next
    back <- tryCatch(translate(translated, "en", from = code), error = function(e) rep("", length(words)))
    second <- second_opinion(words, translated, back, method_used, code)
    done <- rbind(done, data.frame(
      lang_code = code, term_set = term_set, term_en = words, term_translated = trimws(second$translated),
      back_translation = trimws(second$back), flag = ifelse(second$ok, "", "check"),
      method = second$method, date = format(Sys.Date()), checked_by = "", notes = second$notes,
      stringsAsFactors = FALSE))
    write_translations(done, out_file)              # saved after every language: nothing is lost
  }

  write_translations(done, out_file)                # also colours the rows still to check

  # ---- 5. One OR-string per language and list of search terms ------------------------------------------------
  quote_if_phrase <- function(x) ifelse(grepl(" ", x), paste0('"', gsub('"', "", x), '"'), x)
  built <- lapply(split(done, paste(done$lang_code, done$term_set)), function(g) {
    terms <- unique(g$term_translated[nzchar(g$term_translated)])
    data.frame(lang_code = g$lang_code[1], term_set = g$term_set[1],
               query_terms = paste0("(", paste(quote_if_phrase(terms), collapse = " OR "), ")"),
               source = g$method[1], stringsAsFactors = FALSE)
  })
  english <- read_csv_text(file.path(INPUT_FOLDER, "english_search_terms.csv"))
  strings <- rbind(data.frame(lang_code = "en", term_set = english$term_set, query_terms = english$search_words,
                              source = "English search terms", stringsAsFactors = FALSE),
                   step1, do.call(rbind, built))
  strings <- strings[!duplicated(strings[, c("lang_code", "term_set")]), ]
  write_csv_excel(strings, file.path(INPUT_FOLDER, "search_strings_by_language.csv"))
  cat(sprintf("\nSaved %d translated words and %d search strings in input_lists/.\n", nrow(done), nrow(strings)))

  # ---- 6. What still needs a person: one file, ready to paste into an AI chat ----------------------
  # A. words whose back-translation did not match ('check') and that nobody has checked yet
  # B. words not translated (the service failed); C. languages not in language_codes.csv.
  # Websites in a language that is not ready are still searched in English.
  checked  <- nzchar(trimws(done$checked_by)) | grepl("^Checked", trimws(done$notes))
  to_check <- done[grepl("check", done$flag) & !checked, , drop = FALSE]
  to_check <- to_check[order(to_check$lang_code, to_check$term_set), , drop = FALSE]
  not_done <- do.call(rbind, lapply(seq_len(nrow(to_do)), function(i) {
    w <- setdiff(core$term_en[core$term_set == to_do$term_set[i]],
                 done$term_en[done$lang_code == to_do$code[i] & done$term_set == to_do$term_set[i]])
    if (length(w) == 0) NULL else
      data.frame(code = to_do$code[i], term_set = to_do$term_set[i], words = paste(w, collapse = ", "))
  }))
  unknown <- needed[needed$code == "", , drop = FALSE]
  unknown_n <- if (nrow(unknown) > 0) tapply(unknown$n_sites, unknown$language, sum) else integer(0)
  n_items <- nrow(to_check) + NROW(not_done) + length(unknown_n)
  lines <- c(
    paste0("TRANSLATIONS TO CHECK - made by 2_translate_search_terms.R on ", format(Sys.Date())),
    "",
    "Paste everything below the line into an AI chat, or send it to someone who reads the language.",
    "Put the answers in input_lists/Translated search terms.xlsx (the yellow rows: correct term_translated",
    "and write \"AI translation\" or the checker's name in checked_by), then run 2_translate_search_terms.R again.",
    "Until then, websites in these languages are still searched in English.",
    "A long list? Paste one language at a time. Many rows are only synonyms (liberty / freedom) and are fine.",
    strrep("-", 90),
    paste("Please check these translations of search terms. They will be used in Google searches of",
          "government and organisation websites. For each word, give the word a website in that language",
          "would most likely use, and say if the translation was already right. Reply as a table:",
          "language code | list of search terms | English word | translation | note."),
    "")
  if (nrow(to_check) > 0) lines <- c(lines,
    "A. Translated, but translating it back gave a different word (the meaning may have changed):",
    paste0(sprintf("   %s | %s | %s | %s | back-translation: %s", to_check$lang_code, to_check$term_set,
                   to_check$term_en, to_check$term_translated, to_check$back_translation),
           ifelse(nzchar(to_check$notes), paste0(" | ", to_check$notes), "")), "")
  if (NROW(not_done) > 0) lines <- c(lines,
    "B. Not translated (the translation service failed). Please translate:",
    sprintf("   %s | %s | %s", not_done$code, not_done$term_set, not_done$words), "")
  if (length(unknown_n) > 0) lines <- c(lines,
    "C. Languages the toolkit does not recognise (for you, not the AI: correct the language name in the",
    "   master file, or add it with its Google code to input_lists/language_codes.csv):",
    sprintf("   %s (%d websites)", names(unknown_n), as.integer(unknown_n)), "")
  if (n_items == 0) lines <- c(lines, "Nothing to check: every word is translated and checked.")
  con <- file(file.path(INPUT_FOLDER, "translations_to_check.txt"), open = "w", encoding = "UTF-8")
  writeLines(lines, con); close(con)
  cat(sprintf("%d item(s) still need a person: see input_lists/translations_to_check.txt\n", n_items),
      "(it can be pasted straight into an AI chat, or sent to someone who reads the language).\n")
  cat("Next: check the yellow rows in input_lists/Translated search terms.xlsx (or paste the .txt file\n",
      "into an AI chat), correct term_translated if needed, fill in checked_by, then run this script again.\n")
}

