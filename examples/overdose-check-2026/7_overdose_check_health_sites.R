# =============================================================================
#  EXAMPLE: OVERDOSE CHECK OF HEALTH WEBSITES             (reusing the toolkit, Nov 2026)
#
#  Which Ministries of Health (and other national health agencies) publish anything on
#  overdose? Each health website on the site list is searched with overdose words, in
#  English and in the website's own language(s), and the first page of Google results
#  is kept. A website with results ON the website has overdose pages; the links show what.
#
#  It shows how the toolkit can answer a different question with one new list of search terms.
#  It is separate from the main search (script 5):
#    * its own list of search terms:   overdose_search_terms.csv        (in this folder)
#    * its own corrections: overdose_site_corrections.csv    (in this folder; wrong ministry addresses)
#    * its own saved replies (saved_search_replies/<update>_overdose), so nothing from the
#      2026 search is changed or overwritten
#    * its own output folder: results/<update>/Overdose check/
#
#  HOW TO RUN
#    1. Open GreyLitSearch.Rproj (in the toolkit folder, two folders up from this file).
#    2. Open this file (examples/overdose-check-2026/) and click Source with DRY_RUN <- TRUE. It only shows the plan and the cost.
#    3. If the cost is fine, set DRY_RUN <- FALSE and click Source again.
#  A run can be stopped and started again: searches already done are read from the saved
#  replies and cost nothing.
# =============================================================================

source("functions/0_load_all.R")


# After openxlsx re-saves a workbook made in Excel, the file can point to parts (drawings, printer
# settings) that are no longer in it, and Excel then offers to 'repair' it. This removes those
# pointers. Nothing that is in the file is changed.
remove_missing_parts <- function(file) {
  tmp <- tempfile("xlsx_"); dir.create(tmp)
  utils::unzip(file, exdir = tmp)
  read_all  <- function(f) { x <- readChar(f, file.info(f)$size, useBytes = TRUE); Encoding(x) <- "UTF-8"; x }
  write_all <- function(x, f) writeChar(x, f, eos = NULL, useBytes = TRUE)
  changed <- FALSE
  for (r in list.files(file.path(tmp, "xl", "worksheets", "_rels"), full.names = TRUE)) {
    rels  <- read_all(r)
    sheet <- file.path(tmp, "xl", "worksheets", sub("\\.rels$", "", basename(r)))
    s <- if (file.exists(sheet)) read_all(sheet) else ""
    for (it in regmatches(rels, gregexpr("<Relationship [^>]*/>", rels))[[1]]) {
      if (grepl('TargetMode="External"', it, fixed = TRUE)) next
      target <- sub('.*Target="([^"]+)".*', "\\1", it)
      id     <- sub('.*Id="([^"]+)".*', "\\1", it)
      part   <- if (startsWith(target, "/")) file.path(tmp, sub("^/", "", target)) else file.path(dirname(sheet), target)
      if (!file.exists(part)) {
        rels <- sub(it, "", rels, fixed = TRUE)
        s <- gsub(sprintf('<(drawing|legacyDrawing|legacyDrawingHF|picture)[^>]*r:id="%s"[^>]*/>', id), "", s)
        changed <- TRUE
      }
    }
    write_all(rels, r)
    if (nzchar(s)) write_all(s, sheet)
  }
  ct_file <- file.path(tmp, "[Content_Types].xml")
  ct <- read_all(ct_file)
  for (o in regmatches(ct, gregexpr("<Override [^>]*/>", ct))[[1]]) {
    part <- sub('.*PartName="/([^"]+)".*', "\\1", o)
    if (!file.exists(file.path(tmp, part))) { ct <- sub(o, "", ct, fixed = TRUE); changed <- TRUE }
  }
  write_all(ct, ct_file)
  if (changed) {
    out <- normalizePath(file, mustWork = TRUE)
    old <- setwd(tmp); on.exit(setwd(old), add = TRUE)
    parts <- list.files(".", recursive = TRUE, all.files = TRUE)
    parts <- parts[!startsWith(parts, "[trash]")]      # leftovers Excel keeps; not part of the workbook
    tmp_zip <- file.path(tempdir(), "fixed_map.xlsx")
    unlink(tmp_zip)
    if (utils::zip(tmp_zip, parts, flags = "-r9Xq") == 0) file.copy(tmp_zip, out, overwrite = TRUE)
  }
  unlink(tmp, recursive = TRUE)
  invisible(changed)
}

# ---- Reading the pages found and pulling out the numbers (see SAVE_PAGE_TEXT and NUMBERS_FROM) ----

# The words to look for on a page, in English and the website's own language(s).
overdose_words_for <- function(language_cell, terms) {
  codes <- unique(c("en", language_codes_in(language_cell)))
  w <- terms$query_terms[tolower(terms$lang_code) %in% tolower(codes)]
  w <- unlist(strsplit(gsub('[()"]', "", w), "\\s+OR\\s+"))
  w <- c(trimws(w), "death", "deaths", "mortality", "fatal", "fentanyl", "opioid", "drug-induced", "poisoning")
  unique(tolower(w[nzchar(w)]))
}

# The text of a page or PDF (or "" if it cannot be read). Long texts keep the start and the
# lines with overdose words or numbers, so the parts with the figures are not cut off.
page_text <- function(url, words, max_chars = 60000) {
  resp <- tryCatch(
    httr2::request(url) |> httr2::req_timeout(60) |>
      httr2::req_user_agent("Mozilla/5.0 (research project: overdose statistics)") |>
      httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform(),
    error = function(e) NULL)
  if (is.null(resp) || httr2::resp_status(resp) >= 400) return("")
  type <- tolower(httr2::resp_header(resp, "content-type") %||% "")
  body <- httr2::resp_body_raw(resp)
  is_pdf <- grepl("pdf", type) || (length(body) > 4 && identical(rawToChar(body[1:4]), "%PDF"))
  txt <- if (is_pdf) {
    if (!requireNamespace("pdftools", quietly = TRUE)) return("")
    f <- tempfile(fileext = ".pdf"); writeBin(body, f)
    out <- tryCatch(paste(pdftools::pdf_text(f), collapse = "\n"), error = function(e) "")
    unlink(f); out
  } else {
    h <- tryCatch(rawToChar(body), error = function(e) "")
    Encoding(h) <- "UTF-8"
    h <- iconv(h, "UTF-8", "UTF-8", sub = " ")
    h <- gsub("(?is)<(script|style|noscript)[^>]*>.*?</\\1>", " ", h, perl = TRUE)
    h <- gsub("(?i)<(br|p|div|tr|li|h[1-6])[^>]*>", "\n", h, perl = TRUE)
    h <- gsub("<[^>]+>", " ", h)
    h <- gsub("&nbsp;", " ", h, fixed = TRUE); h <- gsub("&amp;", "&", h, fixed = TRUE)
    h
  }
  txt <- gsub("[ \t]+", " ", txt)
  if (is.na(txt) || !nzchar(trimws(txt))) return("")
  if (nchar(txt) <= max_chars) return(txt)
  lines <- strsplit(txt, "\n")[[1]]
  low <- tolower(lines)
  keep <- vapply(low, function(l) grepl("[0-9]", l) && any(vapply(words, grepl, logical(1), x = l, fixed = TRUE)),
                 logical(1), USE.NAMES = FALSE)
  out <- substr(txt, 1, 8000)
  for (l in lines[keep]) { if (nchar(out) > max_chars) break; out <- paste(out, l, sep = "\n") }
  out
}

# Ask the AI model to read one page. The answer is saved, so the same page is never paid for twice.
ai_read_page <- function(url, country, words, cache_folder, model) {
  dir.create(cache_folder, recursive = TRUE, showWarnings = FALSE)
  cache <- file.path(cache_folder, paste0(substr(as.character(openssl::md5(paste(model, url))), 1, 16), ".json"))
  if (file.exists(cache)) return(jsonlite::fromJSON(read_text_utf8(cache), simplifyVector = TRUE))
  txt <- page_text(url, words)
  if (!nzchar(txt)) {
    out <- list(read = FALSE, url = url)
  } else {
    prompt <- paste0(
      "You are helping researchers record official national statistics on drug overdose deaths.\n",
      "Country: ", country, "\nPage: ", url, "\n\n",
      "Read the page text below (it may be in any language). Answer ONLY with one JSON object, no other text:\n",
      '{"reports_overdose_deaths": true/false,  // does it give a NUMBER of drug overdose / drug-induced / drug poisoning DEATHS for the whole country?\n',
      ' "breaks_down_by_drug": true/false,      // are those deaths split by drug type?\n',
      ' "specifies_fentanyl": true/false,       // is fentanyl given separately?\n',
      ' "data_year": number or null,            // the year the deaths happened (the most recent year given)\n',
      ' "counts": {"overdoses": n, "synthetic_opioids": n, "opioids": n, "tramadol": n, "fentanyl": n, "heroin": n,\n',
      '            "prescription_opioids": n, "methadone": n, "methamphetamine": n, "cocaine": n, "benzodiazepines": n},\n',
      ' "evidence": "a short quote (max 200 characters) from the text that gives the main number, in its own language",\n',
      ' "notes": "one sentence: what the figure covers (e.g. ICD codes, residents only, provisional)"}\n',
      "Rules: use null for anything the text does not state. Never estimate, add up or work out a number yourself. ",
      "Counts are DEATHS for the whole country in data_year only (not hospital visits, not one city or region, not seizures). ",
      "If several years are given, use the most recent full year.\n\n--- PAGE TEXT ---\n", txt)
    resp <- tryCatch(
      httr2::request("https://api.anthropic.com/v1/messages") |>
        httr2::req_headers(`x-api-key` = Sys.getenv("ANTHROPIC_API_KEY"), `anthropic-version` = "2023-06-01") |>
        httr2::req_body_json(list(model = model, max_tokens = 800,
                                  messages = list(list(role = "user", content = prompt))), auto_unbox = TRUE) |>
        httr2::req_timeout(120) |> httr2::req_retry(max_tries = 3) |> httr2::req_perform(),
      error = function(e) e)
    if (inherits(resp, "error")) { message("AI problem with ", url, ": ", conditionMessage(resp)); return(list(read = FALSE, url = url)) }
    answer <- httr2::resp_body_json(resp)$content[[1]]$text
    js <- regmatches(answer, regexpr("(?s)\\{.*\\}", answer, perl = TRUE))
    out <- tryCatch(jsonlite::fromJSON(js, simplifyVector = TRUE), error = function(e) NULL)
    if (is.null(out)) return(list(read = FALSE, url = url))
    out$read <- TRUE; out$url <- url
  }
  writeLines(jsonlite::toJSON(out, auto_unbox = TRUE, null = "null", pretty = TRUE), cache, useBytes = TRUE)
  out
}

# A country's population in a year, from the World Bank (free, no key). NA if not available.
population_of <- local({
  known <- list()
  function(iso3, year) {
    k <- paste(iso3, year)
    if (!is.null(known[[k]])) return(known[[k]])
    get <- function(q) tryCatch({
      j <- httr2::request(paste0("https://api.worldbank.org/v2/country/", iso3, "/indicator/SP.POP.TOTL?format=json&", q)) |>
        httr2::req_timeout(30) |> httr2::req_perform() |> httr2::resp_body_json()
      v <- j[[2]][[1]]$value; if (is.null(v)) NA_real_ else as.numeric(v)
    }, error = function(e) NA_real_)
    p <- get(paste0("date=", year))
    if (is.na(p)) p <- get("mrnev=1")      # the most recent year available
    known[[k]] <<- p
    p
  }
})


# ---------------- SETTINGS ----------------
DRY_RUN     <- TRUE          # TRUE = only show the plan and the cost. Nothing is searched.
WHICH_SITES <- "moh"             
                             # "moh"               = Ministries of Health only
                             # "moh_and_agencies"  = + national public health institutes, drug
                             #                       monitoring centres, AIDS councils etc.
                             # "all_health"        = every website that gets the prison words in
                             #                       script 5 (also NGOs, UN bodies, research centres)
LIMIT_SITES <- 0             # 0 = all websites; 5 = only the first 5 (a cheap test)
DEPTH       <- 10            # 10 = first page of results only (enough to see IF a website has
                             # overdose pages). 50 or 100 = more pages, more credits.
MAX_CREDITS <- 900           # safety cap - the run stops by itself when this many credits are spent
USE_COUNTRY_SETTING <- FALSE # as in script 5: no "search as if from <country>" setting
MAP_FILE    <- ""            # optional: an Excel map to write the results into (a sheet with the columns
                             # 'Ministry check: website', 'Ministry check: overdose pages?', 'Ministry check:
                             # example pages' and the overdose columns); "" = do not
MAP_SHEET   <- "#Overdose"   # its tab
SAVE_PAGE_TEXT  <- TRUE      # TRUE = download the most likely pages and PDFs of each website and save
                             # their text in 'Overdose check/Page text/' (free), to read the numbers from
PAGES_PER_SITE  <- 4         # how many pages of each website (reports, statistics and PDFs first)
NUMBERS_FROM    <- "none"    # where the overdose NUMBERS for the map come from:
                             #   "file" = 'Overdose check/Overdose numbers found.csv', filled in from the
                             #            page texts by a person (or an AI assistant), one row per page
                             #   "ai"   = an AI model reads the pages (needs ANTHROPIC_API_KEY in
                             #            ~/.Renviron; about US$0.01-0.02 per page; answers are saved)
                             #   "none" = do not fill in numbers
                             # Every number written into the map must be checked by a person.
USE_EUDA        <- TRUE      # TRUE = also fill European countries from the EUDA table of drug-induced deaths
                             # (European Drug Report annex table 6). The script downloads it into the
                             # Overdose check folder; or save the CSV there yourself as EUDA_FILE.
EUDA_URL        <- "https://www.euda.europa.eu/sites/default/files/data/data-nodes/33313/versions/56/edr2026-annex-table-6-other-indicators_en.csv"
USE_WHO         <- TRUE      # TRUE = also fill countries that still have no figure from the WHO Mortality
                             # Database (official death registration). Needs these WHO files (zipped or
                             # unzipped) in 'Overdose check/Sources/WHO mortality database':
                             #   Morticd10_part5, Morticd10_part6 and Country_codes
                             # Counted (close to the EU 'drug-induced deaths' definition): poisoning by
                             # narcotics and hallucinogens, any intent (ICD-10 X42, X62, Y12), and deaths
                             # from drug-use disorders (F11-F16, F19), as underlying cause. Poisonings by
                             # ordinary medicines (X40, X41, X43) and 'unspecified drug' (X44, X64, Y14) are
                             # left out. No split by drug is possible from this file.
AI_MODEL        <- "claude-haiku-4-5-20251001"   # only for NUMBERS_FROM <- "ai"
AI_MAX_PAGES    <- 900       # only for "ai": safety cap on pages read in one run
# ------------------------------------------

SAVED_REPLIES_FOLDER <- file.path("saved_search_replies", paste0(UPDATE_NAME, "_overdose"))
OUT_FOLDER           <- file.path(STEP4_FOLDER, "Overdose check")
WORK_FOLDER          <- file.path(OUT_FOLDER, "Working files")          # page texts and run records
SOURCES_FOLDER       <- file.path(OUT_FOLDER, "Sources")                # EUDA and WHO files you download
TEXT_FOLDER          <- file.path(WORK_FOLDER, "Page text")
NUMBERS_FILE         <- file.path(OUT_FOLDER, "Overdose numbers found.csv")
EUDA_FILE            <- file.path(SOURCES_FOLDER, "EUDA", "EUDA drug-induced deaths by country.csv")
EXAMPLE_FOLDER       <- file.path("examples", "overdose-check-2026")
TERMS_FILE           <- file.path(EXAMPLE_FOLDER, "overdose_search_terms.csv")
CORRECTIONS_FILE     <- file.path(EXAMPLE_FOLDER, "overdose_site_corrections.csv")


# ---- 1. The websites -------------------------------------------------------------------
sites <- read_site_list(include_global = TRUE)
type  <- tolower(sites$`Site type`)
is_health <- term_set_for_site(sites$`Site type`) == "carceral"   # the sites that get prison words
is_moh    <- grepl("ministry of health", type)
is_agency <- grepl("national|public health|drug monitoring|eu agency|narcotics|ondcp|aids", type) & !is_moh
keep <- switch(WHICH_SITES,
               moh              = is_moh,
               moh_and_agencies = is_health & (is_moh | is_agency),
               all_health       = is_health,
               stop('WHICH_SITES must be "moh", "moh_and_agencies" or "all_health".'))
sites <- sites[keep, , drop = FALSE]

# Wrong ministry addresses found on 5 Nov 2026 (overdose_site_corrections.csv in this folder):
#   replace = search the address in site_to_use instead (blank = leave the website out)
#   add     = a website to add (e.g. a national drug council)
#   keep    = no change; the note is only shown in the results
site_note <- rep("", nrow(sites))
if (file.exists(CORRECTIONS_FILE)) {
  fx <- read_csv_text(CORRECTIONS_FILE)
  drop_row <- rep(FALSE, nrow(sites))
  for (k in which(fx$action %in% c("replace", "keep"))) {
    hit <- which(sites$Country == fx$country[k] & sites$site == fx$site_in_2026_search[k])
    if (length(hit) == 0) next
    site_note[hit] <- fx$note[k]
    if (fx$action[k] == "replace") {
      if (nzchar(fx$site_to_use[k])) {
        sites$site[hit] <- fx$site_to_use[k]
        if (nzchar(fx$language[k])) sites$Language[hit] <- fx$language[k]
      } else {
        drop_row[hit] <- TRUE
      }
    }
  }
  adds <- fx[fx$action == "add" & nzchar(fx$site_to_use), , drop = FALSE]
  if (nrow(adds) > 0 && WHICH_SITES != "moh") {
    new <- sites[rep(1, nrow(adds)), , drop = FALSE]
    new[] <- ""
    region_of <- function(cn) { r <- sites$Region[sites$Country == cn]; if (length(r)) r[1] else "" }
    new$Region      <- vapply(adds$country, region_of, character(1))
    new$Country     <- adds$country
    new$`Site type` <- adds$site_type
    new$site        <- adds$site_to_use
    new$Language    <- adds$language
    sites     <- rbind(sites, new)
    drop_row  <- c(drop_row, rep(FALSE, nrow(adds)))
    site_note <- c(site_note, adds$note)
  }
  sites     <- sites[!drop_row, , drop = FALSE]
  site_note <- site_note[!drop_row]
}
sites$note <- site_note
sites <- sites[!duplicated(sites$site), , drop = FALSE]
if (LIMIT_SITES > 0) sites <- head(sites, LIMIT_SITES)


# ---- 2. The searches: English + each of the website's own languages --------------------
terms <- read_csv_text(TERMS_FILE)
english_words <- terms$query_terms[terms$lang_code == "en"][1]
no_words <- character(0)
all_searches <- do.call(rbind, lapply(seq_len(nrow(sites)), function(i) {
  one <- function(words, lang) data.frame(site = sites$site[i], words = words,
                                          label = paste0("site", i, "-", lang), country = "",
                                          lang = lang, site_country = sites$Country[i],
                                          region = sites$Region[i], stringsAsFactors = FALSE)
  out <- one(english_words, "en")
  for (code in setdiff(unique(language_codes_in(sites$Language[i])), "en")) {
    w <- terms$query_terms[tolower(terms$lang_code) == tolower(code)]
    if (length(w) == 0 || !nzchar(w[1])) { no_words <<- c(no_words, code); next }
    out <- rbind(out, one(w[1], tolower(code)))
  }
  out
}))
all_searches <- split_searches(all_searches)   # quoted phrases get their own search (as in script 5)


# ---- 3. The plan and the cost --------------------------------------------------------------
cat(sprintf("\nOverdose check: %d websites (%s).\n", nrow(sites), WHICH_SITES))
if (length(no_words) > 0) {
  cat("No overdose words for:", paste(sort(unique(no_words)), collapse = ", "),
      "- those websites are searched in English (and their other languages) only.\n")
}
print_cost(all_searches, DEPTH, max_credits = MAX_CREDITS)

if (DRY_RUN) {
  cat("\nDRY_RUN is TRUE, so nothing was searched. Set DRY_RUN <- FALSE and Source again.\n")
} else {

  # ---- 4. Search ---------------------------------------------------------------------------
  r <- run_searches(all_searches, DEPTH, MAX_CREDITS)
  res <- r$results
  if (nrow(res) > 0) res <- res[res$on_site, , drop = FALSE]

  # ---- 5. One row per website: does it have overdose pages? --------------------------------
  per_site <- do.call(rbind, lapply(seq_len(nrow(sites)), function(i) {
    s  <- sites$site[i]
    rs <- if (nrow(res) > 0) res[res$site == s, , drop = FALSE] else data.frame()
    rs <- if (nrow(rs) > 0) rs[!duplicated(rs$link), , drop = FALSE] else rs
    lg <- r$log[r$log$site == s, , drop = FALSE]
    searched <- nrow(lg) > 0
    top <- if (nrow(rs) > 0) head(rs[order(rs$rank), , drop = FALSE], 3) else rs
    data.frame(
      Region                       = sites$Region[i],
      Country                      = sites$Country[i],
      Website                      = s,
      `Website type`               = sites$`Site type`[i],
      `Overdose pages found?`      = if (!searched) "Not searched (credit cap reached)"
                                     else if (any(lg$status == "error")) "Search problem - run again"
                                     else if (nrow(rs) > 0) "Yes" else "None found",
      `Pages found (first page of each search)` = nrow(rs),
      `Example 1`                  = if (nrow(top) >= 1) paste0(top$title[1], "  ", top$link[1]) else "",
      `Example 2`                  = if (nrow(top) >= 2) paste0(top$title[2], "  ", top$link[2]) else "",
      `Example 3`                  = if (nrow(top) >= 3) paste0(top$title[3], "  ", top$link[3]) else "",
      `Search used (copy into Google)` = paste(unique(google_query(all_searches$words[all_searches$site == s], s)),
                                               collapse = "   |   "),
      Notes                        = sites$note[i],
      `Checked by a person (Y/N)`  = "",
      check.names = FALSE, stringsAsFactors = FALSE)
  }))
  per_site <- per_site[order(per_site$Region, per_site$Country), , drop = FALSE]

  # ---- 6. Every page found, one row each ----------------------------------------------------
  pages <- if (nrow(res) > 0) data.frame(
    Region            = res$region,
    Country           = res$site_country,
    Website           = res$site,
    Rank              = res$rank,
    Title             = res$title,
    `What Google showed` = res$snippet,
    Link              = res$link,
    `Searched in`     = sub("#[0-9]+$", "", sub("^site[0-9]+-", "", res$label)),
    `Google search used` = google_query(res$words, res$site),
    `Relevant? (Y/N)` = "",
    Notes             = "",
    check.names = FALSE, stringsAsFactors = FALSE) else data.frame(Note = "No pages found.")
  if (nrow(res) > 0) {
    pages <- pages[!duplicated(paste(pages$Website, pages$Link)), , drop = FALSE]
    pages <- pages[order(pages$Region, pages$Country, pages$Website, pages$Rank), , drop = FALSE]
  }

  how_to <- data.frame(`How to read this` = c(
    sprintf("OVERDOSE CHECK, %s (Serper). Words: examples/overdose-check-2026/overdose_search_terms.csv.", format(Sys.time(), "%Y-%m-%d %H:%M")),
    sprintf("Websites: %d (%s).  Searches: %d.  Depth: first %d results of each search.", nrow(sites), WHICH_SITES, nrow(all_searches), DEPTH),
    sprintf("Websites with overdose pages: %d.  Credits spent this run: %d (searches already saved are free).",
            sum(per_site$`Overdose pages found?` == "Yes"), r$credits),
    "",
    "Websites tab: one row per website. 'Yes' = Google found at least one page ON the website with an overdose word.",
    "  'None found' does not prove the website has nothing: Google may not show it, or the words in that language may differ.",
    "  Translations marked 'AI translation - check' in the list of search terms have not been checked by a speaker of the language.",
    "Pages tab: every page found, for checking. Fill in 'Relevant? (Y/N)'.",
    "Notes: corrections to ministry addresses are in examples/overdose-check-2026/overdose_site_corrections.csv.",
    "The results are also written into the country overdose map (MAP_FILE), in its added columns (Ministry check: ... and Figures: ...)."),
    check.names = FALSE)

  dir.create(OUT_FOLDER, recursive = TRUE, showWarnings = FALSE)
  run_folder <- make_run_folder(WORK_FOLDER)
  write_csv_excel(r$log, file.path(run_folder, "search_log.csv"))
  if (nrow(r$results) > 0) write_csv_excel(r$results, file.path(run_folder, "all_results.csv"))
  out_file <- file.path(OUT_FOLDER, paste0("Overdose check of health websites ", UPDATE_NAME, ".xlsx"))
  widths <- function(df, most = 60) {   # fit each column to its text, but never wider than 'most'
    longest <- vapply(df, function(x) suppressWarnings(max(c(0, nchar(as.character(x))), na.rm = TRUE)), numeric(1))
    pmin(most, pmax(10, nchar(names(df)) + 2, longest + 2))
  }
  openxlsx::write.xlsx(list(Websites = per_site, Pages = pages, `How to read this` = how_to),
                       out_file, overwrite = TRUE, firstRow = TRUE,
                       colWidths = list(widths(per_site), widths(pages), widths(how_to, 130)))

  # ---- 6b. The pages to read for numbers, and (SAVE_PAGE_TEXT) their text ---------------------
  # Per website, the pages most likely to hold figures (reports, statistics, PDFs) first.
  likely <- "mortal|death|deaths|died|fatal|statist|report|annual|bulletin|surveil|data|\\.pdf|overdose|drug-induced"
  to_read <- do.call(rbind, lapply(seq_len(nrow(sites)), function(i) {
    rs <- if (nrow(res) > 0) res[res$site == sites$site[i], , drop = FALSE] else res
    if (nrow(rs) == 0) return(NULL)
    rs <- rs[!duplicated(rs$link), , drop = FALSE]
    score <- grepl(likely, tolower(paste(rs$title, rs$link))) * 10 - rs$rank
    rs <- head(rs[order(-score), , drop = FALSE], PAGES_PER_SITE)
    data.frame(country = sites$Country[i], site = sites$site[i], language = sites$Language[i],
               title = rs$title, link = rs$link, stringsAsFactors = FALSE)
  }))
  if (is.null(to_read)) to_read <- data.frame(country = character(0), site = character(0), language = character(0),
                                              title = character(0), link = character(0))
  if (SAVE_PAGE_TEXT && nrow(to_read) > 0) {
    if (!requireNamespace("pdftools", quietly = TRUE))
      message("Tip: run install.packages(\"pdftools\") once, so the text of PDF reports can be saved too.")
    dir.create(TEXT_FOLDER, recursive = TRUE, showWarnings = FALSE)
    to_read$file <- paste0(gsub("[^A-Za-z0-9]+", "_", to_read$site), "_",
                           substr(vapply(to_read$link, function(u) as.character(openssl::md5(u)), character(1)), 1, 8), ".txt")
    to_read$characters <- NA_integer_
    cat(sprintf("\nSaving the text of %d pages in %s (pages already saved are skipped)...\n", nrow(to_read), TEXT_FOLDER))
    for (k in seq_len(nrow(to_read))) {
      f <- file.path(TEXT_FOLDER, to_read$file[k])
      if (!file.exists(f)) {
        txt <- page_text(to_read$link[k], overdose_words_for(to_read$language[k], terms))
        writeLines(c(paste("Country:", to_read$country[k]), paste("Website:", to_read$site[k]),
                     paste("Title:", to_read$title[k]), paste("Link:", to_read$link[k]),
                     if (nzchar(txt)) "" else "(The page could not be downloaded or has no text.)",
                     "----------------------------------------------------------------", txt),
                   f, useBytes = TRUE)
        cat(sprintf("  %d/%d  %s  %s\n", k, nrow(to_read), if (nzchar(txt)) "saved " else "no text",
                    substr(to_read$link[k], 1, 80)))
      }
      to_read$characters[k] <- file.info(f)$size
    }
    write_csv_excel(to_read[, c("country", "site", "title", "link", "file", "characters")],
                    file.path(TEXT_FOLDER, "index.csv"))
    if (!file.exists(NUMBERS_FILE)) {      # an empty answers file to fill in, one row per page
      blank <- data.frame(country = to_read$country, site = to_read$site, link = to_read$link,
                          reports_overdose_deaths = "", breaks_down_by_drug = "", specifies_fentanyl = "",
                          data_year = "", overdoses = "", synthetic_opioids = "", opioids = "", tramadol = "",
                          fentanyl = "", heroin = "", prescription_opioids = "", methadone = "",
                          methamphetamine = "", cocaine = "", benzodiazepines = "", evidence = "", notes = "",
                          stringsAsFactors = FALSE)
      write_csv_excel(blank, NUMBERS_FILE)
    }
  }
  # ---- 7. Write the results into the country overdose map ---------------------------------
  # Every run updates the map by itself:
  #   * a website already in the map (column 'Website searched', compared without
  #     https://, www. or a final /) gets its two result columns written;
  #   * a second website of a country already in the map is added to that country's links;
  #   * a website of a country not yet in the map gets a NEW ROW at the bottom (country, website,
  #     results), for the team to fill in the rest.
  # The team's own columns are never changed. A copy of the map is kept before it is changed.
  if (nzchar(MAP_FILE) && file.exists(MAP_FILE)) {
    map_wb <- openxlsx::loadWorkbook(MAP_FILE)
    map <- openxlsx::read.xlsx(map_wb, sheet = MAP_SHEET, colNames = TRUE, check.names = FALSE, sep.names = " ",
                               skipEmptyRows = FALSE, skipEmptyCols = FALSE)
    # older names of the added columns (they were called 'Toolkit: ...'): renamed in the map the first time
    renamed <- c(
      "Toolkit: website searched" = "Ministry check: website",
      "Auto-filled: ministry website searched" = "Ministry check: website",
      "Website searched" = "Ministry check: website",
      "Toolkit: overdose pages found" = "Ministry check: overdose pages?",
      "Auto-filled: overdose pages on the ministry website" = "Ministry check: overdose pages?",
      "Overdose pages on ministry website?" = "Ministry check: overdose pages?",
      "Toolkit: example links (check)" = "Ministry check: example pages",
      "Auto-filled: example ministry pages (check)" = "Ministry check: example pages",
      "Example ministry pages" = "Ministry check: example pages",
      "Toolkit: numbers found (AI extracted - check)" = "Figures: details",
      "Auto-filled: source of the figures (check)" = "Figures: details",
      "Where the numbers came from" = "Figures: details")
    for (old in names(renamed)) {
      k <- match(old, names(map))
      if (!is.na(k)) {
        names(map)[k] <- renamed[[old]]
        openxlsx::writeData(map_wb, MAP_SHEET, renamed[[old]], startCol = k, startRow = 1, colNames = FALSE)
      }
    }
    col_of    <- function(name) match(name, names(map))
    key_col   <- col_of("Ministry check: website")
    found_col <- col_of("Ministry check: overdose pages?")
    links_col <- col_of("Ministry check: example pages")
    if (any(is.na(c(key_col, found_col, links_col)))) {
      message("The map has no 'Ministry check: website' column, so it was not updated.")
    } else {
      as_text  <- function(x) { x <- trimws(as.character(x)); x[is.na(x) | x == "NA"] <- ""; x }
      norm_key <- function(x) vapply(as_text(x), function(v) if (nzchar(v)) normalise_site(v) else "",
                                     character(1), USE.NAMES = FALSE)
      keys      <- norm_key(map[[key_col]])
      countries <- trimws(gsub("\u00a0", " ", as_text(map[[col_of("Country_or_Area")]])))
      put <- function(value, col, sheet_row)
        openxlsx::writeData(map_wb, MAP_SHEET, value, startCol = col, startRow = sheet_row, colNames = FALSE)
      result_of <- function(i) {
        ex <- unlist(per_site[i, c("Example 1", "Example 2", "Example 3")])
        found <- per_site$`Overdose pages found?`[i]
        if (found == "Yes") found <- sprintf("Yes (%d pages)", per_site$`Pages found (first page of each search)`[i])
        list(found = found, links = paste(ex[nzchar(ex)], collapse = "\n"))
      }
      n_written <- 0; extra_lines <- list(); new_rows <- c()
      for (i in seq_len(nrow(per_site))) {
        rv <- result_of(i)
        rows_in_map <- which(keys == normalise_site(per_site$Website[i]))
        if (length(rows_in_map) > 0) {                       # 1. the website is in the map
          for (rr in rows_in_map) {                          # data row rr is sheet row rr + 1
            put(rv$found, found_col, rr + 1)
            put(rv$links, links_col, rr + 1)
          }
          n_written <- n_written + 1
          next
        }
        same_country <- which(gsub("[^a-z]", "", tolower(countries)) ==
                              gsub("[^a-z]", "", tolower(sub(" \\(Federal\\)", "", per_site$Country[i]))))
        if (length(same_country) > 0) {                      # 2. a second website of a country in the map
          rr <- same_country[1]
          extra_lines[[as.character(rr)]] <- c(extra_lines[[as.character(rr)]],
            sprintf("Also searched %s: %s%s", per_site$Website[i], rv$found,
                    if (nzchar(rv$links)) paste0("\n", rv$links) else ""))
          n_written <- n_written + 1
          next
        }
        new_rows <- c(new_rows, i)                           # 3. a country not in the map yet
      }
      for (rr in names(extra_lines)) {                       # add the second websites under the first
        r_i <- as.integer(rr)
        links_now <- tryCatch(openxlsx::read.xlsx(map_wb, sheet = MAP_SHEET, rows = r_i + 1, cols = links_col,
                                                  colNames = FALSE), error = function(e) NULL)
        links_now <- if (!is.null(links_now) && nrow(links_now) > 0) as_text(links_now[[1]][1]) else ""
        links_now <- sub("\n?Also searched .*$", "", links_now)   # a re-run replaces the old lines
        put(paste(c(if (nzchar(links_now)) links_now, extra_lines[[rr]]), collapse = "\n"), links_col, r_i + 1)
      }
      next_row <- nrow(map) + 2                              # the first empty sheet row
      for (i in new_rows) {
        rv <- result_of(i)
        if (!is.na(col_of("Country_or_Area")))                 put(per_site$Country[i], col_of("Country_or_Area"), next_row)
        if (!is.na(col_of("Region Name")))                     put(per_site$Region[i], col_of("Region Name"), next_row)
        if (!is.na(col_of("Ministry of Health website")))      put(paste0("https://", per_site$Website[i]), col_of("Ministry of Health website"), next_row)
        put(per_site$Website[i], key_col, next_row)
        put(rv$found, found_col, next_row)
        put(rv$links, links_col, next_row)
        rate_col <- col_of("R_Overdoses"); num_col <- col_of("Num_Overdoses"); pop_col <- col_of("Population")
        if (!any(is.na(c(rate_col, num_col, pop_col))))
          openxlsx::writeFormula(map_wb, MAP_SHEET, sprintf("(%s%d/%s%d)*100000", openxlsx::int2col(num_col), next_row,
                                 openxlsx::int2col(pop_col), next_row), startCol = rate_col, startRow = next_row)
        next_row <- next_row + 1
        n_written <- n_written + 1
      }
      if (length(new_rows) > 0) cat(sprintf("New rows added to the map (countries not in it yet): %s\n",
                                            paste(per_site$Country[new_rows], collapse = ", ")))

      # ---- 8. Fill in the overdose columns (NUMBERS_FROM) ------------------------------------
      # The answers for each page come from the answers file (filled in from the page texts) or
      # from an AI model. The newest year with a national number of overdose deaths is written into the map when the
      # map has no data for that country yet, or only OLDER data. What was written, the page it came
      # from and the old values it replaced are in 'Figures: details'.
      if (NUMBERS_FROM %in% c("file", "ai")) {
        if (NUMBERS_FROM == "ai" && !nzchar(Sys.getenv("ANTHROPIC_API_KEY"))) {
          message("NUMBERS_FROM is \"ai\" but there is no ANTHROPIC_API_KEY in ~/.Renviron, so no numbers were filled in.")
        } else if (NUMBERS_FROM == "file" && !file.exists(NUMBERS_FILE)) {
          message("NUMBERS_FROM is \"file\" but there is no answers file yet: ", NUMBERS_FILE)
        } else {
          ai_folder <- file.path("saved_search_replies", paste0(UPDATE_NAME, "_overdose_ai"))
          num <- function(x) { if (is.null(x) || length(x) == 0) return(NA_real_); suppressWarnings(as.numeric(x[[1]])) }
          yes_no <- function(x) if (!is.null(x) && length(x) > 0 && isTRUE(as.logical(x[[1]]))) "Yes" else "No"
          cols <- list(source = "Govt Overdose Mortality Source (link)", exists = "Does overdose mortality report exist?",
                       by_drug = "Does drug overdose report break down by drugs?", fent = "Does drug overdose report specify by fentanyl?",
                       year = "Data year", pop = "Population", rate = "R_Overdoses")
          count_cols <- c(overdoses = "Num_Overdoses", synthetic_opioids = "Num_Synthetic Opioids", opioids = "Num_Opioids",
                          tramadol = "# Tramadol", fentanyl = "Num_Fentanyl", heroin = "# Heroin",
                          prescription_opioids = "# Prescription Opioids", methadone = "# Methadone",
                          methamphetamine = "# Methamphetamine", cocaine = "# Cocaine", benzodiazepines = "# Benzodiazepines")
          rate_of <- c("R Synthetic Opioids" = "Num_Synthetic Opioids", "R Opioids" = "Num_Opioids", "R_Fentanyl" = "Num_Fentanyl",
                       "R Heroin" = "# Heroin", "R Prescription Opioids" = "# Prescription Opioids",
                       "R Methamphetamine" = "# Methamphetamine", "R Cocaine" = "# Cocaine", "R Benzodiazepines" = "# Benzodiazepines")
          clean_name <- function(x) trimws(gsub("\u00a0", " ", x))
          ci <- function(name) match(clean_name(name), clean_name(names(map)))
          if (any(is.na(vapply(c(unlist(cols), count_cols), ci, integer(1))))) {
            message("The map is missing some of the overdose columns, so nothing was filled in.")
          } else {
            note_col <- ci("Figures: details")
            if (is.na(note_col)) {                         # add the column the first time
              note_col <- ncol(map) + 1
              put("Figures: details", note_col, 1)
            }
            src_col <- ci("Figures: source")
            if (is.na(src_col)) {                          # add the column the first time
              src_col <- max(ncol(map), note_col) + 1
              put("Figures: source", src_col, 1)
            }
            src_now  <- if (src_col <= ncol(map)) as_text(map[[src_col]]) else rep("", nrow(map))
            note_now <- if (note_col <= ncol(map)) as_text(map[[note_col]]) else rep("", nrow(map))
            # where a figure comes from, in words, from its link
            source_label <- function(link, ministry_site) {
              l <- tolower(link)
              known <- c("who.int" = "WHO Mortality Database (death registration)", "euda.europa.eu" = "EUDA (EU drugs agency)",
                         "emcdda" = "EUDA (EU drugs agency)", "cdc.gov" = "National statistics: CDC",
                         "ons.gov.uk" = "National statistics: ONS", "nrscotland" = "National statistics: National Records of Scotland",
                         "nisra" = "National statistics: NISRA", "aihw.gov.au" = "National statistics: AIHW",
                         "health-infobase.canada" = "National statistics: Health Infobase Canada",
                         "statista" = "Statista", "gob.mx" = "Government report: Secretaria de Salud",
                         "argentina.gob.ar" = "Government report: SEDRONAR")
              for (k in names(known)) if (grepl(k, l, fixed = TRUE)) return(known[[k]])
              host <- sub("/.*$", "", sub("^https?://(www\\.)?", "", l))
              if (nzchar(host) && nzchar(ministry_site) && startsWith(normalise_site(ministry_site), host)) return("Ministry website")
              if (grepl("news|1news|globalnews|press", host)) return("News report")
              if (nzchar(host)) paste("Other:", host) else ""
            }
            full_note <- function(best, y, pop, old_year, old_n) paste0(
              format(Sys.Date(), "%d %b %Y"), ": ", y, ", ", format(num(best$counts$overdoses), big.mark = ","),
              " overdose deaths. Source: ", best$url, ". Quote: \"", best$evidence %||% "", "\". ", best$notes %||% "",
              if (is.na(pop)) " Population: fill in by hand." else " Population: World Bank.",
              if (!is.na(old_year)) paste0(" Replaced the earlier data: ", old_year, ", ", old_n, " deaths.") else "")
            iso3 <- as_text(map[[ci("ISO-alpha3 Code")]]); iso2 <- as_text(map[[ci("ISO-alpha2 Code")]])
            names_in_map <- as_text(map[[ci("Country_or_Area")]])

            if (NUMBERS_FROM == "file") {
              # the answers file: one row per page; empty rows (pages not read yet) are skipped
              tab <- read_csv_text(NUMBERS_FILE)
              is_yes <- function(x) tolower(trimws(x)) %in% c("yes", "y", "true")
              tab <- tab[nzchar(trimws(tab$reports_overdose_deaths)), , drop = FALSE]
              answers <- lapply(seq_len(nrow(tab)), function(k) list(
                read = TRUE, url = tab$link[k], site = tab$site[k],
                reports_overdose_deaths = is_yes(tab$reports_overdose_deaths[k]),
                breaks_down_by_drug = is_yes(tab$breaks_down_by_drug[k]),
                specifies_fentanyl = is_yes(tab$specifies_fentanyl[k]),
                data_year = suppressWarnings(as.numeric(tab$data_year[k])),
                counts = lapply(setNames(names(count_cols), names(count_cols)),
                                function(nm) suppressWarnings(as.numeric(gsub("[^0-9.]", "", tab[[nm]][k])))),
                evidence = tab$evidence[k], notes = tab$notes[k]))
              cat(sprintf("\nAnswers file: %d pages answered (%s).\n", length(answers), NUMBERS_FILE))
            } else {
              cached <- vapply(to_read$link, function(u) file.exists(file.path(ai_folder,
                          paste0(substr(as.character(openssl::md5(paste(AI_MODEL, u))), 1, 16), ".json"))), logical(1))
              cat(sprintf("\nReading pages with the AI model: %d pages (%d already read, free; %d new, about US$%.0f-%.0f).\n",
                          nrow(to_read), sum(cached), sum(!cached), sum(!cached) * 0.01, sum(!cached) * 0.02))
              if (sum(!cached) > AI_MAX_PAGES) {
                message("More new pages than AI_MAX_PAGES (", AI_MAX_PAGES, "): only the first ones are read this run.")
              }
              answers <- list(); n_new <- 0
              for (k in seq_len(nrow(to_read))) {
                if (!cached[k]) { if (n_new >= AI_MAX_PAGES) next; n_new <- n_new + 1 }
                words <- overdose_words_for(to_read$language[k], terms)
                a <- ai_read_page(to_read$link[k], to_read$country[k], words, ai_folder, AI_MODEL)
                a$site <- to_read$site[k]
                answers[[length(answers) + 1]] <- a
                if (!cached[k]) cat(sprintf("  read %d/%d  %s\n", k, nrow(to_read), substr(to_read$link[k], 1, 90)))
              }
            }

            n_filled <- 0
            # ---- EUDA: drug-induced deaths by country, straight from EUDA's own table ----
            if (USE_EUDA) {
              # a EUDA annex table saved in the folder under its own name is used too (the newest report first)
              saved <- unique(list.files(c(SOURCES_FOLDER, OUT_FOLDER), "annex-table-6.*\\.csv$", full.names = TRUE, recursive = TRUE))
              saved <- saved[!grepl("_to_delete", saved)]
              saved <- saved[order(basename(saved), decreasing = TRUE)]
              if (!file.exists(EUDA_FILE) && length(saved) > 0) EUDA_FILE <- saved[1]
              dir.create(dirname(EUDA_FILE), recursive = TRUE, showWarnings = FALSE)
              if (!file.exists(EUDA_FILE) && nzchar(EUDA_URL))
                tryCatch({          # with a browser-like name: the EUDA website refuses R's default one
                  resp <- httr2::request(EUDA_URL) |>
                    httr2::req_user_agent("Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/124.0 Safari/537.36") |>
                    httr2::req_timeout(60) |> httr2::req_perform()
                  writeBin(httr2::resp_body_raw(resp), EUDA_FILE)
                }, error = function(e) message("Could not download the EUDA table (", conditionMessage(e),
                                               "). Open EUDA_URL in your browser, save the file into the Overdose check folder as '",
                                               basename(EUDA_FILE), "', and run again."))
              if (!file.exists(EUDA_FILE)) {
                message("No EUDA table (", EUDA_FILE, "), so no European figures were added from EUDA.")
              } else {
                eu <- read_csv_text(EUDA_FILE)
                low <- tolower(names(eu))
                c_col <- which(grepl("country", low))[1]; if (is.na(c_col)) c_col <- 1
                d_col <- which(grepl("drug.induced|deaths", low) & !grepl("rate|million|percent|%|year|hiv", low))[1]
                y_cols <- which(grepl("year", low))
                y_col <- if (length(y_cols)) y_cols[which.min(abs(y_cols - d_col))] else NA
                if (is.na(d_col) || is.na(y_col)) {
                  message("The EUDA table does not have the expected columns (country, year, drug-induced deaths); it was not used.")
                } else {
                  euda_link <- if (nzchar(EUDA_URL)) EUDA_URL else EUDA_FILE
                  n_eu <- 0
                  for (k in seq_len(nrow(eu))) {
                    cn <- trimws(eu[[c_col]][k])
                    n  <- suppressWarnings(as.numeric(gsub("[^0-9]", "", eu[[d_col]][k])))
                    y  <- suppressWarnings(as.numeric(gsub("[^0-9]", "", eu[[y_col]][k])))
                    rr <- which(countries == cn | trimws(gsub("\u00a0", " ", names_in_map)) == cn)[1]
                    if (is.na(rr) || is.na(n) || is.na(y) || !nzchar(keys[rr])) next
                    answers[[length(answers) + 1]] <- list(
                      read = TRUE, url = euda_link, site = as_text(map[[key_col]][rr]),
                      reports_overdose_deaths = TRUE, breaks_down_by_drug = TRUE, specifies_fentanyl = FALSE,
                      data_year = y, counts = list(overdoses = n),
                      evidence = paste0(cn, ", ", y, ": ", n, " drug-induced deaths (EUDA table: ", names(eu)[d_col], ")"),
                      notes = "EUDA drug-induced deaths (European Drug Report annex table; EU definition). The team's earlier European figures came from the EUDA DRD-2 table.")
                    n_eu <- n_eu + 1
                  }
                  cat(sprintf("EUDA table (%s): figures for %d countries.\n", basename(EUDA_FILE), n_eu))
                }
              }
            }


            # ---- WHO Mortality Database: countries with no figure from the sources above ----
            if (USE_WHO) {
              who_dir <- file.path(SOURCES_FOLDER, "WHO mortality database")
              who_read <- function(stem) {        # a WHO file, zipped or not; NULL if not there
                f <- list.files(who_dir, stem, full.names = TRUE, ignore.case = TRUE)
                if (length(f) == 0) return(NULL)
                f <- f[1]
                if (grepl("\\.zip$", f, ignore.case = TRUE)) {
                  inner <- utils::unzip(f, list = TRUE)$Name[1]
                  con <- unz(f, inner)
                } else con <- f
                utils::read.csv(con, colClasses = "character", check.names = FALSE, stringsAsFactors = FALSE)
              }
              parts <- Filter(Negate(is.null), lapply(c("Morticd10_part5", "Morticd10_part6"), who_read))
              cc <- who_read("country_codes")
              if (length(parts) == 0 || is.null(cc)) {
                message("WHO: Morticd10_part5/part6 and Country_codes are not in ", who_dir, ", so the WHO step was skipped.")
              } else {
                who <- do.call(rbind, lapply(parts, function(d) d[, c("Country", "Admin1", "SubDiv", "Year", "List", "Cause", "Deaths1")[
                         c("Country", "Admin1", "SubDiv", "Year", "List", "Cause", "Deaths1") %in% names(d)], drop = FALSE]))
                if (!"SubDiv" %in% names(who)) who$SubDiv <- ""
                who <- who[!nzchar(trimws(who$Admin1)) & !nzchar(trimws(who$SubDiv)) & who$List %in% c("103", "104", "10M"), , drop = FALSE]
                code3 <- substr(who$Cause, 1, 3)
                # narcotics and hallucinogens (X42, X62, Y12) + drug-use disorders (F11-F16, F19):
                # close to the EU definition (tested against the EUDA figures: median 0.95 of EUDA)
                poison <- code3 %in% c("X42", "X62", "Y12", paste0("F1", 1:6), "F19")
                who$Year <- as.numeric(who$Year)
                last <- stats::aggregate(Year ~ Country, data = who, FUN = max)   # each country's latest year of data
                # deaths from an unspecified drug (X44, X64, Y14): not counted, but noted on the row
                unspec <- who[code3 %in% c("X44", "X64", "Y14"), , drop = FALSE]
                unspec$Deaths1 <- suppressWarnings(as.numeric(unspec$Deaths1))
                unspec <- if (nrow(unspec) > 0) stats::aggregate(Deaths1 ~ Country + Year, data = unspec, FUN = sum) else
                  data.frame(Country = character(0), Year = numeric(0), Deaths1 = numeric(0))
                names(unspec)[3] <- "Unspecified"
                who <- who[poison, , drop = FALSE]
                who$Deaths1 <- suppressWarnings(as.numeric(who$Deaths1))
                tot <- if (nrow(who) > 0) stats::aggregate(Deaths1 ~ Country + Year, data = who, FUN = sum) else
                  data.frame(Country = character(0), Year = numeric(0), Deaths1 = numeric(0))
                tot <- merge(last, tot, by = c("Country", "Year"), all.x = TRUE)    # no such deaths that year = 0
                tot$Deaths1[is.na(tot$Deaths1)] <- 0
                tot <- merge(tot, unspec, by = c("Country", "Year"), all.x = TRUE)
                tot$Unspecified[is.na(tot$Unspecified)] <- 0
                tot <- tot[order(tot$Country, -tot$Year), ]
                tot <- tot[!duplicated(tot$Country), , drop = FALSE]          # each country's latest year
                names(cc) <- tolower(names(cc))
                cc_name <- setNames(trimws(cc[[setdiff(names(cc), "country")[1]]]), cc$country)
                simple <- function(x) {
                  x <- iconv(x, "UTF-8", "ASCII//TRANSLIT"); x[is.na(x)] <- ""
                  x <- gsub("&", " and ", tolower(x))
                  x <- gsub("\\(federal\\)|\\bthe\\b", "", x)
                  gsub("[^a-z]", "", x)
                }
                # WHO names that differ from the map's names
                who_alias <- c("Czech Republic" = "Czechia", "Turkey" = "Turkiye", "Hong Kong SAR" = "Hong Kong",
                               "Iran (Islamic Republic of)" = "Islamic Republic of Iran",
                               "Micronesia (Federated States of)" = "Federated States of Micronesia",
                               "Libyan Arab Jamahiriya" = "Libya", "Puerto Rico" = "Commonwealth of Puerto Rico",
                               "Saint Vincent and Grenadines" = "Saint Vincent and the Grenadines",
                               "Venezuela (Bolivarian Republic of)" = "Bolivarian Republic of Venezuela",
                               "Bolivia (Plurinational State of)" = "Plurinational State of Bolivia",
                               "United Kingdom, Scotland" = "Scotland", "United Kingdom, Northern Ireland" = "Northern Ireland")
                has_figure <- unique(vapply(Filter(function(a) isTRUE(a$reports_overdose_deaths) &&
                                     !is.na(num(a$counts$overdoses)), answers),
                                     function(a) normalise_site(as.character(a$site)), character(1)))
                map_names <- simple(paste(countries))
                map_names2 <- simple(names_in_map)
                n_who <- 0
                for (k in seq_len(nrow(tot))) {
                  wn <- if (tot$Country[k] %in% names(cc_name)) cc_name[[tot$Country[k]]] else ""
                  if (!nzchar(wn)) next
                  if (wn %in% names(who_alias)) wn <- who_alias[[wn]]
                  rr <- which(map_names == simple(wn) | map_names2 == simple(wn))[1]
                  if (is.na(rr) || !nzchar(keys[rr]) || keys[rr] %in% has_figure) next
                  answers[[length(answers) + 1]] <- list(
                    read = TRUE, url = "https://www.who.int/data/data-collection-tools/who-mortality-database",
                    site = as_text(map[[key_col]][rr]), reports_overdose_deaths = TRUE, breaks_down_by_drug = FALSE,
                    specifies_fentanyl = FALSE, data_year = tot$Year[k], counts = list(overdoses = tot$Deaths1[k]),
                    evidence = paste0(wn, ", ", tot$Year[k], ": ", tot$Deaths1[k],
                                      " deaths from narcotics, hallucinogens or drug-use disorders (ICD-10 X42, X62, Y12, F11-F16, F19)"),
                    notes = paste0("WHO Mortality Database (official death registration). Close to the EU definition of drug-induced deaths: narcotics (including prescription opioids and methadone), hallucinogens and drug-use disorders, any intent; poisonings by ordinary medicines and by an unspecified drug are not counted, so it can be lower than the true number. No split by drug.",
                                   if (tot$Unspecified[k] > 0) paste0(" WHO also records ", tot$Unspecified[k], " deaths from an unspecified drug that year (X44, X64, Y14), not counted here.") else ""))
                  n_who <- n_who + 1
                }
                cat(sprintf("WHO Mortality Database: figures for %d more countries.\n", n_who))
              }
            }

            answered_sites <- unique(vapply(answers, function(a) as.character(a$site), character(1)))
            for (s in answered_sites) {
              rows_in_map <- which(keys == normalise_site(s))
              if (length(rows_in_map) == 0) next
              mine <- Filter(function(a) identical(normalise_site(a$site), normalise_site(s)) && isTRUE(a$read), answers)
              if (length(mine) == 0) next
              has_number <- Filter(function(a) isTRUE(a$reports_overdose_deaths) && !is.na(num(a$counts$overdoses)), mine)
              best <- NULL
              if (length(has_number) > 0) {
                yrs <- vapply(has_number, function(a) num(a$data_year), numeric(1)); yrs[is.na(yrs)] <- -Inf
                best <- has_number[[which.max(yrs)]]
              }
              for (rr in rows_in_map) {
                sr <- rr + 1
                old_year <- suppressWarnings(as.numeric(as_text(map[[ci("Data year")]][rr])))
                old_n    <- as_text(map[[ci("Num_Overdoses")]][rr])
                # a WHO figure written by an earlier run with the old, broader definition is replaced too
                # (or refreshed when its note or population is out of date)
                same_fig <- !is.null(best) && identical(num(best$data_year), old_year) &&
                            isTRUE(all.equal(num(old_n), num(best$counts$overdoses)))
                who_redo <- !is.null(best) && grepl("who.int", best$url %||% "", fixed = TRUE) &&
                            identical(as_text(map[[ci(cols$source)]][rr]), best$url) &&
                            (!same_fig || !grepl(best$notes %||% "", note_now[rr], fixed = TRUE) ||
                             !nzchar(as_text(map[[ci(cols$pop)]][rr])))
                if (!is.null(best) && !is.na(num(best$data_year)) && (is.na(old_year) || num(best$data_year) > old_year || who_redo)) {
                  y <- num(best$data_year)
                  # clear the old numbers and rates first, so old and new figures are never mixed
                  openxlsx::deleteData(map_wb, MAP_SHEET, rows = sr, gridExpand = TRUE,
                    cols = vapply(c(cols$pop, unname(count_cols), names(rate_of)), ci, integer(1)))
                  put(best$url, ci(cols$source), sr)
                  put("Yes", ci(cols$exists), sr)
                  put(yes_no(best$breaks_down_by_drug), ci(cols$by_drug), sr)
                  put(yes_no(best$specifies_fentanyl), ci(cols$fent), sr)
                  put(y, ci(cols$year), sr)
                  uk_part <- grepl("-", iso2[rr]) || grepl("United Kingdom \u2013|Scotland|England|Wales|Northern Ireland",
                                                          paste(names_in_map[rr], countries[rr]))
                  pop <- if (!uk_part && nzchar(iso3[rr])) population_of(iso3[rr], y) else NA_real_
                  if (!is.na(pop)) put(pop, ci(cols$pop), sr)
                  for (nm in names(count_cols)) if (!is.na(num(best$counts[[nm]]))) put(num(best$counts[[nm]]), ci(count_cols[[nm]]), sr)
                  pop_letter <- openxlsx::int2col(ci(cols$pop))
                  openxlsx::writeFormula(map_wb, MAP_SHEET, sprintf("(%s%d/%s%d)*100000",
                    openxlsx::int2col(ci("Num_Overdoses")), sr, pop_letter, sr), startCol = ci(cols$rate), startRow = sr)
                  for (rc in names(rate_of)) {
                    if (!is.na(num(best$counts[[names(count_cols)[count_cols == rate_of[[rc]]]]]))) {
                      openxlsx::writeFormula(map_wb, MAP_SHEET, sprintf("(%s%d/%s%d)*100000",
                        openxlsx::int2col(ci(rate_of[[rc]])), sr, pop_letter, sr), startCol = ci(rc), startRow = sr)
                    }
                  }
                  if (who_redo && same_fig) {        # same figure: keep what the note said it replaced
                    note_txt <- full_note(best, y, pop, NA, "")
                    kept <- regmatches(note_now[rr], regexpr("Replaced the earlier [^:]*: [^,]*, [0-9,.]+ deaths\\.", note_now[rr]))
                    if (length(kept) == 1) note_txt <- paste(note_txt, kept)
                  } else {
                    note_txt <- full_note(best, y, pop, old_year, old_n)
                    if (who_redo) note_txt <- sub("Replaced the earlier data:", "Replaced the earlier WHO count, which also included poisonings by ordinary medicines:", note_txt, fixed = TRUE)
                  }
                  put(note_txt, note_col, sr)
                  src_now[rr] <- source_label(best$url, keys[rr]); put(src_now[rr], src_col, sr)
                  n_filled <- n_filled + 1
                } else if (is.na(old_year)) {
                  # no newer numbers: fill only empty cells, so nothing the team wrote is lost
                  report <- Filter(function(a) isTRUE(a$reports_overdose_deaths), mine)
                  exists_now <- as_text(map[[ci(cols$exists)]][rr])
                  if (exists_now == "No (not found on the ministry website)") exists_now <- ""   # written by an earlier run
                  if (!nzchar(exists_now)) {
                    put(if (length(report) > 0) "Yes" else "No", ci(cols$exists), sr)
                    if (length(report) == 0) {            # the team's way of writing 'no report'
                      if (!nzchar(as_text(map[[ci(cols$by_drug)]][rr]))) put("N/A", ci(cols$by_drug), sr)
                      if (!nzchar(as_text(map[[ci(cols$fent)]][rr])))    put("N/A", ci(cols$fent), sr)
                    }
                    if (length(report) > 0 && !nzchar(as_text(map[[ci(cols$source)]][rr]))) put(report[[1]]$url, ci(cols$source), sr)
                  }
                  put(paste0(format(Sys.Date(), "%d %b %Y"), ": no national number of overdose deaths found in the ",
                             length(mine), " pages read."), note_col, sr)
                } else if (!is.null(best) && identical(num(best$data_year), old_year) &&
                           identical(as_text(map[[ci(cols$source)]][rr]), best$url)) {
                  # the figure in the map is this one, written by an earlier run: keep its details
                  if (!grepl("Source:", note_now[rr], fixed = TRUE)) {
                    pop_now <- suppressWarnings(as.numeric(as_text(map[[ci(cols$pop)]][rr])))
                    put(full_note(best, old_year, pop_now, NA, ""), note_col, sr)
                  }
                  src_now[rr] <- source_label(best$url, keys[rr]); put(src_now[rr], src_col, sr)
                } else if (!grepl("Source:", note_now[rr], fixed = TRUE)) {
                  put(paste0(format(Sys.Date(), "%d %b %Y"), ": nothing newer than the ", old_year, " data already in the map."),
                      note_col, sr)
                }
              }
            }
            # rows whose figures are still the team's own
            year_now <- as_text(map[[ci("Data year")]])
            for (rr in which(nzchar(year_now) & !nzchar(src_now))) put("Team's earlier search", src_col, rr + 1)
            cat(sprintf("Overdose numbers written for %d countries (newer than what the map had). Check every one.\n", n_filled))
          }
        }
      }

      backup <- sub("\\.xlsx$", " (copy before overdose check).xlsx", MAP_FILE)
      file.copy(MAP_FILE, backup, overwrite = TRUE)
      ok <- tryCatch({ openxlsx::saveWorkbook(map_wb, MAP_FILE, overwrite = TRUE); TRUE }, error = function(e) FALSE)
      if (isTRUE(ok)) {   # safety check: openxlsx can damage some text cells when it re-saves a workbook
        chk <- unlist(openxlsx::read.xlsx(MAP_FILE, sheet = MAP_SHEET, colNames = FALSE))
        if (any(grepl("^xml:space=", chk))) {
          file.copy(backup, MAP_FILE, overwrite = TRUE); ok <- NA
          message("Saving damaged some text in the map, so the copy from before was put back. ",
                  "The results are still in 'Overdose check of health websites'. Ask for help.")
        }
      }
      if (isTRUE(ok)) {
        remove_missing_parts(MAP_FILE)   # so Excel opens it without a 'repair' message
        cat(sprintf("Country overdose map updated: %d websites written into %s\n", n_written, MAP_FILE))
      } else if (isFALSE(ok)) {
        message("Could not save the map - is it open in Excel? Close it and run this script again (the searches are saved, so it is free).")
      }
    }
  }

  cat(sprintf("\nDone. %d of %d websites have overdose pages. Credits spent: %d.\nSaved: %s\n",
              sum(per_site$`Overdose pages found?` == "Yes"), nrow(sites), r$credits, out_file))
}
