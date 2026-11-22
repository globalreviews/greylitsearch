# =============================================================================
# preview_helpers.R  -  two helpers for the results to screen (5_search_all_countries.R):
#   opens_from_here()  does each link open from THIS computer? (some government websites block
#                      visitors from abroad, e.g. moh.am from Australia)
#   to_english()       Google's title and snippet in English (Wikimedia MinT, then MyMemory), so results can be screened
#                      without opening them
# Both save their answers in saved_search_replies/<update>/, so re-runs are instant.
# No Serper credits.
# =============================================================================

# Open many links at once (10 at a time, 15 seconds each at most).
#   "Yes" | "No - page not found (404)" | "Could not open from here (blocked or no answer)"
opens_from_here <- function(links) {
  file <- file.path(SAVED_REPLIES_FOLDER, "opens_from_here.csv")
  done <- if (file.exists(file)) read_csv_text(file) else data.frame(link = character(0), opens = character(0))
  todo <- setdiff(unique(links[nzchar(links)]), done$link)
  if (length(todo) > 0) {
    cat(sprintf("Checking whether %d result link(s) open from this computer (free, about %d minute(s)) ...\n",
                length(todo), ceiling(length(todo) / 150)))
    for (part in split(todo, ceiling(seq_along(todo) / 100))) {
      reqs <- lapply(part, function(u) httr2::request(u) |> httr2::req_timeout(15) |>
                       httr2::req_user_agent("Mozilla/5.0 (link check for a research project)") |>
                       httr2::req_headers(Range = "bytes=0-2000") |>
                       httr2::req_error(is_error = function(r) FALSE))
      resps <- tryCatch(httr2::req_perform_parallel(reqs, on_error = "continue", max_active = 10, progress = FALSE),
                        error = function(e) httr2::req_perform_parallel(reqs, on_error = "continue"))   # older httr2
      ans <- vapply(resps, function(r) {
        if (!inherits(r, "httr2_response")) return("Could not open from here (blocked or no answer)")
        s <- httr2::resp_status(r)
        if (s < 400) "Yes" else if (s %in% c(404, 410)) "No - page not found (404)"
        else "Could not open from here (blocked or no answer)"
      }, character(1))
      done <- rbind(done, data.frame(link = part, opens = ans, stringsAsFactors = FALSE))
      dir.create(SAVED_REPLIES_FOLDER, recursive = TRUE, showWarnings = FALSE)
      write_csv_excel(done, file)
    }
  }
  out <- done$opens[match(links, done$link)]
  ifelse(is.na(out), "", out)
}

# Translate texts into English: Wikimedia's free translator (MinT, through the R package polyglotr),
# then MyMemory if MinT gives nothing. Free, no key; about 1 second per text. 'from' is each text's
# language (Google code, e.g. "lt"). Only texts marked 'translate' with a known language are sent;
# the others come back unchanged. Translations are saved (saved_search_replies/), so each text is
# translated once; anything not done yet is done the next time the script runs.
to_english <- function(texts, translate = grepl("[^ -~]", texts), from = rep("", length(texts))) {
  file <- file.path(SAVED_REPLIES_FOLDER, "translations_to_english.csv")
  done <- if (file.exists(file)) read_csv_text(file) else data.frame(text = character(0), english = character(0))
  clean <- trimws(gsub("\\s+", " ", texts))
  from  <- ifelse(is.na(from), "", from)
  todo  <- which(nzchar(clean) & translate & nzchar(from) & from != "en" & !clean %in% done$text & !duplicated(clean))
  if (length(todo) > 0) {
    cat(sprintf("Translating %d title(s)/snippet(s) into English (Wikimedia MinT, then MyMemory; about %d minute(s)) ...\n",
                length(todo), ceiling(length(todo) / 60)))
    if (!requireNamespace("polyglotr", quietly = TRUE))
      utils::install.packages("polyglotr", repos = "https://cloud.r-project.org", quiet = TRUE)
    mymemory <- function(text, lang) {
      req <- httr2::request("https://api.mymemory.translated.net/get") |>
        httr2::req_url_query(q = substr(text, 1, 450), langpair = paste0(lang, "|en"))
      if (nzchar(Sys.getenv("MYMEMORY_EMAIL"))) req <- httr2::req_url_query(req, de = Sys.getenv("MYMEMORY_EMAIL"))
      reply <- jsonlite::fromJSON(httr2::resp_body_string(httr2::req_perform(req), encoding = "UTF-8"), simplifyVector = FALSE)
      if (!identical(as.integer(reply$responseStatus), 200L)) "" else trimws(reply$responseData$translatedText %||% "")
    }
    new <- data.frame(text = character(0), english = character(0), stringsAsFactors = FALSE)
    for (k in seq_along(todo)) {
      i <- todo[k]
      Sys.sleep(0.5)                                          # be gentle: MinT is a free test service
      eng <- tryCatch(trimws(as.character(polyglotr::wmcloud_translate(clean[i], target_language = "en",
                                                                       source_language = from[i]))[1]),
                      error = function(e) "")
      if (is.na(eng) || !nzchar(eng)) eng <- tryCatch(mymemory(clean[i], from[i]), error = function(e) "")
      if (nzchar(eng)) new <- rbind(new, data.frame(text = clean[i], english = eng, stringsAsFactors = FALSE))
      if (k %% 25 == 0 || k == length(todo)) {               # saved as it goes: nothing is lost if stopped
        done <- rbind(done, new); new <- new[0, ]
        dir.create(SAVED_REPLIES_FOLDER, recursive = TRUE, showWarnings = FALSE)
        write_csv_excel(done, file)
      }
    }
  }
  eng <- done$english[match(clean, done$text)]
  ifelse(!translate, clean, ifelse(is.na(eng), "", eng))
}
