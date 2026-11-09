# =============================================================================
# preview_helpers.R  -  two helpers for the results to screen (5_search_all_countries.R):
#   opens_from_here()  does each link open from THIS computer? (some government websites block
#                      visitors from abroad, e.g. moh.am from Australia)
#   to_english()       Google's title and snippet in English, so results can be screened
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

# Translate texts into English with Google Translate: the Google Cloud API if a key is in
# .Renviron (GOOGLE_TRANSLATE_API_KEY), else the free web service, 20 texts per request.
# Only texts marked 'translate' (local-language results, or non-English letters) are sent;
# the others come back unchanged. If Google refuses (too many requests), the
# rest are left blank and are done next time the script runs.
to_english <- function(texts, translate = grepl("[^ -~]", texts)) {
  file <- file.path(SAVED_REPLIES_FOLDER, "translations_to_english.csv")
  done <- if (file.exists(file)) read_csv_text(file) else data.frame(text = character(0), english = character(0))
  clean <- trimws(gsub("\\s+", " ", texts))
  todo <- setdiff(unique(clean[nzchar(clean) & translate]), done$text)   # local-language results only
  key <- Sys.getenv("GOOGLE_TRANSLATE_API_KEY")
  if (length(todo) > 0) {
    cat(sprintf("Translating %d title(s)/snippet(s) into English ...\n", length(todo)))
    for (part in split(todo, ceiling(seq_along(todo) / 20))) {
      eng <- tryCatch({
        if (nzchar(key)) {
          r <- httr2::request("https://translation.googleapis.com/language/translate/v2") |>
            httr2::req_url_query(key = key) |>
            httr2::req_body_json(list(q = as.list(part), target = "en", format = "text")) |> httr2::req_perform()
          vapply(httr2::resp_body_json(r)$data$translations, function(x) x$translatedText, character(1))
        } else {
          Sys.sleep(2)
          r <- httr2::request("https://translate.googleapis.com/translate_a/single") |>
            httr2::req_url_query(client = "gtx", sl = "auto", tl = "en", dt = "t") |>
            httr2::req_body_form(q = paste(part, collapse = "\n")) |>     # sent in the body: long texts fit
            httr2::req_perform()
          bits <- jsonlite::fromJSON(httr2::resp_body_string(r, encoding = "UTF-8"), simplifyVector = FALSE)[[1]]
          out <- trimws(strsplit(paste(vapply(bits, function(b) b[[1]] %||% "", character(1)), collapse = ""), "\n")[[1]])
          out <- out[nzchar(out)]
          if (length(out) != length(part)) stop("lines did not come back one-for-one")
          out
        }
      }, error = function(e) { message("  translation stopped: ", conditionMessage(e), " (the rest is done next time)"); NULL })
      if (is.null(eng)) break
      done <- rbind(done, data.frame(text = part, english = eng, stringsAsFactors = FALSE))
      dir.create(SAVED_REPLIES_FOLDER, recursive = TRUE, showWarnings = FALSE)
      write_csv_excel(done, file)
    }
  }
  eng <- done$english[match(clean, done$text)]
  ifelse(!translate, clean, ifelse(is.na(eng), "", eng))
}
