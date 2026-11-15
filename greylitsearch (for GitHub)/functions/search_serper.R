# =============================================================================
# search_serper.R  -  sending searches to Serper (the Google search service we pay for)
#
#   search_site(site, words, start, country, lang)   Tom's TASK 2: one page of results
#   run_searches(searches, depth, max_credits)       Tom's TASK 3: many searches, many pages
#
# Credits: 1 page of 10 results = 1 Serper credit.
# Saving credits: every reply is saved in saved_search_replies/. Before asking Serper,
# the code checks there first. The same search (same site, words, page, country and
# language) is never paid for twice - not even months later.
#
# The key: put SERPER_API_KEY=your-key in your own .Renviron file (see README.md).
# Only search_site() and read_serper_reply() know about Serper: to use a different
# service one day, only these two functions need rewriting.
# =============================================================================

RESULTS_PER_PAGE <- 10   # Serper gives 10 results per page
PAUSE_SECONDS    <- 1    # wait 1 second between paid searches, to be polite to the service

# The file name where the reply to one search is saved. The name is made from the search
# itself, so the same search always gets the same file name (that is how re-runs are free).
saved_reply_path <- function(site, words, start, country, lang) {
  fingerprint <- paste(site, words, start, country %||% "", lang %||% "", sep = "|")
  short_id <- substr(as.character(openssl::md5(fingerprint)), 1, 12)
  site_name <- gsub("^-+|-+$", "", gsub("[^a-z0-9]+", "-", tolower(site)))
  site_name <- ifelse(nzchar(site_name), site_name, "whole-web")   # a search with no website (Step C)
  file.path(SAVED_REPLIES_FOLDER, sprintf("%s_start%03d_%s.json", site_name, as.integer(start), short_id))
}

# ---------------------------------------------------------------- TASK 2

# One page of Google results for 'words' on one website.
#   site     e.g. "health.govt.nz" (a section is allowed: "gov.br/senappen");
#            "" searches the whole web (used by Step C of the full recall test)
#   words    the search words, WITHOUT site: (it is added here)
#   start    rank of the first result wanted: 1, 11, 21 ... 91
#   country  2-letter country code for Google, e.g. "nz" (optional)
#   lang     language of the search, e.g. "en", "zh-tw" (optional)
# Gives back: rows (rank, title, snippet, link, on_site), credits spent (0 if the reply was
# already saved), and the name of the saved reply file.
search_site <- function(site, words, start = 1, country = "", lang = "") {
  # Google's country/language setting (e.g. Hong Kong + English) can cut a site search off
  # at 10 results. A script can switch it off with USE_COUNTRY_SETTING <- FALSE.
  if (!isTRUE(get0("USE_COUNTRY_SETTING", ifnotfound = TRUE))) { country <- ""; lang <- "" }
  dir.create(SAVED_REPLIES_FOLDER, recursive = TRUE, showWarnings = FALSE)
  reply_file <- saved_reply_path(site, words, start, country, lang)
  credits <- 0

  if (!file.exists(reply_file)) {
    # ---- the only part that talks to Serper ----
    key <- Sys.getenv("SERPER_API_KEY")
    if (!nzchar(key)) stop("No SERPER_API_KEY found. See README.md, 'Get started'.")
    body <- list(q = if (nzchar(site)) paste0(words, " site:", site) else words,
                 page = (start - 1) %/% RESULTS_PER_PAGE + 1)
    if (nzchar(country %||% "")) body$gl <- country
    if (nzchar(lang %||% ""))    body$hl <- lang
    reply <- request("https://google.serper.dev/search") |>
      req_headers(`X-API-KEY` = key) |>
      req_body_json(body, auto_unbox = TRUE) |>
      req_timeout(60) |>
      req_retry(max_tries = 3) |>
      req_perform()
    text <- resp_body_string(reply, encoding = "UTF-8")
    writeBin(charToRaw(enc2utf8(text)), reply_file)      # save the untouched reply
    credits <- fromJSON(text, simplifyVector = FALSE)$credits %||% 1
    # --------------------------------------------
  }

  reply <- fromJSON(read_text_utf8(reply_file), simplifyVector = FALSE)
  rows <- read_serper_reply(reply, start)
  rows$on_site <- vapply(rows$link, on_site, logical(1), site = site, USE.NAMES = FALSE)
  list(rows = rows, credits = credits, reply_file = basename(reply_file))
}

# Turn Serper's reply into a simple table: rank, title, snippet, link.
read_serper_reply <- function(reply, start) {
  results <- reply$organic %||% list()
  if (length(results) == 0) {
    return(data.frame(rank = integer(0), title = character(0), snippet = character(0),
                      link = character(0), stringsAsFactors = FALSE))
  }
  data.frame(rank    = start + seq_along(results) - 1L,
             title   = vapply(results, function(r) r$title   %||% "", character(1)),
             snippet = vapply(results, function(r) r$snippet %||% "", character(1)),
             link    = vapply(results, function(r) r$link    %||% "", character(1)),
             stringsAsFactors = FALSE)
}

# ---------------------------------------------------------------- TASK 3

# Run a list of searches, page by page.
#   searches      a table with one row per search and the columns
#                    site, words, label, country, lang   (+ any extra columns, e.g. doc_id)
#   depth         deepest rank to look at: 10, 50 or 100
#   max_credits   safety cap: stop everything once this many credits are spent
#   still_needed  (optional) a function that says which searches are still worth going
#                 deeper for. Searches go to rank 10 first; then, only if still_needed()
#                 says so, to rank 50; then to rank 100. Without it, every search goes to 'depth'.
# A search also stops early when Google runs out of results (a page with fewer than 10
# results, or none on the site).
# Gives back: results (one row per result), log (one row per page) and credits spent.
run_searches <- function(searches, depth = 100, max_credits = 500, still_needed = NULL) {
  if (nrow(searches) == 0) return(list(results = data.frame(), log = data.frame(), credits = 0))
  steps <- sort(unique(c(intersect(c(10, 50, 100), seq_len(depth)), depth)))
  pages_done <- rep(0, nrow(searches))      # how many pages each search has had so far
  finished   <- rep(FALSE, nrow(searches))  # TRUE once Google has run out of results
  results <- list(); log <- list(); spent <- 0; stop_everything <- FALSE

  for (step in steps) {
    to_do <- which(!finished & pages_done * RESULTS_PER_PAGE < step)
    if (!is.null(still_needed) && step > steps[1] && length(to_do) > 0) {
      so_far <- if (length(results)) do.call(rbind, results) else data.frame()
      to_do <- to_do[still_needed(so_far, searches[to_do, , drop = FALSE])]
    }
    if (length(to_do) > 0) cat(sprintf("  -- to rank %d: %d search(es)\n", step, length(to_do)))

    for (i in to_do) {
      s <- searches[i, , drop = FALSE]
      first_page_start <- pages_done[i] * RESULTS_PER_PAGE + 1
      for (start in seq(first_page_start, step, by = RESULTS_PER_PAGE)) {
        if (spent >= max_credits) {
          message("Safety cap of ", max_credits, " credits reached - stopping.")
          stop_everything <- TRUE
          break
        }
        page <- tryCatch(search_site(s$site, s$words, start, s$country, s$lang),
                         error = function(e) e)
        status <- "ok"; problem <- ""
        if (inherits(page, "error")) {
          status <- "error"; problem <- substr(conditionMessage(page), 1, 300)
          page <- list(rows = data.frame(), credits = 0, reply_file = "")
          message("Problem with ", s$site, ": ", problem)
          if (grepl("SERPER_API_KEY|HTTP 40[123]\\b", problem)) stop_everything <- TRUE  # bad key / no credits left
          # (only a real HTTP 401/402/403 reply: a number like "1064028 milliseconds" must not count)
        } else if (page$credits == 0) {
          status <- "already saved (free)"
        }
        spent <- spent + page$credits
        pages_done[i] <- pages_done[i] + 1
        n_results <- nrow(page$rows)
        n_on_site <- if (n_results > 0) sum(page$rows$on_site) else 0

        log[[length(log) + 1]] <- data.frame(
          time = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), site = s$site, label = s$label,
          search_words = s$words, first_rank = start, results = n_results, on_site = n_on_site,
          credits = page$credits, status = status, problem = problem,
          saved_reply_file = page$reply_file, stringsAsFactors = FALSE)
        cat(sprintf("  %-28s %-22s ranks %3d-%-3d results %2d  credits so far %d\n",
                    substr(s$site, 1, 28), substr(s$label, 1, 22), start, start + 9, n_results, spent))

        if (n_results > 0) {
          rows <- cbind(s[rep(1, n_results), , drop = FALSE], page$rows,
                        saved_reply_file = page$reply_file, stringsAsFactors = FALSE)
          rownames(rows) <- NULL
          results[[length(results) + 1]] <- rows
        }
        if (status == "error" || n_results < RESULTS_PER_PAGE || n_on_site == 0) {
          finished[i] <- TRUE
          break
        }
        if (status == "ok") Sys.sleep(PAUSE_SECONDS)
      }
      if (stop_everything) break
    }
    if (stop_everything) break
  }

  list(results = if (length(results)) do.call(rbind, results) else data.frame(),
       log     = if (length(log)) do.call(rbind, log) else data.frame(),
       credits = spent)
}

# ---------------------------------------------------------------- the cost, before a run

# Print what a run could cost. The exact cost cannot be known in advance: a search only
# goes to page 2, 3 ... while a document is still missing (or until Google runs out), so a
# range is shown. Searches already saved cost nothing.
#   searches        the main searches;  depth = how deep they may go (10, 50 or 100)
#   extra_searches  (recall tests) how many narrowing-word searches there could be, and
#   extra_depth     how deep those may go
print_cost <- function(searches, depth, extra_searches = 0, extra_depth = 0, max_credits) {
  use_country <- isTRUE(get0("USE_COUNTRY_SETTING", ifnotfound = TRUE))
  already_saved <- sum(file.exists(saved_reply_path(searches$site, searches$words, 1,
                                                    if (use_country) searches$country else "",
                                                    if (use_country) searches$lang else "")))
  least <- nrow(searches) - already_saved
  most  <- least + nrow(searches) * (depth / 10 - 1) + extra_searches * extra_depth / 10
  cat(sprintf("Searches: %d (%d already saved, so their first page is free).\n", nrow(searches), already_saved))
  if (extra_searches > 0) {
    cat(sprintf("Extra searches with narrowing words, only for documents not found: up to %d.\n", extra_searches))
  }
  cat(sprintf("\nCOST: at least %d credits, at most %d (if every search goes to the end).\n", least, most))
  cat(sprintf("The run stops by itself if it reaches MAX_CREDITS = %d.\n", max_credits))
}
