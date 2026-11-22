# =============================================================================
# files_and_folders.R  -  small helpers for files, folders and web links
# =============================================================================

# "use a, but if a is empty use b"
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Read a CSV file. Every column is kept as text, and Excel's UTF-8 files (with accents,
# Chinese, Cyrillic ...) are read correctly.
read_csv_text <- function(path) {
  read.csv(path, check.names = FALSE, colClasses = "character", fileEncoding = "UTF-8-BOM",
           stringsAsFactors = FALSE, na.strings = character(0))
}

# Write a CSV file that opens cleanly in Excel (accents and other scripts display properly).
write_csv_excel <- function(table, path) {
  readr::write_excel_csv(table, path, na = "")
}

# Read a whole text file as UTF-8 (used for the saved Serper replies).
read_text_utf8 <- function(path) {
  txt <- readChar(path, file.info(path)$size, useBytes = TRUE)
  Encoding(txt) <- "UTF-8"
  txt
}

# A new folder for this run, e.g. results/2026/recall tests/1_Gold standard recall test/runs/2026-10-13_1415
make_run_folder <- function(test_folder) {
  folder <- file.path(test_folder, "runs", format(Sys.time(), "%Y-%m-%d_%H%M"))
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  folder
}

# Copy the scripts and input lists used into the run folder, so anyone can see later
# exactly which code produced the results.
save_code_copy <- function(run_folder) {
  dest <- file.path(run_folder, "code_used")
  dir.create(file.path(dest, "functions"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(dest, "input_lists"), recursive = TRUE, showWarnings = FALSE)
  file.copy(list.files(".", pattern = "\\.R$", full.names = TRUE), dest, overwrite = TRUE)
  file.copy(list.files("functions", full.names = TRUE), file.path(dest, "functions"), overwrite = TRUE)
  file.copy(list.files(INPUT_FOLDER, full.names = TRUE), file.path(dest, "input_lists"), overwrite = TRUE)
  invisible(dest)
}

# ---------------------------------------------------------------- web links

# Undo %20-style codes in links; if the link is malformed, keep it as it was.
safe_urldecode <- function(x) {
  out <- tryCatch(utils::URLdecode(x), error = function(e) x)
  # some websites use an old (non-UTF-8) encoding in their links: convert it, or keep the link as it was
  if (!isTRUE(validUTF8(out))) {
    fixed <- iconv(out, "latin1", "UTF-8")
    out <- if (!is.na(fixed) && isTRUE(validUTF8(fixed))) fixed else x
  }
  out
}

# Make text safe to work with: anything that is not readable UTF-8 is replaced by a space.
clean_text <- function(text) {
  text <- as.character(text)
  bad <- !is.na(text) & !validUTF8(text)
  if (any(bad)) text[bad] <- iconv(text[bad], "UTF-8", "UTF-8", sub = " ")
  text[is.na(text)] <- ""
  text
}

# Make two links comparable: drop http(s)://, www., anything after ? or #, a final /,
# decode %20 etc. and use lower case.
#   "https://www.hpsc.ie/a/Drug%20related.pdf"  ->  "hpsc.ie/a/drug related.pdf"
norm_url <- function(u) {
  if (is.null(u) || is.na(u) || !nzchar(u)) return("")
  u <- trimws(u)
  u <- sub("^[A-Za-z]+://", "", u)
  u <- sub("[?#].*$", "", u)
  host <- sub("^www\\.", "", tolower(sub("/.*$", "", u)))
  path <- if (grepl("/", u, fixed = TRUE)) sub("^[^/]*", "", u) else ""
  path <- sub("/+$", "", safe_urldecode(path))
  tolower(paste0(host, path))
}

# Just the website part of a link:  "https://www.bv.gov.hu/hu/x"  ->  "bv.gov.hu"
host_of <- function(u) sub("/.*$", "", norm_url(u))

# Turn a site-list link into the site to search:
#   "https://www.health.govt.nz/"  ->  "health.govt.nz"
#   "https://www.gov.br/senappen/" ->  "gov.br/senappen"   (a real section of a big site is kept)
#   "https://sehiyye.gov.az/en/"   ->  "sehiyye.gov.az"    (a language folder is dropped)
#   "https://www.salute.gov.it/portale/home.html" -> "salute.gov.it"  (a page, not a section)
normalise_site <- function(link) {
  link <- gsub("(link is external)", "", link %||% "", fixed = TRUE)
  link <- gsub("\\s+", "", link)
  has_query <- grepl("[?#]", link)
  x <- sub("[?#].*$", "", sub("^[A-Za-z]+://", "", link))
  host <- sub("^www\\.", "", tolower(sub("/.*$", "", x)))
  path <- if (grepl("/", x, fixed = TRUE)) sub("/+$", "", sub("^[^/]*", "", x)) else ""
  if (has_query || grepl("search|_layouts", tolower(path))) path <- ""   # search-page links
  if (grepl("^/[a-z]{2}(-[a-z]{2})?$", tolower(path))) path <- ""        # /en, /pt-br ...
  if (grepl("\\.[A-Za-z0-9]{2,5}$", sub("^.*/", "", path))) path <- ""   # a page (.../home.html, index.php), not a section
  paste0(host, path)
}

# A site-list cell can hold several links ("a.gov , b.gov" or one per line).
split_site_cell <- function(cell) {
  cell <- gsub("(link is external)", " ", cell %||% "", fixed = TRUE)
  parts <- strsplit(cell, "\\s*,\\s*|\n+|\\s{2,}")[[1]]
  parts <- parts[grepl(".", parts, fixed = TRUE)]
  unique(vapply(parts, normalise_site, character(1), USE.NAMES = FALSE))
}

# Is a result link on the searched site? Sub-domains count (file.hpsc.ie is on hpsc.ie);
# for a section such as gov.br/senappen the link must be inside that section.
on_site <- function(link, site) {
  s <- normalise_site(site)
  site_host <- sub("/.*$", "", s)
  site_path <- if (grepl("/", s, fixed = TRUE)) tolower(sub("^[^/]*/", "", s)) else ""
  n <- norm_url(link)
  link_host <- sub("/.*$", "", n)
  link_path <- if (grepl("/", n, fixed = TRUE)) sub("^[^/]*/", "", n) else ""
  (link_host == site_host || endsWith(link_host, paste0(".", site_host))) && startsWith(link_path, site_path)
}

# ---------------------------------------------------------------- the list of websites

# The websites to search, one row per website, with a clean 'site' column (e.g. "health.govt.nz").
# From a master file (later updates): its Websites tab, leaving out websites marked N.
# From Step 1 (2026): the Step 1 site list, where a cell with two links becomes two rows.
#   include_global = TRUE also adds the global and regional organisation sites (EUDA, UNAIDS,
#   WHO, UNODC, HRI ...) from global_regional_sites.csv, with Country = "Global / regional".
#   Websites added for this update in input_lists/extra_websites.csv are always added.
# Step 1 is only READ here, never changed.
read_site_list <- function(include_global = FALSE) {
  if (starts_from_master()) return(read_master_websites())
  raw <- read_csv_text(file.path(STEP1_FOLDER, "csv", "all_sites_long.csv"))
  if (include_global) {
    g <- read_csv_text(file.path(STEP1_FOLDER, "csv", "global_regional_sites.csv"))
    g <- g[grepl(".", g$Website, fixed = TRUE), ]
    extra <- raw[rep(1, nrow(g)), ]        # a copy of the country list's columns ...
    extra[] <- ""                          # ... emptied, then filled in:
    extra$Region              <- g$Section
    extra$Country             <- "Global / regional"
    extra$`Site type`         <- g$Type
    extra$`Site name / label` <- g$Organisation
    extra$Link                <- g$Website
    extra$Language            <- "English"
    raw <- rbind(raw, extra)
  }
  extra_file <- file.path(INPUT_FOLDER, "extra_websites.csv")
  if (file.exists(extra_file)) {
    e <- read_csv_text(extra_file)
    e <- e[grepl(".", e$Website, fixed = TRUE), ]
    if (nrow(e) > 0) {
      add <- raw[rep(1, nrow(e)), ]
      add[] <- ""
      add$Region <- e$Region; add$Country <- e$Country; add$`Site type` <- e$Type
      add$`Site name / label` <- e$Name; add$Link <- e$Website; add$Language <- e$Language
      raw <- rbind(raw, add)
    }
  }
  rows <- list()
  for (i in seq_len(nrow(raw))) {
    for (s in split_site_cell(raw$Link[i])) {
      if (!nzchar(s)) next
      r <- raw[i, , drop = FALSE]
      r$site <- s
      rows[[length(rows) + 1]] <- r
    }
  }
  sites <- do.call(rbind, rows)
  # fixes checked by a person (input_lists/website_list_fixes.xlsx): a better address for a website
  # listed as a single page, and the language where Step 1 has none. Rows marked N are ignored.
  fix_file <- file.path(INPUT_FOLDER, "website_list_fixes.xlsx")
  if (file.exists(fix_file)) {
    f <- openxlsx::read.xlsx(fix_file, sheet = "Fixes", check.names = FALSE, sep.names = " ")
    f[] <- lapply(f, function(x) { x <- as.character(x); x[is.na(x)] <- ""; x })
    f <- f[toupper(trimws(f$`Use this fix? (Y/N)`)) != "N", , drop = FALSE]
    hit <- match(paste(sites$Country, sites$`Site type`, sites$site, sep = "|"),
                 paste(f$Country, f$`Site type`, f$`Website searched now`, sep = "|"))
    for (i in which(!is.na(hit))) {
      new_site <- trimws(f$`Website to search`[hit[i]])
      if (toupper(new_site) == "NONE") { sites$site[i] <- ""; next }   # no website: leave it out (added 5 Nov 2026)
      if (nzchar(new_site) && new_site != "?") sites$site[i] <- normalise_site(new_site)
      new_lang <- trimws(f$`Language to use`[hit[i]])
      if (nzchar(new_lang)) sites$Language[i] <- new_lang
    }
  }
  # sites that have moved since the Step 1 list was made (input_lists/moved_sites.csv)
  moved <- read_csv_text(file.path(INPUT_FOLDER, "moved_sites.csv"))
  hit <- match(sites$site, moved$old_site)
  sites$site[!is.na(hit)] <- moved$new_site[hit[!is.na(hit)]]
  sites <- sites[nzchar(sites$site), , drop = FALSE]                 # rows fixed to NONE are left out
  sites[!duplicated(sites$site), , drop = FALSE]
}

# Find the site-list row a link belongs to (the most specific match wins).
# Returns the row number in 'sites', or NA if the link is on none of the listed sites.
site_row_for_link <- function(link, sites) {
  ok <- which(vapply(sites$site, function(s) on_site(link, s), logical(1)))
  if (length(ok) == 0) return(NA_integer_)
  ok[which.max(nchar(sites$site[ok]))]
}

# ---------------------------------------------------------------- does a link still work?

# Open a link the way a browser would and say whether it still works (no Serper credits).
#   "Y", "N (error 404)", "N (no answer)", or "" when there is no link.
# Waits at most 10 seconds per link. A page that now just forwards to the home page still counts
# as working - a known limit.
link_works <- function(url) {
  if (!nzchar(url %||% "")) return("")
  r <- tryCatch(
    httr2::request(url) |> httr2::req_timeout(10) |>
      httr2::req_options(connecttimeout = 5, low_speed_limit = 1, low_speed_time = 10) |>
      httr2::req_user_agent("Mozilla/5.0 (link check for a research project)") |>
      httr2::req_headers(Range = "bytes=0-2000") |>
      httr2::req_error(is_error = function(resp) FALSE) |> httr2::req_perform(),
    error = function(e) NULL)
  if (is.null(r)) return("N (no answer)")
  if (httr2::resp_status(r) < 400) "Y" else paste0("N (error ", httr2::resp_status(r), ")")
}

# Check many links, showing progress, and remember the answers for this update (in
# saved_search_replies/<update>/link_checks.csv) so a re-run does not check them again.
check_links <- function(urls) {
  file <- file.path(SAVED_REPLIES_FOLDER, "link_checks.csv")
  done <- if (file.exists(file)) read_csv_text(file) else data.frame(link = character(0), works = character(0))
  out <- character(length(urls))
  for (i in seq_along(urls)) {
    u <- urls[i]
    if (!nzchar(u)) next
    known <- match(u, done$link)
    if (!is.na(known)) { out[i] <- done$works[known]; next }
    out[i] <- link_works(u)
    cat(sprintf("  link %d of %d: %s  %s\n", i, length(urls), out[i], substr(u, 1, 70)))
    done <- rbind(done, data.frame(link = u, works = out[i], stringsAsFactors = FALSE))
    dir.create(SAVED_REPLIES_FOLDER, recursive = TRUE, showWarnings = FALSE)
    write_csv_excel(done, file)
  }
  out
}

# ---------------------------------------------------------------- your topic, from one Excel file

# Optional: input_lists/Topic setup.xlsx holds everything about your topic in ONE table, one row per
# list of search terms. When it is there, the toolkit writes the three lists the scripts read from it
# (english_search_terms.csv, core_terms_to_translate.csv, website_types.csv), so you only edit the
# Excel file. Columns: List name | Search terms (English) | Terms to translate |
# Use on websites whose Type contains. Separate terms with commas; write "(all other websites)"
# in the last column of the list every other website gets.
lists_from_topic_setup <- function(file = file.path(INPUT_FOLDER, "Topic setup.xlsx")) {
  if (!file.exists(file)) return(invisible(FALSE))
  t <- openxlsx::read.xlsx(file, sheet = 1, colNames = TRUE, check.names = FALSE, sep.names = " ")
  t[] <- lapply(t, function(x) { x <- as.character(x); x[is.na(x)] <- ""; trimws(x) })
  names(t) <- tolower(trimws(names(t)))
  need <- c("list name", "search terms (english)", "terms to translate", "use on websites whose type contains")
  missing_cols <- setdiff(need, names(t))
  if (length(missing_cols) > 0)
    stop("Topic setup.xlsx: these column headings are missing: ", paste(missing_cols, collapse = ", "),
         ". Keep the headings in the first row exactly as they are.")
  t <- t[nzchar(t[["list name"]]), , drop = FALSE]
  if (nrow(t) == 0) stop("Topic setup.xlsx has no lists yet: fill in at least one row.")
  terms_in <- function(x) { p <- trimws(strsplit(x, ",", fixed = TRUE)[[1]]); p[nzchar(p)] }
  as_search <- function(x) {                      # "a, b c" -> (a OR "b c")
    p <- terms_in(x)
    clean  <- trimws(gsub('["\u201c\u201d]', "", p))              # a missing or curly quote does not matter
    quoted <- grepl('^["\u201c]', p) & grepl('["\u201d]$', p)      # "OST": the user wants this exact word
    p <- ifelse(grepl(" ", clean) | quoted, paste0('"', clean, '"'), clean)
    paste0("(", paste(p, collapse = " OR "), ")")
  }
  is_other <- function(x) !nzchar(x) | grepl("^\\*$|all other", x, ignore.case = TRUE)
  other <- t[["list name"]][is_other(t[["use on websites whose type contains"]])]
  if (length(other) != 1)
    stop("Topic setup.xlsx: write (all other websites) in the last column of exactly one row ",
         "(found ", length(other), ").")
  english <- data.frame(term_set = t[["list name"]], search_words = vapply(t[["search terms (english)"]], as_search,
                        character(1), USE.NAMES = FALSE), stringsAsFactors = FALSE)
  core <- do.call(rbind, lapply(seq_len(nrow(t)), function(i) {
    w <- gsub('"', "", terms_in(t[["terms to translate"]][i]))
    if (length(w) > 0) data.frame(term_set = t[["list name"]][i], term_en = w, stringsAsFactors = FALSE)
  }))
  rules <- do.call(rbind, lapply(seq_len(nrow(t)), function(i) {
    cell <- t[["use on websites whose type contains"]][i]
    if (is_other(cell)) return(NULL)
    data.frame(type_contains = terms_in(cell), word_list = t[["list name"]][i], stringsAsFactors = FALSE)
  }))
  if (is.null(core)) core <- data.frame(term_set = character(0), term_en = character(0))
  rules <- rbind(rules, data.frame(type_contains = "*", word_list = other, stringsAsFactors = FALSE))
  # write a list only when its content changed (so the notes in the old file are kept otherwise)
  write_if_changed <- function(table, name, key) {
    path <- file.path(INPUT_FOLDER, name)
    old <- if (file.exists(path)) read_csv_text(path) else data.frame()
    same <- all(key %in% names(old)) && nrow(old) == nrow(table) &&
            isTRUE(all(vapply(key, function(k) identical(trimws(old[[k]]), trimws(table[[k]])), logical(1))))
    if (!same) write_csv_excel(table, path)
    !same
  }
  changed <- c(write_if_changed(english, "english_search_terms.csv", c("term_set", "search_words")),
               write_if_changed(core, "core_terms_to_translate.csv", c("term_set", "term_en")),
               write_if_changed(rules, "website_types.csv", c("type_contains", "word_list")))
  if (any(changed)) message("Your lists were updated from ", basename(file), ".")
  invisible(TRUE)
}
