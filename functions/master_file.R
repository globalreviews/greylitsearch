# =============================================================================
# master_file.R  -  the MASTER FILE: the websites to search and the documents already known.
#
# Each update starts from a master file and ends by making a new one (6_build_master.R):
#   Master_2026.xlsx  ->  the 2027 update starts from it  ->  Master_2027.xlsx  -> ...
# The first automated update (2026) starts from the Step 1 lists instead.
# Which one is used is set by START_FROM in 0_settings_for_this_update.R.
#
# The master file's tabs:
#   README            what each tab and column means
#   Websites          one row per website: what to search            (read by the next update)
#   All documents     one row per document ever found, with its status (read by the next update)
#   Still online      } reading views, rebuilt from 'All documents' each time:
#   No longer found   }   known documents still findable / not findable this update,
#   New and updated   }   and documents new in this update (new or newer editions)
#   Stats             one row per number taken from a document, with its source
#   Updates           one row per update: who, when, and the headline numbers
# =============================================================================

# Column names of the two tabs the code reads. Do not rename these columns in Excel.
WEBSITE_COLUMNS  <- c("Region", "Country", "Name", "Type", "Website", "Link", "Language",
                      "Search this website? (Y/N)", "First listed", "Notes")
DOCUMENT_COLUMNS <- c("Country", "Document", "Year", "Years old", "What it is about", "Link", "Website",
                      "Organisation", "Status", "Found by", "Search that found it (copy into Google)", "In the list before this update?",
                      "Possibly outdated?", "Known since", "Last checked", "PDF saved?", "Stats rows", "Notes")
DOCUMENTS_TAB <- "All documents"

# The Status of a document in the 'All documents' tab
STATUS_FOUND       <- "Found again"                  # the recall test found it this update
STATUS_NOT_FOUND   <- "Not found"                    # the recall test could not find it
STATUS_MOVED       <- "Moved to another website"     # not on its website, but found elsewhere (Step C)
STATUS_REPLACED    <- "Replaced by newer edition"    # a newer edition was found (its own row)
STATUS_NEW_EDITION <- "New edition"                  # a newer edition of a known document
STATUS_NEW         <- "New"                          # a new document found this update
STATUS_NEW_AI      <- "New (AI suggested, not checked)"  # the AI suggested Y and no person has decided yet
STATUS_NOT_CHECKED <- "Not checked"                  # not looked for this update
STATUS_NO_SITE     <- "Cannot be searched (no link or website)"

# The documents the next recall test looks for (the others are kept, but not searched again)
RECALL_STATUSES <- c(STATUS_FOUND, STATUS_MOVED, STATUS_NEW_EDITION, STATUS_NEW, STATUS_NEW_AI, STATUS_NOT_CHECKED)

starts_from_master <- function() !identical(tolower(START_FROM), "step1")

# One tab of a master file, every column as text ("" for empty cells).
read_master_tab <- function(tab, file = START_FROM) {
  if (!file.exists(file)) stop("Master file not found: ", file,
                               "\nCheck START_FROM in 0_settings_for_this_update.R.")
  t <- tryCatch(openxlsx::read.xlsx(file, sheet = tab, colNames = TRUE, check.names = FALSE,
                                    sep.names = " ", skipEmptyRows = TRUE),
                error = function(e) NULL)
  if (is.null(t)) return(data.frame())
  t[] <- lapply(t, function(x) { x <- as.character(x); x[is.na(x)] <- ""; x })
  t
}

# The master file's Websites tab, in the same shape as the Step 1 site list.
read_master_websites <- function() {
  w <- fill_website_blanks(read_master_tab("Websites"))
  keep <- toupper(trimws(w$`Search this website? (Y/N)`)) != "N" & grepl(".", w$Website, fixed = TRUE)
  w <- w[keep, ]
  data.frame(Region = w$Region, Country = w$Country, `Site type` = w$Type,
             `Site name / label` = w$Name, Link = w$Link, Language = w$Language, site = w$Website,
             first_listed = w$`First listed`, check.names = FALSE, stringsAsFactors = FALSE)
}

# Only Website, Type, Language and Country have to be typed in the Websites tab (the yellow
# headings). Blank cells in the other columns are filled in here:
#   Region        from the country (other rows of this file, else the template's
#                 'Ministries of Health' tab); left blank if the country is not found
#   Name          "<Type> (<Country>)", e.g. "Ministry of Health (Australia)"
#   Link          https:// + the website
#   Search this website? (Y/N)   Y
#   First listed  this update's name (UPDATE_NAME)
fill_website_blanks <- function(w) {
  if (nrow(w) == 0) return(w)
  for (col in setdiff(WEBSITE_COLUMNS, names(w))) w[[col]] <- rep("", nrow(w))
  blank <- function(x) !nzchar(trimws(x))
  country <- tolower(trimws(w$Country))

  known <- list(w)
  known[[2]] <- read_master_tab("Ministries of Health")
  template <- file.path("templates", "Master file template.xlsx")
  if (file.exists(template)) known[[3]] <- read_master_tab("Ministries of Health", file = template)
  pairs <- do.call(rbind, lapply(known, function(t) {
    if (!all(c("Region", "Country") %in% names(t))) return(NULL)
    t[nzchar(trimws(t$Region)) & nzchar(trimws(t$Country)), c("Region", "Country")]
  }))
  if (!is.null(pairs) && nrow(pairs) > 0) {
    region_of <- setNames(trimws(pairs$Region), tolower(trimws(pairs$Country)))
    region_of <- region_of[!duplicated(names(region_of))]
    b <- blank(w$Region) & country %in% names(region_of)
    w$Region[b] <- unname(region_of[country[b]])
  }

  b <- blank(w$Name)
  w$Name[b] <- ifelse(!blank(w$Type[b]) & !blank(w$Country[b]), paste0(trimws(w$Type[b]), " (", trimws(w$Country[b]), ")"),
               ifelse(!blank(w$Type[b]), trimws(w$Type[b]), trimws(w$Website[b])))
  b <- blank(w$Link) & !blank(w$Website)
  w$Link[b] <- paste0("https://", sub("^https?://", "", trimws(w$Website[b])))
  w$`Search this website? (Y/N)`[blank(w$`Search this website? (Y/N)`)] <- "Y"
  w$`First listed`[blank(w$`First listed`)] <- as.character(UPDATE_NAME)
  w
}

# Documents typed into the 'All documents' tab by hand usually have no Status: they count as
# "Not checked", so the recall test looks for them. 'Known since' is then this update's name.
fill_document_blanks <- function(d) {
  if (nrow(d) == 0) return(d)
  for (col in setdiff(DOCUMENT_COLUMNS, names(d))) d[[col]] <- rep("", nrow(d))
  b <- !nzchar(trimws(d$Status)) & (nzchar(trimws(d$Document)) | nzchar(trimws(d$Link)))
  d$Status[b] <- STATUS_NOT_CHECKED
  k <- b & !nzchar(trimws(d$`Known since`))
  d$`Known since`[k] <- as.character(UPDATE_NAME)
  d
}

# "" unless the text is a web link
web_link <- function(x) ifelse(grepl("^https?://", trimws(x)), trimws(x), "")

# The key that identifies a document: its cleaned link, or (no link) website + title.
doc_key_of <- function(link, website, document) {
  ifelse(nzchar(link), vapply(link, norm_url, character(1), USE.NAMES = FALSE),
         paste(website, tolower(document)))
}

# ---------------------------------------------------------------- the known documents

# 'What it is about' for the Step 1 documents. The 2023-24 rows' Notes only say which review
# used them ("Coverage review: Yes"), so that is written out in words.
about_text <- function(notes, title) {
  notes <- gsub("Coverage review: Yes", "Used in the 2023-24 coverage review", notes, ignore.case = TRUE)
  notes <- gsub("Epi review: Yes", "Used in the 2023-24 epidemiology review", notes, ignore.case = TRUE)
  ifelse(nzchar(notes), notes, substr(title, 1, 200))
}

# The documents already known, from Step 1 (2026): the 'Documents found' rows from the
# 2023-24 search and the 2025 update, and the EUDA / UNAIDS documents from 2023-24.
documents_from_step1 <- function() {
  found <- read_csv_text(file.path(STEP1_FOLDER, "csv", "documents_found.csv"))
  found <- found[found$Round %in% c("2023-24 search", "2025 update: page found"), ]
  docs <- data.frame(
    Round         = found$Round,
    country       = found$Country,
    document      = found$`Document / finding`,
    about         = about_text(found$Notes, found$`Document / finding`),
    year          = found$Year,
    link_web      = web_link(found$`Link to web page`),
    link_pdf      = web_link(found$`Link to PDF`),
    link_site     = web_link(found$`Site URL (candidate sites)`),
    organisation  = trimws(found$`Source site or organisation`),
    language_2025 = found$`Language searched (2025)`,
    website_known = "",
    file_name     = found$`File name`,
    known_since   = ifelse(found$Round == "2023-24 search", "2023-24", "2025"),
    stringsAsFactors = FALSE)
  eu <- read_csv_text(file.path(STEP1_FOLDER, "csv", "euda_unaids_docs_2023.csv"))
  n <- nrow(eu)
  rbind(docs, data.frame(
    Round = rep("2023-24 search (EUDA / UNAIDS)", n), country = eu$Country, document = eu$Document,
    about = eu$`Info of interest`, year = eu$Year, link_web = rep("", n), link_pdf = rep("", n),
    link_site = rep("", n), organisation = trimws(eu$Organisation), language_2025 = rep("", n),
    website_known = rep("", n), file_name = eu$`File name`, known_since = rep("2023-24", n), stringsAsFactors = FALSE))
}

# The documents already known, from a master file: those whose Status is in RECALL_STATUSES.
documents_from_master <- function() {
  d <- fill_document_blanks(read_master_tab(DOCUMENTS_TAB))
  d <- d[d$Status %in% RECALL_STATUSES, ]
  n <- nrow(d)
  data.frame(
    Round = paste("Known since", d$`Known since`), country = d$Country, document = d$Document,
    about = d$`What it is about`, year = d$Year, link_web = web_link(d$Link), link_pdf = rep("", n),
    link_site = rep("", n), organisation = d$Organisation, language_2025 = rep("", n),
    website_known = d$Website, file_name = rep("", n), known_since = d$`Known since`, stringsAsFactors = FALSE)
}

# The known documents, each with the website to search it on. Gives back:
#   docs     the documents that can be searched for (one row each)
#   no_site  the documents with no link and no known website (cannot be searched for)
# How the website is chosen:
#   - a document with a link: the listed website that link is on (else the link's own website);
#   - no link: the home page recorded in 'Site URL', else the website recorded in the master
#     file, else the organisation's website from input_lists/organisation_websites.csv.
#     These are recognised by their title (title_only).
known_documents <- function(sites, only_countries = c()) {
  docs <- if (starts_from_master()) documents_from_master() else documents_from_step1()
  if (length(only_countries) > 0) docs <- docs[docs$country %in% only_countries, ]

  # the document's own link: its web page, else its PDF. 'Site URL' is used too when it is a page
  # deeper than the home page (e.g. aids.gov.hk/english/surveillance/off_surreport.html); a bare
  # home page (https://www.kirby.unsw.edu.au/) only says which website to search.
  site_is_page <- nzchar(docs$link_site) & grepl("/[^/]", sub("^[A-Za-z]+://[^/]+", "", docs$link_site))
  docs$link_web[!nzchar(docs$link_web) & !nzchar(docs$link_pdf) & site_is_page] <-
    docs$link_site[!nzchar(docs$link_web) & !nzchar(docs$link_pdf) & site_is_page]
  docs$link <- ifelse(nzchar(docs$link_web), docs$link_web, docs$link_pdf)
  website_of_link <- function(link) {
    if (!nzchar(link)) return("")
    row <- site_row_for_link(link, sites)
    if (is.na(row)) host_of(link) else sites$site[row]
  }
  docs$site <- vapply(docs$link, website_of_link, character(1), USE.NAMES = FALSE)

  org_web <- read_csv_text(file.path(INPUT_FOLDER, "organisation_websites.csv"))
  other_site <- org_web$website[match(docs$organisation, org_web$organisation)]
  other_site <- ifelse(nzchar(docs$website_known), docs$website_known, other_site)
  home_site  <- vapply(docs$link_site, website_of_link, character(1), USE.NAMES = FALSE)
  other_site <- ifelse(nzchar(home_site), home_site, other_site)
  docs$title_only <- !nzchar(docs$link) & !is.na(other_site) & nzchar(ifelse(is.na(other_site), "", other_site))
  docs$site[docs$title_only] <- other_site[docs$title_only]

  docs$recorded_link <- docs$link
  docs$doc_key <- doc_key_of(docs$link, docs$site, docs$document)
  docs <- docs[!duplicated(docs$doc_key), ]

  no_site <- docs[!nzchar(docs$site), ]
  docs    <- docs[nzchar(docs$site), ]

  # describe each website from the site list (region, type, name)
  row_in_list <- match(docs$site, sites$site)
  docs$region    <- ifelse(is.na(row_in_list), "", sites$Region[row_in_list])
  docs$site_type <- ifelse(is.na(row_in_list), "Organisation", sites$`Site type`[row_in_list])
  listed_name    <- ifelse(is.na(row_in_list), "", sites$`Site name / label`[row_in_list])
  docs$website_name <- ifelse(nzchar(listed_name), listed_name,
                       ifelse(nzchar(docs$organisation), docs$organisation, paste(docs$country, docs$site_type)))
  list(docs = docs, no_site = no_site)
}

# ---------------------------------------------------------------- the hand-filled files

# The extra columns people fill in while screening, next to 'Relevant? (Y/N)' and 'Notes' in the
# results spreadsheet. Script 6 copies them into the master file. If a column is missing it is
# simply left empty.
SCREENING_EXTRA_COLUMNS <- c("Saved file name", "Year of data (most recent)", "Topics")

# The rows of the results spreadsheet marked Y in 'Relevant? (Y/N)' (Y, y or Yes), as text.
# include_ai = TRUE also keeps rows a person has not decided on yet (Relevant? blank) that the AI
# suggested Y; the column 'Decided by' says which is which ("person" or "AI").
read_screened_results <- function(file = SCREENING_FILE, include_ai = FALSE) {
  if (!file.exists(file)) return(data.frame())
  t <- tryCatch(openxlsx::read.xlsx(file, sheet = "Results to screen", colNames = TRUE, check.names = FALSE,
                                    sep.names = " ", skipEmptyRows = TRUE, skipEmptyCols = FALSE),
                error = function(e) { message("Could not read ", basename(file), ": ", conditionMessage(e),
                                              "\nClose it in Excel and run the script again."); NULL })
  if (is.null(t) || nrow(t) == 0) return(data.frame())
  t[] <- lapply(t, function(x) { x <- as.character(x); x[is.na(x)] <- ""; x })
  names(t)[startsWith(names(t), "Topics") & !names(t) %in% "Topics"][1] <- "Topics"   # e.g. "Topics (HIV / HCV ...)"
  for (col in c("Relevant? (Y/N)", "Country", "Website", "Title", "Link",
                "Year (from title, link or snippet)", "Notes", "Google search used (copy into Google)",
                SCREENING_EXTRA_COLUMNS))
    if (!col %in% names(t)) t[[col]] <- rep("", nrow(t))
  decision  <- toupper(substr(trimws(t$`Relevant? (Y/N)`), 1, 1))
  ai_col    <- names(t)[startsWith(names(t), "AI suggests")][1]
  ai_says_y <- if (is.na(ai_col)) rep(FALSE, nrow(t)) else toupper(substr(trimws(t[[ai_col]]), 1, 1)) == "Y"
  keep_ai   <- include_ai & decision == "" & ai_says_y
  t$`Decided by` <- ifelse(decision == "Y", "person", "AI")
  t[decision == "Y" | keep_ai, , drop = FALSE]
}

# The column headings of the file people fill in if they also take numbers (in results/<update>/).
STATS_COLUMNS <- c("Country",
  "Indicator (what the number measures)",
  "Available? (Yes / No / All facilities / Some facilities)", "Number of facilities with the service",
  "Total number of facilities", "Number of people (clients) or service events", "Clients or service events?",
  "Timeframe (snapshot / 12 months / range)", "Year of data", "National or subnational (which area)",
  "Value as written in the source", "Source: saved file name", "Source: link", "Page or table in the source",
  "Extracted by", "Date extracted", "Notes (older data, ambiguity, other sources)")

# Make this update's results folder, if it does not exist yet.
make_update_templates <- function() {
  dir.create(STEP4_FOLDER, recursive = TRUE, showWarnings = FALSE)
  empty <- function(columns) as.data.frame(setNames(replicate(length(columns), character(0), simplify = FALSE), columns),
                                           check.names = FALSE, stringsAsFactors = FALSE)
}

# Stack two tables that may have different columns (missing columns are left empty).
stack_tables <- function(a, b) {
  if (nrow(a) == 0 && ncol(a) == 0) return(b)
  if (nrow(b) == 0 && ncol(b) == 0) return(a)
  columns <- unique(c(names(a), names(b)))
  for (col in setdiff(columns, names(a))) a[[col]] <- rep("", nrow(a))
  for (col in setdiff(columns, names(b))) b[[col]] <- rep("", nrow(b))
  rbind(a[, columns, drop = FALSE], b[, columns, drop = FALSE])
}
