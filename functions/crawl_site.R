# =============================================================================
# crawl_site.R  -  can a person reach a document by CLICKING THROUGH its website?
#
# For documents no search found: start at the website's home page, open its pages one by one
# (only pages on the same website), and stop when a page links to the document. Gives back the
# page that links to it and how many clicks it is from the home page.
# No Serper credits: it opens the website's own pages, like the link check.
# Answers are saved in saved_search_replies/<update>/crawl_checks.csv, so re-runs are instant.
# Limits: a site that builds its pages with JavaScript, or blocks automatic visits, cannot be
# checked this way; a document further than MAX pages in may be missed.
# =============================================================================

# A link from a page, made into a full web address.
absolute_link <- function(href, page_url) {
  href <- trimws(gsub("&amp;", "&", href, fixed = TRUE))
  if (grepl("^https?://", href)) return(href)
  if (startsWith(href, "//")) return(paste0("https:", href))
  root <- sub("^(https?://[^/]+).*$", "\\1", page_url)
  if (startsWith(href, "/")) return(paste0(root, href))
  if (grepl("^(mailto|tel|javascript):", href)) return("")
  paste0(sub("[^/]*$", "", sub("[?#].*$", "", page_url)), href)
}

# Open pages of one website, starting at start_url, until every target is found or a limit is
# reached. targets: the documents' links. Gives back a data.frame: target, page, clicks.
crawl_site <- function(start_url, targets, max_pages = 300, max_seconds = 120) {
  want   <- vapply(targets, norm_url, character(1), USE.NAMES = FALSE)
  file_b <- ifelse(grepl("\\.[a-z0-9]{2,5}$", want), basename(want), "")
  host   <- host_of(start_url)
  found  <- data.frame(target = targets, page = "", clicks = NA_integer_, stringsAsFactors = FALSE)
  queue  <- start_url; depth <- 0L; seen <- norm_url(start_url); n <- 0; t0 <- Sys.time()
  while (length(queue) > 0 && n < max_pages && any(!nzchar(found$page)) &&
         as.numeric(difftime(Sys.time(), t0, units = "secs")) < max_seconds) {
    url <- queue[1]; d <- depth[1]; queue <- queue[-1]; depth <- depth[-1]
    resp <- tryCatch(httr2::request(url) |> httr2::req_timeout(10) |>
                       httr2::req_user_agent("Mozilla/5.0 (link check for a research project)") |>
                       httr2::req_error(is_error = function(r) FALSE) |> httr2::req_perform(),
                     error = function(e) NULL)
    if (is.null(resp) || httr2::resp_status(resp) >= 400) next
    if (!grepl("html", httr2::resp_content_type(resp) %||% "")) next
    url <- httr2::resp_url(resp)                                # after any redirect
    html <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
    n <- n + 1
    hrefs <- regmatches(html, gregexpr("href\\s*=\\s*[\"'][^\"'#]+", html))[[1]]
    hrefs <- sub("^href\\s*=\\s*[\"']", "", hrefs)
    links <- unique(vapply(hrefs, absolute_link, character(1), page_url = url, USE.NAMES = FALSE))
    links <- links[nzchar(links)]
    normed <- vapply(links, norm_url, character(1), USE.NAMES = FALSE)
    for (k in which(!nzchar(found$page))) {
      hit <- normed == want[k] | (nzchar(file_b[k]) & basename(normed) == file_b[k])
      if (any(hit)) { found$page[k] <- url; found$clicks[k] <- d }
    }
    same <- vapply(links, host_of, character(1), USE.NAMES = FALSE) == host & !grepl("\\.(pdf|docx?|xlsx?|pptx?|zip|jpe?g|png|gif|mp4|mp3|css|js)$", normed)
    new  <- links[same & !(normed %in% seen)]
    new  <- new[!duplicated(vapply(new, norm_url, character(1)))]
    seen <- c(seen, vapply(new, norm_url, character(1), USE.NAMES = FALSE))
    queue <- c(queue, new); depth <- c(depth, rep(d + 1L, length(new)))
  }
  attr(found, "pages_opened") <- n
  found
}

# Crawl each website once for its documents. links: the documents' recorded links; sites: the
# website each is on. Saved answers are reused. Gives back page and clicks for each link.
crawl_for_documents <- function(links, sites, max_pages = 300, max_seconds = 120) {
  file <- file.path(SAVED_REPLIES_FOLDER, "crawl_checks.csv")
  done <- if (file.exists(file)) read_csv_text(file) else
          data.frame(link = character(0), page = character(0), clicks = character(0), checked = character(0))
  out <- data.frame(page = rep("", length(links)), clicks = rep("", length(links)), stringsAsFactors = FALSE)
  known <- match(links, done$link)
  out$page[!is.na(known)]   <- done$page[known[!is.na(known)]]
  out$clicks[!is.na(known)] <- done$clicks[known[!is.na(known)]]
  todo <- which(is.na(known) & nzchar(links) & nzchar(sites))
  for (s in unique(sites[todo])) {
    k <- todo[sites[todo] == s]
    cat(sprintf("  clicking through %s for %d document(s) ...", s, length(k)))
    f <- crawl_site(paste0("https://", s, "/"), links[k], max_pages, max_seconds)
    cat(sprintf(" %d page(s) opened, %d found\n", attr(f, "pages_opened"), sum(nzchar(f$page))))
    out$page[k] <- f$page; out$clicks[k] <- ifelse(is.na(f$clicks), "", as.character(f$clicks))
    done <- rbind(done, data.frame(link = links[k], page = f$page, clicks = out$clicks[k],
                                   checked = format(Sys.Date()), stringsAsFactors = FALSE))
    dir.create(SAVED_REPLIES_FOLDER, recursive = TRUE, showWarnings = FALSE)
    write_csv_excel(done, file)
  }
  out
}
