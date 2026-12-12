# ==============================================================================
# pipeline/1_links/pages.R: numbered pages of a top-level sitemap (LINKS-12)
# ==============================================================================
#
# Purpose:   Zorbey 2026-12-11 ("add paging for heise"): heise.de's sitemap
#            index answers 404 since 2025, but its section sitemaps still exist
#            as numbered pages (/news/sitemap.xml?page=2, 3, ...; 10,000 links
#            a page, newest first). The thesis reached them only because the
#            index listed each page. A top-level sitemap marked
#            `pagination: <query parameter>` in config/sitemaps.yaml is page 1;
#            after each page that is a urlset the crawl decides whether to fetch
#            the next one (links_pages_stop). It stops when the page
#            - reaches past the window in its own order (newest first: its
#              oldest date lies more than links.numbered_pages.order_tolerance_days
#              before the window start; oldest first: its newest date lies that
#              far after the window end), so every further page lies outside it;
#            - has fewer links than the first page read (the last page), no link
#              at all, or the same first link and count as the page before (the
#              site ignores the parameter);
#            - is page links.numbered_pages.max_pages (a warning).
#            The request past the last page answers 404 or 410: it is recorded as
#            a request without a node, so it is no failed file and touches no
#            block counter (links_pages_end). Any other failure of a page becomes
#            a node with response_error like every sitemap file, and the paging
#            stops there; the retry pass goes on from that page.
#            Every page read is a node of the crawl: pagination_group = the
#            sitemap URL, pagination_index = the page number, parent = page 1.
# Inputs:    the crawl state, the run context, the parsed page.
# Outputs:   st$pages (next_url / next_no: the page to fetch next, or NULL).
# Side effects: events of the crawl; the request record of the page past the end.
# ==============================================================================

#' Paging state of a crawl whose top-level sitemap has numbered pages (NULL otherwise)
#' @param param the query parameter (config.sitemaps.pagination), NA if none
#' @param base the top-level sitemap URL (page 1)
links_pages_init <- function(st, param, base) {
  st$pages <- NULL
  if (is.null(param) || length(param) != 1L || is.na(param) || !nzchar(param)) return(invisible(NULL))
  st$pages <- list(param = param, base = base, n_first = NA_integer_, prev_no = NA_integer_, prev_n = NA_integer_,
                   prev_first = NA_character_, next_url = NULL, next_no = NA_integer_)
  invisible(st$pages)
}

#' URL of page k of a sitemap with numbered pages (base?param=k, or &param=k after an existing query)
links_page_url <- function(base, param, k) {
  re <- paste0("([?&]", param, "=)[0-9]*")
  if (grepl(re, base)) return(sub(re, paste0("\\1", k), base))
  paste0(base, if (grepl("?", base, fixed = TRUE)) "&" else "?", param, "=", k)
}

#' Page number of a URL of that sitemap (1 = the sitemap URL itself), NA if it is none of its pages
links_page_number <- function(url, base, param) {
  if (identical(url, base)) return(1L)
  m <- regmatches(url, regexec(paste0("[?&]", param, "=([0-9]+)"), url))[[1]]
  if (length(m) != 2L) return(NA_integer_)
  k <- suppressWarnings(as.integer(m[2]))
  if (!is.na(k) && identical(links_page_url(base, param, k), url)) k else NA_integer_
}

#' Why the page after this one is not fetched (NA: fetch it)
#'
#' @param n links on this page; n_first links on the first page read; d its lastmod dates in file order
#' @param same TRUE when the page has the same first link and count as the page before
#' @return NA, or one of empty, repeated, last_page, past_window, max_pages
links_pages_stop <- function(n, n_first, d, same, page_no, from, to, tol = 2L, max_pages = 1000L) {
  if (n == 0L) return("empty")
  if (isTRUE(same)) return("repeated")
  if (!is.na(n_first) && n < n_first) return("last_page")
  d <- d[!is.na(d)]
  if (length(d) >= 2L) {
    newest_first <- d[1] >= d[length(d)]
    if (newest_first && min(d) < from - tol) return("past_window")
    if (!newest_first && max(d) > to + tol) return("past_window")
  }
  if (page_no >= max_pages) return("max_pages")
  NA_character_
}

#' After a page that is a urlset: plan the next page or end the paging with an event
links_pages_after <- function(st, ctx, url, doc, ns) {
  pg <- st$pages
  if (is.null(pg)) return(invisible(NULL))
  k <- links_page_number(url, pg$base, pg$param)
  if (is.na(k)) return(invisible(NULL))                                # a file that is not one of the pages
  locs <- links_doc_values(doc, ns, "loc")
  d <- as.Date(substr(links_doc_values(doc, ns, "lastmod"), 1, 10), "%Y-%m-%d")
  n <- length(locs)
  if (is.na(pg$n_first)) pg$n_first <- n                               # page 1, or the first page a retry pass reads
  same <- identical(pg$prev_no, k - 1L) && identical(pg$prev_n, n) && n > 0L && identical(pg$prev_first, locs[1])
  s <- ctx$settings$links$numbered_pages %||% list()
  why <- links_pages_stop(n, pg$n_first, d, same, k, ctx$window_from, ctx$window_to,
                          tol = s$order_tolerance_days %||% 2L, max_pages = s$max_pages %||% 1000L)
  pg$prev_no <- k; pg$prev_n <- n; pg$prev_first <- if (n) locs[1] else NA_character_
  if (is.na(why)) {
    pg$next_no <- k + 1L
    pg$next_url <- links_page_url(pg$base, pg$param, k + 1L)
  } else {
    pg$next_no <- NA_integer_; pg$next_url <- NULL
    text <- switch(why, empty = "it has no links", repeated = "it repeats the page before (the site ignores the page number)",
                   last_page = "it is shorter than the first page (the last page)",
                   past_window = "it reaches past the window, so every further page lies outside it",
                   max_pages = "links.numbered_pages.max_pages reached")
    links_event(st, "pages_end", sprintf("%s: page %d is the last one fetched: %s", pg$base, k, text),
                if (why == "max_pages") "warning" else "info", list(page = k, reason = why, links = n))
  }
  st$pages <- pg
  invisible(pg)
}

#' The page past the last one answered 404 or 410: record the request without a node and end the paging
links_pages_end <- function(st, ctx, url, page_no, resp, user_agent_id) {
  links_record_request(st, ctx, NA_character_, url, resp, links_outcome(resp), "none", user_agent_id)
  links_event(st, "pages_end", sprintf("%s: page %d answers %d, so page %d is the last one", st$pages$base, page_no,
                                       resp$status_code, page_no - 1L), "info",
              list(page = page_no - 1L, reason = "end", status_code = resp$status_code))
  st$pages$next_url <- NULL
  st$pages$next_no <- NA_integer_
  invisible(NULL)
}

#' Node key of page 1 (the parent of the other pages), NA when this crawl has not read it (retry pass)
links_pages_parent <- function(st) {
  r <- links_node_row(st, st$pages$base)
  if (is.na(r)) NA_integer_ else st$nodes$node_key[r]
}
