# ==============================================================================
# pipeline/1_links/progress.R: live progress of a links run (APP-8)
# ==============================================================================
#
# Purpose:   What the dashboard shows while a links run works, computed from
#            the run's own state and written to ops.runs.progress with the
#            heartbeat (at most every links.progress_every_seconds) and at
#            every phase change. Per outlet:
#            - sitemaps, sitemaps_done: its top-level sitemaps in this run and
#              how many reached a final status;
#            - files, files_done, files_failed: the sitemap files the crawl has
#              to fetch (every node except those excluded without a request: by
#              string, by the date in the URL, at input, by the pagination
#              abort) and how many were fetched or failed (response, XML or
#              root-tag error). The total grows while sitemap indexes are opened;
#            - links_window, links_clean: unique links listed with a sitemap
#              date inside the window or without a date, or dated after the
#              window in a file whose URL date lies in it (edited later; the
#              links.population() rule), and of those the ones no exclusion rule hits
#              (core/exclusions.R; Zorbey 2026-12-10). Counting only: the
#              cleaning job still writes the labels;
#            - state: waiting, crawling, wayback (live sitemaps done, the
#              Wayback steps still to come or running), done, done_errors
#              (finished, but some files failed or were moved to the retry
#              pass), failed (total_error), skipped (every sitemap excluded at
#              input, or busy in another run).
#            Phases: crawl, wayback_backfill, wayback_recheck, second_crawl,
#            finished. An outlet is only "done" once the Wayback steps have
#            passed it, because the backfill can reopen its crawl.
# Inputs:    the run context (ctx) and the crawl states.
# Outputs:   progress lists; ops.runs.progress.
# Side effects: links_progress_write() and links_beat() write ops.runs.
# ==============================================================================

#' Set up the progress counters of a run (before the VPN gate, so even a refused run reports its outlets)
#' @param sm the top-level sitemaps of the run (domain column)
#' @param wayback TRUE if this run does the Wayback steps (main pass with Wayback)
links_progress_init <- function(ctx, sm, wayback, rules = exclusion_load_rules()) {
  ctx$phase <- "crawl"
  ctx$wayback_on <- isTRUE(wayback)
  ctx$outlets_planned <- sort(unique(sm$domain))
  ctx$exclusion_rules <- rules
  ctx$found <- new.env(parent = emptyenv())                          # domain -> set of in-window URLs (url -> clean)
  ctx$found_counts <- new.env(parent = emptyenv())                   # domain -> c(window, clean)
  invisible(ctx)
}

#' Count the in-window links of a kept urlset (once per URL and outlet)
#' @param ex links extracted by links_extract_urlset() (url, lastmod_date, publication_date)
#' @param file_range the urlset's URL date range c(url_date_from, url_date_to), NA if none: a link
#'   dated after the window and after that range was edited later and counts (links.population())
#' @return number of links new to the outlet's count
links_count_found <- function(ctx, domain, ex, file_range = as.Date(c(NA, NA))) {
  if (is.null(ctx$found) || !nrow(ex)) return(invisible(0L))
  d <- ex$publication_date                                           # sitemap_date = coalesce(publication, lastmod)
  d[is.na(d)] <- ex$lastmod_date[is.na(d)]
  inside <- is.na(d) | (d >= ctx$window_from & d <= ctx$window_to)
  if (!anyNA(file_range) && file_range[1] <= ctx$window_to && file_range[2] >= ctx$window_from) {
    inside <- inside | (!is.na(d) & d > ctx$window_to & d > file_range[2])
  }
  u <- unique(ex$url[inside])
  if (!length(u)) return(invisible(0L))
  seen <- ctx$found[[domain]]
  if (is.null(seen)) {
    seen <- new.env(hash = TRUE, parent = emptyenv())
    assign(domain, seen, envir = ctx$found)
  }
  new <- u[!vapply(u, exists, logical(1), envir = seen, inherits = FALSE)]
  if (!length(new)) return(invisible(0L))
  clean <- exclusion_is_clean(new, domain, ctx$exclusion_rules)
  list2env(stats::setNames(as.list(clean), new), envir = seen)
  n <- ctx$found_counts[[domain]] %||% c(window = 0, clean = 0)
  assign(domain, n + c(length(new), sum(clean)), envir = ctx$found_counts)
  invisible(length(new))
}

#' Sitemap files of one crawl: to fetch, fetched (or failed), failed
links_progress_files <- function(nodes) {
  s <- nodes$processing_status
  skip <- s %in% "excluded_by_string" |
    (s %in% "excluded_by_date" & nodes$excluded_by %in% c("url_date", "input_url_date", "pagination_abort"))
  failed <- s %in% links_status_fetch_err()
  fetched <- nodes$root_tag %in% c("urlset", "sitemapindex", "other") | failed
  c(files = sum(!skip), files_done = sum(!skip & fetched), files_failed = sum(!skip & failed))
}

#' State of one outlet in a links run (see the header)
#' @param statuses crawl statuses of the outlet's top-level sitemaps
#' @param wayback_pending TRUE while the Wayback steps have not passed all its crawls yet
links_outlet_state <- function(statuses, files_done, files_failed, any_request, wayback_pending, phase) {
  if (!length(statuses) || all(statuses == "excluded_at_input")) return("skipped")
  open <- any(statuses == "in_progress")
  if (open && phase %in% c("wayback_backfill", "wayback_recheck")) return("wayback")   # reopened: the second crawl follows
  if (open) return(if (!any_request && files_done == 0) "waiting" else "crawling")
  if (wayback_pending) return("wayback")
  if (any(statuses == "total_error")) return("failed")
  if (any(statuses == "partially_processed_and_moved_to_retry") || files_failed > 0) return("done_errors")
  "done"
}

#' The progress of the run as stored in ops.runs.progress
#'
#' Keeps the keys the status strip reads (crawls_done, crawls, requests).
#' @return list(phase, wayback, crawls_done, crawls, requests, outlets = data.frame, one row per outlet)
links_progress <- function(ctx, phase = ctx$phase %||% "crawl") {
  states <- ctx$states %||% list()
  dom <- vapply(states, function(st) st$crawl$domain, "")
  status <- vapply(states, function(st) st$crawl$status, "")
  outlets <- sort(unique(c(ctx$outlets_planned, dom)))
  rows <- lapply(outlets, function(o) {
    mine <- states[dom == o]
    files <- Reduce(`+`, lapply(mine, function(st) links_progress_files(st$nodes)), c(files = 0, files_done = 0, files_failed = 0))
    sts <- status[dom == o]
    pending <- isTRUE(ctx$wayback_on) && phase %in% c("crawl", "wayback_backfill", "wayback_recheck") &&
      !all(vapply(mine, function(st) isTRUE(st$wayback_done), TRUE))
    any_req <- any(vapply(mine, function(st) st$crawl$request_count > 0, TRUE))
    n <- ctx$found_counts[[o]] %||% c(window = 0, clean = 0)
    data.frame(domain = o,
               state = links_outlet_state(sts, files[["files_done"]], files[["files_failed"]], any_req, pending, phase),
               sitemaps = length(sts), sitemaps_done = sum(sts != "in_progress"),
               files = files[["files"]], files_done = files[["files_done"]], files_failed = files[["files_failed"]],
               links_window = n[[1]], links_clean = n[[2]], stringsAsFactors = FALSE)
  })
  list(phase = phase, wayback = isTRUE(ctx$wayback_on),
       crawls_done = sum(status != "in_progress"), crawls = length(states), requests = ctx$seq$n %||% 0L,
       outlets = if (length(rows)) do.call(rbind, rows) else data.frame())
}

#' Heartbeat with progress, at most every links.progress_every_seconds (cheap to call after every request)
links_beat <- function(ctx) {
  if (!is.null(ctx$beat)) ctx$beat(function() links_progress(ctx))
  invisible(NULL)
}

#' Write the progress now (phase changes, end of a round, end of the run); best effort
#' @param phase the new phase, or NULL to keep the current one
links_progress_write <- function(ctx, phase = NULL) {
  if (!is.null(phase)) ctx$phase <- phase
  if (is.null(ctx$con) || is.null(ctx$run_id)) return(invisible(FALSE))
  p <- tryCatch(links_progress(ctx), error = function(e) list(phase = ctx$phase, progress_error = conditionMessage(e)))
  invisible(isTRUE(tryCatch(run_heartbeat(ctx$con, ctx$run_id, p), error = function(e) FALSE)))
}
