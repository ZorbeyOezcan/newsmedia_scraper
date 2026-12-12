# ==============================================================================
# pipeline/1_links/windows.R: which date window a links run should take (LINKS-4)
# ==============================================================================
#
# Purpose:   Sitemaps list some articles late (indexed after the crawl, or
#            with a lastmod that moved), so a window crawled right at its end
#            misses a few. Two answers, both without new storage (links.links
#            keeps every URL ever found, so crawling a date twice only adds
#            what is new):
#            1. overlapping windows: the next window starts `overlap_days`
#               before the end of the last crawled one (links_next_window);
#            2. a re-check pass: the newest window that ended at least
#               `after_days` ago and was not crawled again since then is
#               crawled once more (links_recheck_window).
#            How much each crawl found late is the view
#            dashboard.links_windows (late_links), so the lag and overlap can
#            be chosen from data. Used by jobs/run_scheduled.R (window modes
#            continue / recheck) and the dashboard's links form.
# Inputs:    a connection; the crawled windows are the finished links runs.
# Outputs:   list(from, to, ...) or NULL when there is nothing to crawl.
# Side effects: none (reads ops.runs).
# ==============================================================================

#' The windows crawled so far: finished main links runs (retry and Wayback passes excluded)
#' @return data.frame(run_id, window_from, window_to, started_at, finished_at)
links_crawled_windows <- function(con) {
  DBI::dbGetQuery(con, "
    SELECT run_id, window_from, window_to, started_at, finished_at
    FROM ops.runs
    WHERE kind = 'links' AND status = 'done' AND window_from IS NOT NULL
      AND coalesce(parameters->>'pass', 'main') NOT IN ('retry', 'wayback')
    ORDER BY window_to, run_id")
}

#' The next window going forward, overlapping the last crawled one
#'
#' from = end of the latest crawled window - overlap_days + 1 (or first_from
#' when nothing was crawled yet); to = today - end_lag_days, capped at
#' max_days after from (a long gap is caught up in pieces, one per run).
#' @return list(from, to, previous_to) as Dates, or NULL if the window would be empty
links_next_window <- function(con, today = Sys.Date(), overlap_days = 7L, end_lag_days = 1L,
                              max_days = NULL, first_from = NULL) {
  w <- links_crawled_windows(con)
  previous_to <- if (nrow(w)) max(as.Date(w$window_to)) else as.Date(NA)
  from <- if (!is.na(previous_to)) previous_to - as.integer(overlap_days) + 1L
          else if (!is.null(first_from)) as.Date(first_from)
          else stop("No links window was crawled yet: give the first window's start (first_from).")
  to <- as.Date(today) - as.integer(end_lag_days)
  if (!is.null(max_days)) to <- min(to, from + as.integer(max_days) - 1L)
  if (to < from) return(NULL)
  list(from = from, to = to, previous_to = previous_to)
}

#' The window a re-check pass should crawl again
#'
#' The newest crawled window that ended at least `after_days` before today and
#' that no finished links run covering its end crawled at or after its end +
#' after_days. A crawl that itself started that late (e.g. the thesis crawl,
#' months after its window) already saw the late entries, so its window is
#' not due; every other window is re-checked once.
#' @return list(from, to, first_run_id) or NULL
links_recheck_window <- function(con, today = Sys.Date(), after_days = 14L) {
  w <- links_crawled_windows(con)
  if (!nrow(w)) return(NULL)
  w$window_from <- as.Date(w$window_from); w$window_to <- as.Date(w$window_to)
  w$started_day <- as.Date(w$started_at)
  due <- w[w$window_to + as.integer(after_days) <= as.Date(today), , drop = FALSE]
  due <- due[order(due$window_to, decreasing = TRUE), , drop = FALSE]
  for (i in seq_len(nrow(due))) {
    d <- due[i, ]
    rechecked <- any(w$window_from <= d$window_to & w$window_to >= d$window_to &
                     w$started_day >= d$window_to + as.integer(after_days))
    if (!rechecked) return(list(from = d$window_from, to = d$window_to, first_run_id = d$run_id))
  }
  NULL
}
