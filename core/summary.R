# ==============================================================================
# core/summary.R: the Overview's stored counts (TODO APP-14)
# ==============================================================================
#
# Purpose:   The dashboard's Overview reads links and articles per outlet and
#            day, and the links of a window by state, from the summary tables
#            of migration 017 (dashboard.summary_*) instead of counting raw rows
#            on every change of its window (Zorbey 2026-12-12: ~20 s before).
#            summary_refresh() recounts them; summary_refresh_after_run() does
#            it when a run ends (called by run_finish() and run_recover() in
#            core/runs.R) and never turns a finished run into a failure;
#            summary_check() compares the stored counts with the live functions.
#            The SQL is in database/views/92_dashboard_summary.sql.
# Inputs:    a writer or owner connection (refresh), any connection (check).
# Outputs:   refresh ids; a data.frame of differences (check).
# Side effects: none when sourced; summary_refresh*() write the dashboard.summary_*
#            tables (only counts derived from the data; never deletes).
# ==============================================================================

#' Recount the summary tables for some outlets (domains) or all of them (NULL)
#'
#' About 25 s for all outlets on the full database (2026-12-12). One refresh runs
#' at a time (the database serialises them).
#' @param outlets domains (e.g. "spiegel.de") or NULL for all outlets
#' @param run_id the run that asks for it (recorded in dashboard.summary_refreshes), or NULL
#' @return the refresh id
summary_refresh <- function(con, outlets = NULL, run_id = NULL) {
  ids <- NA_character_
  if (!is.null(outlets)) {
    found <- DBI::dbGetQuery(con, "SELECT outlet_id, domain FROM config.outlets WHERE domain = ANY ($1::text[])",
                             params = list(paste0("{", paste0('"', outlets, '"', collapse = ","), "}")))
    missing <- setdiff(outlets, found$domain)
    if (length(missing)) stop("Unknown outlet(s): ", paste(missing, collapse = ", "))
    ids <- paste0("{", paste(found$outlet_id, collapse = ","), "}")
  }
  DBI::dbGetQuery(con, "SELECT dashboard.summary_refresh($1::bigint[], $2::bigint) AS refresh_id",
                  params = list(ids, if (is.null(run_id)) NA_real_ else as.numeric(run_id)))$refresh_id
}

#' Recount the summary tables after a run ended (run_finish(), run_recover())
#'
#' Only for run kinds that change the counts (dashboard.summary_run_kinds()), only
#' for the run's outlets. A failure is reported as a message and leaves the run as
#' it is: the run already ended, and dashboard.summary_uncounted_runs shows the
#' Overview that its counts lack this run (recount: Rscript tools/summary_refresh.R).
#' Must not be called inside an open transaction (a failing refresh would abort it).
#' @return the refresh id, NA when the kind changes no count, or NULL when the refresh failed
summary_refresh_after_run <- function(con, run_id) {
  res <- tryCatch(
    DBI::dbGetQuery(con, "SELECT dashboard.summary_refresh_for_run($1::bigint) AS refresh_id",
                    params = list(as.numeric(run_id)))$refresh_id,
    error = function(e) e)
  if (inherits(res, "error")) {
    message(sprintf(paste("The Overview's summary counts were not refreshed after run %s: %s",
                          "(the Overview shows the run as not counted; recount with Rscript tools/summary_refresh.R)"),
                    run_id, conditionMessage(res)))
    return(invisible(NULL))
  }
  invisible(res)
}

#' Compare the stored counts with the live functions for some windows
#'
#' Reads only. The live queue takes about 20 s for a year on the full database.
#' Differences are expected for outlets a running or not yet counted run has changed
#' (dashboard.summary_uncounted_runs).
#' @param windows list of c(from, to) date strings
#' @return data.frame(window, what, domain, column, live, stored), one row per differing number
summary_check <- function(con, windows) {
  pairs <- list(
    queue = c("dashboard.queue_for_window", "dashboard.summary_queue_for_window",
              "links, excluded, done, error, parse_failure, retry, pending, remaining, progress_rate", "domain"),
    links_daily = c("dashboard.link_status_daily", "dashboard.summary_link_status_daily",
                    "links, done, parse_failure, error, retry, pending, excluded", "domain, day"),
    articles_daily = c("dashboard.articles_daily", "dashboard.summary_articles_daily",
                       "articles, paywalled", "domain, day"))
  out <- list()
  for (w in windows) {
    for (what in names(pairs)) {
      p <- pairs[[what]]
      keys <- trimws(strsplit(p[4], ",")[[1]])
      cols <- trimws(strsplit(p[3], ",")[[1]])
      get <- function(fun) DBI::dbGetQuery(con, sprintf("SELECT %s, %s FROM %s($1::date, $2::date)", p[4], p[3], fun),
                                           params = list(as.character(w[1]), as.character(w[2])))
      m <- merge(get(p[1]), get(p[2]), by = keys, all = TRUE, suffixes = c(".live", ".stored"))
      for (cc in cols) {
        a <- m[[paste0(cc, ".live")]]
        b <- m[[paste0(cc, ".stored")]]
        bad <- which(is.na(a) != is.na(b) | (!is.na(a) & !is.na(b) & a != b))
        if (length(bad)) {
          out[[length(out) + 1]] <- data.frame(
            window = paste(w[1], w[2], sep = " to "), what = what, domain = m$domain[bad],
            column = if ("day" %in% keys) paste(cc, as.character(m$day[bad])) else cc,
            live = as.numeric(a[bad]), stored = as.numeric(b[bad]))
        }
      }
    }
  }
  if (!length(out)) {
    return(data.frame(window = character(), what = character(), domain = character(), column = character(),
                      live = numeric(), stored = numeric()))
  }
  do.call(rbind, out)
}
