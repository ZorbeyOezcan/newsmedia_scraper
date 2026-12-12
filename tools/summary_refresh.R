# ==============================================================================
# tools/summary_refresh.R: recount the Overview's summary tables, or check them (APP-14)
# ==============================================================================
#
# Purpose:   The dashboard's Overview reads stored counts (dashboard.summary_*,
#            migration 017) that every run recounts when it ends (run_finish()).
#            This tool
#            - recounts them by hand: all outlets (after applying migration 017,
#              after changing the refresh in database/views/92_dashboard_summary.sql,
#              or when the Overview says a run is not counted), or some (--outlets);
#            - compares the stored counts with the live functions (--check):
#              dashboard.queue_for_window(), link_status_daily(), articles_daily()
#              for one window (--from/--to) or, by default, the thesis window and
#              the window of the newest finished links run. Reads only.
# Inputs:    [--outlets a.de,b.de] [--check [--from YYYY-MM-DD --to YYYY-MM-DD]] [--db main|test]
# Outputs:   the refresh id and time; with --check every differing number.
# Side effects: --check none; otherwise writes the dashboard.summary_* tables
#            (counts derived from the data, never deletes; writer login).
# Usage:     Rscript tools/summary_refresh.R
#            Rscript tools/summary_refresh.R --outlets spiegel.de,zeit.de
#            Rscript tools/summary_refresh.R --check --from 2025-03-01 --to 2025-12-31
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default

main <- function() {
  db <- arg_value("--db", "main")
  if ("--check" %in% args) {
    con <- db_connect("reader", db)
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    from <- arg_value("--from")
    to <- arg_value("--to")
    if (xor(is.null(from), is.null(to))) stop("--from and --to go together")
    windows <- if (!is.null(from)) list(c(from, to)) else {
      last <- DBI::dbGetQuery(con, "
        SELECT window_from::text AS f, window_to::text AS t FROM ops.runs
        WHERE kind = 'links' AND status = 'done' AND window_from IS NOT NULL ORDER BY run_id DESC LIMIT 1")
      unique(c(list(c("2025-01-01", "2025-02-23")), if (nrow(last)) list(c(last$f, last$t))))
    }
    state <- DBI::dbGetQuery(con, "SELECT refreshed_at FROM dashboard.summary_totals")
    cat(sprintf("Stored counts as of %s.\n", format(state$refreshed_at, "%Y-%m-%d %H:%M:%S %Z")))
    open <- DBI::dbGetQuery(con, "SELECT run_id, kind, reason FROM dashboard.summary_uncounted_runs ORDER BY run_id")
    if (nrow(open)) {
      cat("Runs not counted yet (their outlets may differ):",
          paste(sprintf("%s (%s, %s)", open$run_id, open$kind, open$reason), collapse = ", "), "\n")
    }
    for (w in windows) cat(sprintf("Checking %s to %s ...\n", w[1], w[2]))
    diffs <- summary_check(con, windows)
    if (!nrow(diffs)) {
      cat("Stored counts equal the live counts.\n")
      return(0L)
    }
    cat(sprintf("%d number(s) differ:\n", nrow(diffs)))
    print(diffs[order(diffs$window, diffs$what, diffs$domain, diffs$column), ], row.names = FALSE)
    return(1L)
  }
  con <- db_connect("writer", db)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  outlets <- arg_value("--outlets")
  outlets <- if (is.null(outlets)) NULL else trimws(strsplit(outlets, ",")[[1]])
  started <- Sys.time()
  id <- summary_refresh(con, outlets)
  info <- DBI::dbGetQuery(con, "SELECT rows_changed FROM dashboard.summary_refreshes WHERE refresh_id = $1::bigint",
                          params = list(id))
  cat(sprintf("Refresh %s: %s, %s summary row(s) changed, %.1f s.\n", id,
              if (is.null(outlets)) "all outlets" else paste(outlets, collapse = ", "),
              format(info$rows_changed, big.mark = ","), as.numeric(difftime(Sys.time(), started, units = "secs"))))
  0L
}

status <- tryCatch(main(), error = function(e) { message("Summary refresh failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
