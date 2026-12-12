# ==============================================================================
# jobs/run_scheduled.R: run one entry of config/schedules.yaml (TODO AUTO-3)
# ==============================================================================
#
# Purpose:   What launchd starts (tools/schedule_install.R). Reads the entry,
#            turns its window into dates, runs the job (same command line as a
#            dashboard start, core/launch.R) and waits for it. If the job fails
#            (for example the VPN gate refused), it raises an alert
#            (ops.alerts, rule scheduled_run_failed) instead of trying again.
#            Window modes (LINKS-4, pipeline/1_links/windows.R):
#            - relative (days, end_lag_days): today - end_lag_days - days + 1
#              ... today - end_lag_days;
#            - continue: from the end of the last crawled links window minus
#              overlap_days, up to today - end_lag_days (at most max_days;
#              first_from when nothing was crawled yet). Nothing new = no run;
#            - recheck_after_days: the newest crawled window that ended that
#              many days ago and was not crawled again since (late entries).
# Inputs:    --name <schedule name>   [--dry-run: print the command only]
# Outputs:   the job's run in ops.runs; exit status of the job.
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default

#' The job options of a schedule entry, with its window as dates
#'
#' @param con a connection (only needed for the continue and recheck modes)
#' @return the options list, or NULL when a continue / recheck window has nothing to crawl
scheduled_options <- function(entry, today = Sys.Date(), con = NULL) {
  opts <- entry$options %||% list()
  w <- entry$window
  if (is.null(w)) return(opts)
  if (isTRUE(w$continue)) {
    nw <- links_next_window(con, today, overlap_days = w$overlap_days %||% 7L, end_lag_days = w$end_lag_days %||% 1L,
                            max_days = w$max_days, first_from = w$first_from)
    if (is.null(nw)) return(NULL)
    opts$from <- format(nw$from); opts$to <- format(nw$to)
  } else if (!is.null(w$recheck_after_days)) {
    rw <- links_recheck_window(con, today, w$recheck_after_days)
    if (is.null(rw)) return(NULL)
    opts$from <- format(rw$from); opts$to <- format(rw$to)
  } else {
    to <- today - (w$end_lag_days %||% 0)
    opts$from <- format(to - w$days + 1)
    opts$to <- format(to)
  }
  opts
}

main <- function() {
  name <- arg_value("--name")
  if (is.null(name)) stop("--name is required")
  sch <- config_read_yaml(here::here("config", "schedules.yaml"))$schedules
  entry <- Filter(function(x) identical(x$name, name), sch)
  if (length(entry) != 1) stop("No schedule named ", name)
  entry <- entry[[1]]
  if (!isTRUE(entry$enabled) && !"--dry-run" %in% args) stop("Schedule ", name, " is disabled in config/schedules.yaml")
  db <- entry$options$db %||% "main"
  needs_db <- isTRUE(entry$window$continue) || !is.null(entry$window$recheck_after_days)
  wcon <- if (needs_db) db_connect("reader", db) else NULL
  opts <- tryCatch(scheduled_options(entry, con = wcon), finally = if (!is.null(wcon)) DBI::dbDisconnect(wcon))
  if (is.null(opts)) {
    cat(format(Sys.time()), "schedule", name, ": no new window to crawl, nothing started.\n")
    return(0L)
  }
  cmd <- launch_command(entry$job, opts)
  cat(format(Sys.time()), "schedule", name, ":", paste(cmd, collapse = " "), "\n")
  if ("--dry-run" %in% args) return(0L)
  res <- processx::run(cmd[1], cmd[-1], wd = here::here(), error_on_status = FALSE, echo = TRUE,
                       env = c("current", NEWS_STARTED_BY = "schedule"))
  if (res$status != 0) {
    con <- tryCatch(db_connect("writer", db), error = function(e) NULL)
    if (!is.null(con)) {
      on.exit(DBI::dbDisconnect(con), add = TRUE)
      last <- DBI::dbGetQuery(con, "SELECT run_id, error_message FROM ops.runs WHERE started_by = 'schedule'
                                    ORDER BY run_id DESC LIMIT 1")
      DBI::dbExecute(con, "
        INSERT INTO ops.alerts (rule, severity, run_id, details)
        VALUES ('scheduled_run_failed', 'error', $1, jsonb_build_object('schedule', $2::text, 'exit_status', $3::int, 'error', $4::text))
        ON CONFLICT DO NOTHING",
        params = list(if (nrow(last)) last$run_id else NA, name, res$status, if (nrow(last)) last$error_message else NA))
    }
  }
  res$status
}

status <- tryCatch(main(), error = function(e) { message("Scheduled run failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
