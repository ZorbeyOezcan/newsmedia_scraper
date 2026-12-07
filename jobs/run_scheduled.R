# ==============================================================================
# jobs/run_scheduled.R: run one entry of config/schedules.yaml (TODO AUTO-3)
# ==============================================================================
#
# Purpose:   What launchd starts (tools/schedule_install.R). Reads the entry,
#            turns its relative window into dates (today - end_lag_days - days
#            + 1 ... today - end_lag_days), runs the job (same command line as a
#            dashboard start, core/launch.R) and waits for it. If the job fails
#            (for example the VPN gate refused), it raises an alert
#            (ops.alerts, rule scheduled_run_failed) instead of trying again.
# Inputs:    --name <schedule name>   [--dry-run: print the command only]
# Outputs:   the job's run in ops.runs; exit status of the job.
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default

scheduled_options <- function(entry, today = Sys.Date()) {
  opts <- entry$options %||% list()
  if (!is.null(entry$window)) {
    to <- today - (entry$window$end_lag_days %||% 0)
    opts$from <- format(to - entry$window$days + 1)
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
  if (!isTRUE(entry$enabled)) stop("Schedule ", name, " is disabled in config/schedules.yaml")
  cmd <- launch_command(entry$job, scheduled_options(entry))
  cat(format(Sys.time()), "schedule", name, ":", paste(cmd, collapse = " "), "\n")
  if ("--dry-run" %in% args) return(0L)
  res <- processx::run(cmd[1], cmd[-1], wd = here::here(), error_on_status = FALSE, echo = TRUE,
                       env = c("current", NEWS_STARTED_BY = "schedule"))
  if (res$status != 0) {
    db <- scheduled_options(entry)$db %||% "main"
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
