# ==============================================================================
# core/launch.R: start a job as a background process (APP-4, CLAUDE.md section 5.3)
# ==============================================================================
#
# Purpose:   What a dashboard button (or any other caller) uses to start a job
#            without doing the work in its own R session:
#            - the job runs as its own process, detached: it keeps running when
#              the dashboard (or terminal) closes;
#            - on macOS it is wrapped in `caffeinate -i`, so the Mac does not
#              sleep while it runs (the lid must stay open);
#            - NEWS_STARTED_BY tells the job who started it (dashboard /
#              schedule / terminal); the job records its own run (ops.runs) with
#              heartbeat, so progress is read from the database;
#            - stdout and stderr go to data/logs/jobs/<time>_<job>.log, so even a
#              job that fails before its run record exists leaves a trace.
#            Only the jobs listed in launch_jobs() can be started, with their
#            options checked first (no free-form command line).
# Inputs:    a job name and its options.
# Outputs:   list(pid, log, command).
# Side effects: starts a process; writes a log file.
# ==============================================================================

#' The jobs that can be started and the options each one accepts (TRUE = flag without value)
launch_jobs <- function() {
  list(
    links        = list(script = "jobs/run_links.R",
                        options = c(from = FALSE, to = FALSE, outlets = FALSE, sitemaps = FALSE, `retry-of` = FALSE,
                                    `no-wayback` = TRUE, `with-wayback` = TRUE, wayback = TRUE, `wayback-of` = FALSE,
                                    `all-files` = TRUE, `dry-run` = TRUE, db = FALSE)),   # WB-2, WB-3
    articles     = list(script = "jobs/run_articles.R",
                        options = c(from = FALSE, to = FALSE, outlets = FALSE, size = FALSE, aggressiveness = FALSE, sleep = FALSE,
                                    spread = FALSE, `per-outlet` = FALSE, order = FALSE, statuses = FALSE,
                                    `include-parse-failures` = TRUE, `dry-run` = TRUE, db = FALSE)),
    cleaning     = list(script = "jobs/run_cleaning.R", options = c(`dry-run` = TRUE, db = FALSE)),
    parser_check = list(script = "jobs/run_parser_check.R",
                        options = c(live = TRUE, outlets = FALSE, `per-outlet` = FALSE, `no-upstream` = TRUE, `no-samples` = TRUE,
                                    db = FALSE)),
    discovery    = list(script = "jobs/run_discovery.R", options = c(outlets = FALSE, `dry-run` = TRUE, db = FALSE)),
    backup       = list(script = "jobs/run_backup.R", options = c(label = FALSE, `after-run` = FALSE, `no-restore-check` = TRUE, db = FALSE)))
}

#' The command line of a job (checked; nothing is started)
#' @param options named list, e.g. list(from = "2025-03-01", to = "2025-03-31", outlets = c("taz.de", "zeit.de"), `dry-run` = TRUE)
launch_command <- function(job, options = list()) {
  spec <- launch_jobs()[[job]]
  if (is.null(spec)) stop("Unknown job: ", job, ". Jobs: ", paste(names(launch_jobs()), collapse = ", "))
  bad <- setdiff(names(options), names(spec$options))
  if (length(bad)) stop("Option(s) not accepted by ", job, ": ", paste(bad, collapse = ", "))
  args <- character()
  for (k in names(options)) {
    v <- options[[k]]
    if (isTRUE(spec$options[[k]])) { if (isTRUE(v)) args <- c(args, paste0("--", k)); next }
    if (is.null(v) || !length(v) || all(is.na(v))) next
    v <- paste(as.character(v), collapse = ",")
    if (grepl("[[:space:];&|`$<>]", v)) stop("Option --", k, " contains characters that are not allowed: ", v)
    args <- c(args, paste0("--", k), v)
  }
  rscript <- file.path(R.home("bin"), "Rscript")
  cmd <- c(rscript, here::here(spec$script), args)
  caff <- Sys.which("caffeinate")
  if (nzchar(caff)) cmd <- c(unname(caff), "-i", cmd)
  cmd
}

#' Start a job in the background (detached; survives the caller)
#' @param started_by recorded in the run: dashboard, schedule or terminal
#' @return list(pid, log, command)
launch_job <- function(job, options = list(), started_by = "dashboard",
                       log_dir = here::here("data", "logs", "jobs")) {
  cmd <- launch_command(job, options)
  dir.create(log_dir, recursive = TRUE, showWarnings = FALSE)
  log <- file.path(log_dir, sprintf("%s_%s.log", format(Sys.time(), "%Y%m%d_%H%M%S"), job))
  p <- processx::process$new(cmd[1], cmd[-1], wd = here::here(), stdout = log, stderr = "2>&1",
                             env = c("current", NEWS_STARTED_BY = started_by), cleanup = FALSE, supervise = FALSE)
  list(pid = p$get_pid(), log = log, command = paste(cmd, collapse = " "))
}

#' Is a started job still running?
launch_running <- function(pid) run_process_alive(pid)
