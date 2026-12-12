# ==============================================================================
# core/runs.R: run records (TODO CORE-1)
# ==============================================================================
#
# Purpose:   Every job is one row in ops.runs (CLAUDE.md section 5.1 rule 4):
#            run_start() syncs git config/ into config.*, registers the rule
#            versions and records the run with its settings, git commit, host
#            and process; run_heartbeat() shows the job is alive (the
#            dashboard alerts when it stops); run_finish() closes it with the
#            reconciled counts. run_recover() marks runs whose process died as
#            crashed (after their buffers were uploaded, see core/buffer.R).
#            Both then recount the Overview's summary tables for the run
#            (APP-14, core/summary.R).
#            run_power_warning() (CORE-7): a run that starts on battery gets a
#            warning event (with the lid closed the Mac sleeps and the run pauses).
#            run_disk_check() (CORE-7; CLAUDE.md 5.3 step 1): a run does not
#            start when the volume of data/raw or data/spool has less free space
#            than raw_files.min_free_disk_gb.
# Inputs:    a writer (or owner) connection.
# Outputs:   run ids, run rows.
# Side effects: none when sourced; the functions write ops.runs (and run_finish(),
#            run_recover() the dashboard.summary_* tables).
# ==============================================================================

#' Git commit of the working tree and whether it has uncommitted changes
run_git_state <- function(root = here::here()) {
  commit <- tryCatch(suppressWarnings(system2("git", c("-C", shQuote(root), "rev-parse", "HEAD"), stdout = TRUE, stderr = FALSE)),
                     error = function(e) character())
  dirty <- tryCatch(suppressWarnings(system2("git", c("-C", shQuote(root), "status", "--porcelain", "--untracked-files=no"),
                                             stdout = TRUE, stderr = FALSE)), error = function(e) character())
  list(commit = if (length(commit) == 1 && grepl("^[0-9a-f]{40}$", commit)) commit else NA_character_,
       dirty = length(dirty) > 0)
}

#' Start a run: sync config, register rule versions, insert the run row
#'
#' @param kind links, articles, cleaning, discovery, reparse, parser_check, ...
#' @param parameters a named list (stored as JSON)
#' @return list(run_id, versions = data.frame from config_register_versions(), git)
run_start <- function(con, kind, label = NULL, parameters = list(), window_from = NULL, window_to = NULL,
                      outlets = NULL, started_by = Sys.getenv("NEWS_STARTED_BY", "terminal"), parent_run_id = NULL) {
  config_sync(con)
  config_sync_user_agents(con)
  git <- run_git_state()
  versions <- config_register_versions(con, git$commit)
  cfg <- versions[versions$kind != "parser", ]
  config_sha <- jsonlite::toJSON(setNames(as.list(cfg$sha256), cfg$path), auto_unbox = TRUE)
  run_id <- DBI::dbGetQuery(con, "
    INSERT INTO ops.runs (kind, status, label, window_from, window_to, outlets, parameters, git_commit, git_dirty,
                          config_sha256, host, pid, r_version, started_by, parent_run_id, started_at, heartbeat_at)
    VALUES ($1, 'running', $2, $3::date, $4::date, $5::text[], $6::jsonb, $7, $8, $9::jsonb, $10, $11, $12, $13, $14, now(), now())
    RETURNING run_id",
    params = list(kind, label %||% NA_character_,
                  if (is.null(window_from)) NA_character_ else as.character(window_from),
                  if (is.null(window_to)) NA_character_ else as.character(window_to),
                  if (is.null(outlets)) NA_character_ else paste0("{", paste0('"', outlets, '"', collapse = ","), "}"),
                  as.character(jsonlite::toJSON(parameters, auto_unbox = TRUE, null = "null")),
                  git$commit, git$dirty, as.character(config_sha), Sys.info()[["nodename"]], Sys.getpid(),
                  R.version.string, started_by, if (is.null(parent_run_id)) NA_integer_ else parent_run_id))$run_id
  list(run_id = run_id, versions = versions, git = git)
}

#' Show that the run is alive; optionally store progress (a named list)
run_heartbeat <- function(con, run_id, progress = NULL) {
  if (is.null(progress)) {
    DBI::dbExecute(con, "UPDATE ops.runs SET heartbeat_at = now() WHERE run_id = $1", params = list(run_id))
  } else {
    DBI::dbExecute(con, "UPDATE ops.runs SET heartbeat_at = now(), progress = $2::jsonb WHERE run_id = $1",
                   params = list(run_id, as.character(jsonlite::toJSON(progress, auto_unbox = TRUE, null = "null"))))
  }
  invisible(TRUE)
}

#' A heartbeat that writes at most once every `every_seconds` (cheap to call after every request)
#'
#' Returns function(progress = NULL): records the heartbeat (and progress) when
#' enough time has passed since the last one, so the dashboard's stalled-run
#' alert (dashboard.alerts_current, heartbeat_stopped) never fires on a run that
#' is only slow (pauses between requests). Best effort: a database that is
#' briefly unreachable does not stop the run; the next call tries again.
#' `progress` may also be a function that returns the list: it is then only
#' called when the heartbeat is actually written (live progress, APP-8). A
#' failing progress function never stops the run: its error is stored as the
#' progress instead, so the dashboard shows it.
run_beat <- function(con, run_id, every_seconds = 60) {
  last <- Sys.time()
  function(progress = NULL) {
    if (as.numeric(difftime(Sys.time(), last, units = "secs")) < every_seconds) return(invisible(FALSE))
    if (is.function(progress)) {
      progress <- tryCatch(progress(), error = function(e) list(progress_error = conditionMessage(e)))
    }
    ok <- tryCatch(run_heartbeat(con, run_id, progress), error = function(e) FALSE)
    if (isTRUE(ok)) last <<- Sys.time()
    invisible(isTRUE(ok))
  }
}

#' Finish a run: done, failed or cancelled, with counts and the reason
#'
#' Then recounts the Overview's summary tables for what the run touched (APP-14,
#' core/summary.R; only kinds that change the counts, a few seconds up to ~25 s for
#' all outlets). A failed recount is reported and leaves the run finished. Call it
#' outside any open transaction.
run_finish <- function(con, run_id, status = c("done", "failed", "cancelled"), counts = NULL, error_message = NULL) {
  status <- match.arg(status)
  DBI::dbExecute(con, "
    UPDATE ops.runs SET status = $2, finished_at = now(), heartbeat_at = now(),
                        counts = coalesce($3::jsonb, counts), error_message = $4
    WHERE run_id = $1",
    params = list(run_id, status,
                  if (is.null(counts)) NA_character_ else as.character(jsonlite::toJSON(counts, auto_unbox = TRUE, null = "null")),
                  error_message %||% NA_character_))
  summary_refresh_after_run(con, run_id)
  invisible(TRUE)
}

#' TRUE if a process with this id runs on this machine
run_process_alive <- function(pid) {
  if (is.na(pid)) return(FALSE)
  out <- suppressWarnings(system2("ps", c("-p", as.integer(pid), "-o", "pid="), stdout = TRUE, stderr = FALSE))
  length(out) > 0 && nzchar(trimws(out[1]))
}

#' Mark runs of this host whose process is gone as crashed and release their claims
#' @return the run ids marked crashed
run_recover <- function(con, host = Sys.info()[["nodename"]]) {
  running <- DBI::dbGetQuery(con, "SELECT run_id, pid FROM ops.runs WHERE status = 'running' AND host = $1",
                             params = list(host))
  dead <- running$run_id[!vapply(running$pid, run_process_alive, TRUE) & running$pid != Sys.getpid()]
  for (r in dead) {
    DBI::dbWithTransaction(con, {
      claim_release_run(con, r)
      DBI::dbExecute(con, "UPDATE links.sitemap_crawls SET status = 'total_error', finished_at = now()
                           WHERE run_id = $1 AND status = 'in_progress'", params = list(r))
      DBI::dbExecute(con, "UPDATE ops.runs SET status = 'crashed', finished_at = now(),
                             error_message = 'process ended without finishing the run (recovered by a later job)'
                           WHERE run_id = $1 AND status = 'running'", params = list(r))
    })
    summary_refresh_after_run(con, r)       # what it uploaded before it died counts too (APP-14)
  }
  dead
}

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

#' The per-outlet report of a run (AUTO-2; database function dashboard.run_report)
#' @return data.frame, one row per outlet: requests by result, articles, blocks, links, success rate vs baseline
run_report <- function(con, run_id) {
  DBI::dbGetQuery(con, "SELECT * FROM dashboard.run_report($1)", params = list(run_id))
}

#' Print a run report for the terminal / job log; outlets whose success rate fell
#' more than 20 points below their baseline are marked
run_report_print <- function(con, run_id) {
  r <- tryCatch(run_report(con, run_id), error = function(e) NULL)
  if (is.null(r) || !nrow(r)) return(invisible(NULL))
  drop <- !is.na(r$baseline_success_rate) & !is.na(r$success_rate) & r$success_rate < r$baseline_success_rate - 0.2
  r$note <- ifelse(drop, "<- below its usual success rate", "")
  cols <- intersect(c("domain", "requests", "succeeded", "errors", "retries", "parse_failures", "articles", "paywalled", "blocks",
                      "links_seen", "new_links", "success_rate", "baseline_success_rate", "note"), names(r))
  keep <- vapply(cols, function(k) !is.numeric(r[[k]]) || any(r[[k]] != 0, na.rm = TRUE), TRUE)
  cat("\nRun report per outlet:\n")
  print(r[, cols[keep], drop = FALSE], row.names = FALSE)
  invisible(r)
}

#' Where the Mac draws its power from: "ac", "battery", or NA (not a Mac, or unknown)
run_power_source <- function() {
  if (!identical(Sys.info()[["sysname"]], "Darwin") || !nzchar(Sys.which("pmset"))) return(NA_character_)
  out <- tryCatch(suppressWarnings(system2("pmset", c("-g", "batt"), stdout = TRUE, stderr = FALSE)), error = function(e) character())
  if (any(grepl("Battery Power", out, fixed = TRUE))) "battery" else if (any(grepl("AC Power", out, fixed = TRUE))) "ac" else NA_character_
}

#' A warning event (and a line in the job log) when a run starts on battery (CORE-7)
#' @param power the power source (run_power_source(); replaceable in tests)
#' @return TRUE if the warning was written
run_power_warning <- function(buf, power = run_power_source()) {
  if (!identical(power, "battery")) return(invisible(FALSE))
  msg <- paste("the Mac runs on battery: plug it in. With the lid closed it sleeps and the run pauses until it wakes;",
               "an empty battery ends it.")
  message("Warning: ", msg)
  buffer_write(buf, "run_events", data.frame(at = buffer_time(Sys.time()), level = "warning", kind = "on_battery", message = msg))
  invisible(TRUE)
}

#' Free space in GB on the volume that holds a path (df -Pk), NA if unknown
run_disk_free_gb <- function(path) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  out <- tryCatch(suppressWarnings(system2("df", c("-Pk", shQuote(path)), stdout = TRUE, stderr = FALSE)), error = function(e) character())
  if (length(out) < 2L) return(NA_real_)
  f <- strsplit(trimws(out[length(out)]), "[[:space:]]+")[[1]]
  as.numeric(f[4]) / 1024^2
}

#' Enough free disk space for a run? (CLAUDE.md 5.3 step 1, CORE-7)
#' @param paths the directories the run writes to (raw files, buffer)
#' @param min_gb the least free space on each of their volumes (NULL or NA: no check)
#' @return list(ok, free_gb, path, min_gb): the tightest volume; unknown space does not block
run_disk_check <- function(paths, min_gb) {
  free <- vapply(paths, run_disk_free_gb, 1)
  i <- which.min(replace(free, is.na(free), Inf))
  ok <- is.null(min_gb) || is.na(min_gb) || all(is.na(free) | free >= min_gb)
  list(ok = ok, free_gb = unname(free[i]), path = unname(paths[i]), min_gb = min_gb)
}

#' The sentence for a run that did not start for lack of disk space
run_disk_text <- function(d) {
  sprintf("not enough disk space: %.1f GB free on the volume of %s, at least %s GB needed (raw_files.min_free_disk_gb): no request was sent",
          d$free_gb, d$path, d$min_gb)
}
