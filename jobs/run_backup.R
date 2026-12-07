# ==============================================================================
# jobs/run_backup.R: back up the database and prove the backup restores (TODO DB-5)
# ==============================================================================
#
# Purpose:   One backup run (ops.runs kind 'backup'):
#            1. pg_dump of the whole database with a manifest of exact row
#               counts taken in the same snapshot (core/backup.R);
#            2. restore check: the backup is restored into the scratch
#               database and every table's row count compared (settings
#               backup.restore_check);
#            3. copy to the mirror folder, if one is set (backup.mirror_dir);
#               a missing mirror raises an alert but keeps the local backup;
#            4. retention (backup.keep_last / keep_weekly), only after a
#               backup that passed its restore check, never for labelled ones.
#            Started by the links and articles jobs when they finish (core/backup.R
#            backup_after_run; no schedule, Zorbey 2026-12-07), or by hand.
# Inputs:    --label <name>        keep this backup forever (e.g. before_import); no retention run
#            --after-run <run_id>  the scrape run this backup follows (recorded as the parent run)
#            --no-restore-check    skip step 2
#            --db main|test        default main
# Outputs:   data/backups/db/newsmedia_<UTC time>[_<label>].dump + .json; one run in ops.runs.
#            Exit status 0 if the backup (and its restore check) succeeded, 1 otherwise.
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default

main <- function() {
  s <- config_read_settings()
  b <- s$backup
  db <- arg_value("--db", "main")
  label <- arg_value("--label")
  check <- isTRUE(b$restore_check) && !"--no-restore-check" %in% args
  dir <- here::here(b$dir %||% file.path("data", "backups", "db"))
  con <- db_connect("owner", db)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  snap <- db_connect("owner", db)
  on.exit(DBI::dbDisconnect(snap), add = TRUE)
  after <- arg_value("--after-run")
  r <- run_start(con, "backup", label = label, parameters = list(db = db, restore_check = check, mirror = !is.null(b$mirror_dir)),
                 parent_run_id = if (is.null(after)) NULL else as.numeric(after))
  run_id <- r$run_id
  heartbeat <- function() run_heartbeat(con, run_id)
  event <- function(level, kind, message, details = NULL) {
    DBI::dbExecute(con, "INSERT INTO ops.run_events (run_id, at, level, kind, message, details) VALUES ($1, now(), $2, $3, $4, $5::jsonb)",
                   params = list(run_id, level, kind, message,
                                 if (is.null(details)) NA_character_ else as.character(jsonlite::toJSON(details, auto_unbox = TRUE))))
  }
  counts <- list()
  result <- tryCatch({
    bk <- backup_create(snap, db, dir, s, label = label, heartbeat = heartbeat)
    counts <- list(file = basename(bk$file), bytes = bk$bytes, sha256 = bk$sha256, tables = nrow(bk$counts),
                   rows = sum(bk$counts$n_rows), dump_seconds = bk$seconds)
    cat(sprintf("Backup %s: %.0f MB, %d tables, %s rows, %d s.\n", basename(bk$file), bk$bytes / 1e6, nrow(bk$counts),
                format(sum(bk$counts$n_rows), big.mark = ","), bk$seconds))
    if (check) {
      rc <- backup_restore_check(bk$file, s, heartbeat = heartbeat)
      counts$restore_check <- if (rc$ok) "passed" else "failed"
      counts$restore_seconds <- rc$seconds
      if (!rc$ok) stop("Restore check failed: ", paste(utils::head(rc$problems, 5), collapse = "; "))
      cat(sprintf("Restore check passed: %d tables, %s rows restored and identical to the manifest (%d s).\n",
                  rc$tables, format(rc$rows, big.mark = ","), rc$seconds))
    }
    if (!is.null(b$mirror_dir) && nzchar(b$mirror_dir)) {
      mirror <- path.expand(b$mirror_dir)
      ok <- tryCatch({ backup_mirror(bk$file, mirror); TRUE }, error = function(e) {
        event("warning", "backup_mirror_failed", conditionMessage(e))
        DBI::dbExecute(con, "INSERT INTO ops.alerts (rule, severity, run_id, details)
                             VALUES ('backup_mirror_failed', 'warning', $1, jsonb_build_object('error', $2::text)) ON CONFLICT DO NOTHING",
                       params = list(run_id, conditionMessage(e)))
        message("Mirror copy failed (the local backup is fine): ", conditionMessage(e))
        FALSE
      })
      counts$mirrored <- ok
      if (ok && is.null(label)) counts$pruned_mirror <- length(backup_prune(mirror, b$keep_last, b$keep_weekly))
    }
    if (is.null(label)) {
      removed <- backup_prune(dir, b$keep_last, b$keep_weekly)
      counts$pruned <- length(removed)
      if (length(removed)) event("info", "backup_pruned", sprintf("%d old backup(s) removed by retention", length(removed)),
                                 list(files = basename(removed)))
    }
    run_finish(con, run_id, "done", counts)
    0L
  }, error = function(e) {
    run_finish(con, run_id, "failed", counts, conditionMessage(e))
    message("Backup run ", run_id, " failed: ", conditionMessage(e))
    1L
  })
  cat(sprintf("Run %s: %s.\n", run_id, if (result == 0L) "done" else "failed"))
  result
}

status <- tryCatch(main(), error = function(e) { message("Backup failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
