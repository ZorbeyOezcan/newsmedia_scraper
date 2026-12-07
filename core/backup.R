# ==============================================================================
# core/backup.R: database backups and the restore check (TODO DB-5)
# ==============================================================================
#
# Purpose:   A backup is a pg_dump (custom format, compressed) of the whole
#            database, plus a manifest (<file>.json) that records what it
#            must contain: the row count of every table, taken in the SAME
#            snapshot as the dump (pg_export_snapshot), so the counts are
#            exact even while jobs keep writing. The restore check restores a
#            backup into the scratch database (NEWS_DB_RESTORE_NAME), compares
#            every table's row count with the manifest, runs the integrity
#            checks there and empties the scratch database again. A backup
#            that never restored is not trusted.
#            Retention: the newest `keep_last` backups, plus the newest
#            backup of each of the last `keep_weekly` weeks. Only backups
#            without a label are ever removed; labelled ones (e.g.
#            "before_db4", made by hand before a change) are kept.
#            Optional mirror: a second folder (external disk, Google Drive
#            folder) that receives a verified copy of every backup.
#            When: no schedule (Zorbey 2026-12-07). The links and articles jobs
#            start a backup when they finish (backup_after_run), because only a
#            scrape run changes the data; any time by hand: Rscript jobs/run_backup.R.
# Inputs:    settings$backup (config/settings.yaml); the owner login.
# Outputs:   files <dir>/newsmedia_<YYYYmmdd_HHMMSS UTC>[_<label>].dump + .json.
# Side effects: none when sourced. Functions run pg_dump / pg_restore and
#            write, copy and (retention) delete backup files.
# ==============================================================================

#' The tables a backup covers (every table of the project schemas)
backup_tables <- function(con) {
  DBI::dbGetQuery(con, "
    SELECT n.nspname || '.' || c.relname AS table_name
    FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
    WHERE c.relkind IN ('r', 'p') AND n.nspname IN ('config', 'links', 'articles', 'cleaning', 'ops', 'dashboard', 'public')
    ORDER BY 1")$table_name
}

#' Exact row count of every table (inside the caller's transaction/snapshot)
backup_table_counts <- function(con, tables = backup_tables(con)) {
  if (!length(tables)) return(data.frame(table_name = character(), n_rows = numeric()))
  parts <- vapply(tables, function(t) {
    q <- paste(DBI::dbQuoteIdentifier(con, strsplit(t, ".", fixed = TRUE)[[1]]), collapse = ".")
    sprintf("SELECT %s AS table_name, count(*)::bigint AS n_rows FROM %s", DBI::dbQuoteString(con, t), q)
  }, "")
  DBI::dbGetQuery(con, paste(parts, collapse = "\nUNION ALL\n"))
}

#' The PostgreSQL client binaries (pg_dump, pg_restore) matching the server's major version
backup_pg_bin <- function(con, settings) {
  dirs <- unique(c(settings$backup$pg_bin, dirname(Sys.which("pg_dump")), "/opt/homebrew/opt/postgresql@18/bin",
                   "/usr/local/opt/postgresql@18/bin", "/usr/lib/postgresql/18/bin"))
  dirs <- dirs[nzchar(dirs) & dirs != "." & file.exists(file.path(dirs, "pg_dump"))]
  server_major <- floor(as.numeric(DBI::dbGetQuery(con, "SHOW server_version_num")[[1]]) / 10000)
  for (d in dirs) {
    v <- tryCatch(system2(file.path(d, "pg_dump"), "--version", stdout = TRUE), error = function(e) "")
    major <- suppressWarnings(as.numeric(sub("^.* ([0-9]+)[.].*$", "\\1", v[1])))
    if (isTRUE(major >= server_major)) return(d)
  }
  stop("No pg_dump of version ", server_major, " or newer found; set backup.pg_bin in config/settings.yaml")
}

#' libpq environment for the owner login on a database ("main", "test" or "restore"); values never printed
backup_pg_env <- function(db = c("main", "test", "restore")) {
  db <- match.arg(db)
  db_load_renviron()
  vars <- db_role_vars("owner")
  name <- Sys.getenv(c(main = "NEWS_DB_NAME", test = "NEWS_DB_TEST_NAME", restore = "NEWS_DB_RESTORE_NAME")[[db]])
  if (!nzchar(name)) stop("The database name for '", db, "' is missing in .Renviron")
  c(PGHOST = Sys.getenv("NEWS_DB_HOST"), PGPORT = Sys.getenv("NEWS_DB_PORT"), PGUSER = Sys.getenv(vars[["user"]]),
    PGPASSWORD = Sys.getenv(vars[["password"]]), PGDATABASE = name)
}

#' Run a PostgreSQL client program; heartbeat while it runs; stop with its error output on failure
#' (output goes to temporary files, never to a pipe that could fill up and block the program)
#' @return the program's standard output lines
backup_run_pg <- function(bin, args, env, heartbeat = NULL, every_seconds = 30) {
  out <- tempfile(fileext = ".out"); err <- tempfile(fileext = ".err")
  on.exit(unlink(c(out, err)), add = TRUE)
  p <- processx::process$new(bin, args, env = c("current", env), stdout = out, stderr = err)
  last <- Sys.time()
  while (p$is_alive()) {
    p$wait(1000)
    if (!is.null(heartbeat) && difftime(Sys.time(), last, units = "secs") >= every_seconds) { heartbeat(); last <- Sys.time() }
  }
  if (p$get_exit_status() != 0) {
    msg <- if (file.exists(err)) paste(utils::tail(readLines(err, warn = FALSE), 5), collapse = " | ") else ""
    stop(basename(bin), " failed (exit ", p$get_exit_status(), "): ", msg)
  }
  if (file.exists(out)) readLines(out, warn = FALSE) else character()
}

#' File name of a backup: newsmedia_<YYYYmmdd_HHMMSS>[_<label>].dump
backup_file_name <- function(time = Sys.time(), label = NULL) {
  if (!is.null(label) && !grepl("^[a-z0-9_]+$", label)) stop("A backup label may only hold a-z, 0-9 and _")
  sprintf("newsmedia_%s%s.dump", format(time, "%Y%m%d_%H%M%S", tz = "UTC"), if (is.null(label)) "" else paste0("_", label))
}

#' Parse backup file names into time and label (NA label = made by the schedule, subject to retention)
backup_parse_names <- function(files) {
  b <- basename(files)
  m <- regmatches(b, regexec("^newsmedia_([0-9]{8}_[0-9]{6})(?:_([a-z0-9_]+))?[.]dump$", b, perl = TRUE))
  ok <- lengths(m) > 0
  data.frame(file = files[ok],
             time = as.POSIXct(vapply(m[ok], `[`, "", 2), format = "%Y%m%d_%H%M%S", tz = "UTC"),
             label = vapply(m[ok], function(x) if (nzchar(x[3])) x[3] else NA_character_, ""),
             stringsAsFactors = FALSE)
}

#' Which backups retention removes (pure): unlabelled ones beyond the newest `keep_last`,
#' except the newest of each of the last `keep_weekly` weeks
backup_retention <- function(files, keep_last = 7, keep_weekly = 4) {
  d <- backup_parse_names(files)
  d <- d[is.na(d$label), ]
  if (!nrow(d)) return(character())
  d <- d[order(d$time, decreasing = TRUE), ]
  keep <- seq_len(nrow(d)) <= keep_last
  week <- format(d$time, "%G-%V")
  newest_of_week <- !duplicated(week)
  keep <- keep | (newest_of_week & week %in% utils::head(unique(week), keep_weekly))
  d$file[!keep]
}

#' Make a backup: snapshot, counts, pg_dump with the same snapshot, verify, sha256, manifest
#'
#' @param con owner connection to the database to back up (its snapshot transaction is opened here)
#' @param db "main" or "test" (which database pg_dump reads)
#' @param dir target folder
#' @param heartbeat optional function called every 30 s while pg_dump runs
#' @return list(file, manifest_file, bytes, sha256, counts, seconds)
backup_create <- function(con, db, dir, settings, label = NULL, heartbeat = NULL) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  bin <- backup_pg_bin(con, settings)
  file <- file.path(dir, backup_file_name(Sys.time(), label))
  if (file.exists(file)) stop("Backup file exists already: ", file)
  partial <- paste0(file, ".partial")
  on.exit(unlink(partial), add = TRUE)            # left over only if something failed
  t0 <- Sys.time()
  DBI::dbExecute(con, "BEGIN ISOLATION LEVEL REPEATABLE READ READ ONLY")
  ended <- FALSE
  on.exit(if (!ended) try(DBI::dbExecute(con, "ROLLBACK"), silent = TRUE), add = TRUE)
  snapshot <- DBI::dbGetQuery(con, "SELECT pg_export_snapshot() AS s")$s
  counts <- backup_table_counts(con)
  info <- DBI::dbGetQuery(con, "SELECT current_database() AS database, current_setting('server_version') AS server_version, now() AS snapshot_at")
  migrations <- DBI::dbGetQuery(con, "SELECT filename FROM public.schema_migrations ORDER BY filename")$filename
  backup_run_pg(file.path(bin, "pg_dump"), c("--format=custom", "--compress=6", paste0("--snapshot=", snapshot),
                                             "--file", partial), backup_pg_env(db), heartbeat)
  DBI::dbExecute(con, "COMMIT"); ended <- TRUE
  toc <- backup_run_pg(file.path(bin, "pg_restore"), c("--list", partial), character())
  n_data <- sum(grepl(" TABLE DATA ", toc, fixed = TRUE))
  if (n_data < nrow(counts)) stop("The dump lists data for ", n_data, " tables, expected ", nrow(counts))
  sha <- digest::digest(file = partial, algo = "sha256")
  git <- run_git_state()
  manifest <- list(file = basename(file), created_at = format(t0, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                   snapshot_at = format(info$snapshot_at, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
                   database = info$database, server_version = info$server_version,
                   pg_dump = system2(file.path(bin, "pg_dump"), "--version", stdout = TRUE),
                   bytes = file.size(partial), sha256 = sha, label = label %||% NA_character_,
                   git_commit = git$commit, migrations = migrations, tables = nrow(counts),
                   rows = sum(counts$n_rows), table_counts = setNames(as.list(counts$n_rows), counts$table_name))
  manifest_file <- paste0(file, ".json")
  jsonlite::write_json(manifest, manifest_file, auto_unbox = TRUE, pretty = TRUE, digits = NA)
  file.rename(partial, file)
  list(file = file, manifest_file = manifest_file, bytes = manifest$bytes, sha256 = sha, counts = counts,
       seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

#' Read a backup's manifest
backup_manifest <- function(file) jsonlite::read_json(paste0(file, ".json"), simplifyVector = FALSE)

#' Copy a backup (dump + manifest) to the mirror folder and verify the copy's sha256
#' @return the path of the copy
backup_mirror <- function(file, mirror_dir) {
  if (!dir.exists(mirror_dir)) stop("The mirror folder is not available (disk not connected?): ", mirror_dir)
  target <- file.path(mirror_dir, basename(file))
  for (f in c(file, paste0(file, ".json"))) {
    t <- file.path(mirror_dir, basename(f))
    tmp <- paste0(t, ".partial")
    if (!file.copy(f, tmp, overwrite = TRUE)) stop("Copy to the mirror folder failed: ", t)
    file.rename(tmp, t)
  }
  if (!identical(digest::digest(file = target, algo = "sha256"), backup_manifest(file)$sha256)) {
    stop("The copy in the mirror folder does not match the backup's sha256: ", target)
  }
  target
}

#' Apply retention to a folder (dump + manifest removed together)
#' @return the removed dump files
backup_prune <- function(dir, keep_last = 7, keep_weekly = 4) {
  files <- list.files(dir, pattern = "^newsmedia_.*[.]dump$", full.names = TRUE)
  drop <- backup_retention(files, keep_last, keep_weekly)
  for (f in drop) unlink(c(f, paste0(f, ".json")))
  drop
}

#' Empty the scratch database of the restore check (refuses any other database)
backup_scratch_empty <- function(con) {
  db <- DBI::dbGetQuery(con, "SELECT current_database() AS d")$d
  db_load_renviron()
  if (!identical(db, Sys.getenv("NEWS_DB_RESTORE_NAME")) || db %in% Sys.getenv(c("NEWS_DB_NAME", "NEWS_DB_TEST_NAME"))) {
    stop("Refusing to empty database ", db, ": only the restore-check database may be emptied")
  }
  DBI::dbExecute(con, "SET client_min_messages = warning")
  DBI::dbExecute(con, "DROP SCHEMA IF EXISTS config, links, articles, cleaning, ops, dashboard, analysis, publish CASCADE")
  objs <- DBI::dbGetQuery(con, "
    SELECT CASE c.relkind WHEN 'v' THEN 'VIEW' WHEN 'm' THEN 'MATERIALIZED VIEW' WHEN 'S' THEN 'SEQUENCE' ELSE 'TABLE' END AS kind,
           quote_ident(c.relname) AS name
    FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
    WHERE n.nspname = 'public' AND c.relkind IN ('r', 'p', 'v', 'm', 'S')
      AND NOT EXISTS (SELECT 1 FROM pg_depend d WHERE d.objid = c.oid AND d.deptype IN ('a', 'i'))")
  for (i in seq_len(nrow(objs))) DBI::dbExecute(con, sprintf("DROP %s IF EXISTS public.%s CASCADE", objs$kind[i], objs$name[i]))
  fns <- DBI::dbGetQuery(con, "SELECT p.oid::regprocedure::text AS sig FROM pg_proc p JOIN pg_namespace n ON n.oid = p.pronamespace
                               WHERE n.nspname = 'public' AND pg_get_userbyid(p.proowner) = current_user")$sig
  for (f in fns) DBI::dbExecute(con, sprintf("DROP FUNCTION IF EXISTS %s CASCADE", f))
  invisible(TRUE)
}

#' Restore a backup into the scratch database and compare it with its manifest
#'
#' @param file the .dump file (its .json manifest must be next to it)
#' @param keep TRUE leaves the restored data in the scratch database (for inspection)
#' @return list(ok, problems, tables, rows, seconds)
backup_restore_check <- function(file, settings, keep = FALSE, heartbeat = NULL) {
  t0 <- Sys.time()
  manifest <- backup_manifest(file)
  problems <- character()
  if (!identical(digest::digest(file = file, algo = "sha256"), manifest$sha256)) {
    return(list(ok = FALSE, problems = "the file's sha256 differs from its manifest (damaged or changed)",
                tables = NA, rows = NA, seconds = NA))
  }
  scratch <- db_connect("owner", "restore")
  on.exit(DBI::dbDisconnect(scratch), add = TRUE)
  bin <- backup_pg_bin(scratch, settings)
  backup_scratch_empty(scratch)
  if (!keep) on.exit(try(backup_scratch_empty(scratch), silent = TRUE), add = TRUE, after = FALSE)
  backup_run_pg(file.path(bin, "pg_restore"), c("--dbname", backup_pg_env("restore")[["PGDATABASE"]], "--exit-on-error",
                                                "--jobs", as.character(settings$backup$restore_jobs %||% 4), file),
                backup_pg_env("restore"), heartbeat)
  got <- backup_table_counts(scratch)
  want <- data.frame(table_name = names(manifest$table_counts), n_rows = as.numeric(unlist(manifest$table_counts)))
  cmp <- merge(want, got, by = "table_name", all = TRUE, suffixes = c("_manifest", "_restored"))
  bad <- cmp[is.na(cmp$n_rows_manifest) | is.na(cmp$n_rows_restored) | cmp$n_rows_manifest != cmp$n_rows_restored, ]
  if (nrow(bad)) problems <- c(problems, sprintf("%s: %s rows in the manifest, %s restored", bad$table_name,
                                                 bad$n_rows_manifest, bad$n_rows_restored))
  mig <- DBI::dbGetQuery(scratch, "SELECT filename FROM public.schema_migrations ORDER BY filename")$filename
  if (!identical(mig, unlist(manifest$migrations))) problems <- c(problems, "the applied migrations differ from the manifest")
  integ <- tryCatch(DBI::dbGetQuery(scratch, "SELECT count(*) AS n FROM dashboard.integrity_checks WHERE severity = 'error'")$n,
                    error = function(e) NA)
  if (!isTRUE(integ == 0)) problems <- c(problems, sprintf("integrity checks on the restored data: %s error row(s)", integ))
  list(ok = !length(problems), problems = problems, tables = nrow(got), rows = sum(got$n_rows),
       seconds = round(as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}

#' Start a backup in the background after a scrape run that wrote data (settings backup.after_scrape_runs)
#'
#' Only for the main database and only when the run sent requests (a run the
#' VPN gate refused changed nothing). The backup is its own run (kind backup)
#' with the scrape run as parent; it never changes the scrape run's result.
#' @param launcher replaceable in tests (core/launch.R launch_job)
#' @return list(started, reason) or list(started = TRUE, pid, log)
backup_after_run <- function(con, run_id, db, settings, launcher = launch_job) {
  if (!isTRUE(settings$backup$after_scrape_runs)) return(list(started = FALSE, reason = "switched off (backup.after_scrape_runs)"))
  if (!identical(db, "main")) return(list(started = FALSE, reason = "only the main database is backed up"))
  n <- DBI::dbGetQuery(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1", params = list(run_id))$n
  if (!isTRUE(n > 0)) return(list(started = FALSE, reason = "the run sent no requests, so nothing changed"))
  j <- launcher("backup", list(db = db, `after-run` = run_id), started_by = Sys.getenv("NEWS_STARTED_BY", "terminal"))
  list(started = TRUE, pid = j$pid, log = j$log)
}
