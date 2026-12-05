# ==============================================================================
# core/db_migrate.R: apply the database schema files in order
# ==============================================================================
#
# Purpose:   Brings a database up to date with database/schema/ and
#            database/views/ (database/database_settings.md, section 8,
#            "Changing the structure").
#            - Schema files `NNN_<what>.sql` are migrations: applied once, in
#              number order, each in its own transaction, and recorded with
#              their sha256 in public.schema_migrations. An applied file must
#              never change: a changed or missing applied file stops everything.
#            - View files `NN_<what>.sql` are repeatable (CREATE OR REPLACE /
#              DROP + CREATE). When any of them is new or changed, or when a
#              migration was applied, all view files are re-applied in name
#              order in one transaction and recorded in public.view_versions.
# Inputs:    an owner connection (db_connect("owner", ...)), the two folders.
# Outputs:   a list describing what was (or, in a dry run, would be) applied.
# Side effects: none when sourced. db_migrate() changes the database unless
#            dry_run = TRUE. Two migrations never run at once (advisory lock).
# ==============================================================================

#' sha256 of a file, as lower-case hex
db_file_sha256 <- function(path) {
  digest::digest(file = path, algo = "sha256")
}

#' Current git commit of the project and whether database/ has local changes
db_git_state <- function(root = here::here()) {
  commit <- tryCatch(
    suppressWarnings(system2("git", c("-C", shQuote(root), "rev-parse", "HEAD"),
                             stdout = TRUE, stderr = FALSE)),
    error = function(e) character()
  )
  dirty <- tryCatch(
    suppressWarnings(system2("git", c("-C", shQuote(root), "status", "--porcelain",
                                      "--", "database"),
                             stdout = TRUE, stderr = FALSE)),
    error = function(e) character()
  )
  list(
    commit = if (length(commit) == 1 && grepl("^[0-9a-f]{40}$", commit)) commit else NA_character_,
    dirty  = length(dirty) > 0
  )
}

#' List the migration files (NNN_name.sql) with version and checksum
db_migration_files <- function(dir = here::here("database", "schema")) {
  paths <- sort(list.files(dir, pattern = "[.]sql$", full.names = TRUE))
  names <- basename(paths)
  bad <- names[!grepl("^[0-9]{3}_[a-z0-9_]+[.]sql$", names)]
  if (length(bad) > 0) {
    stop("Migration file names must look like 001_what.sql: ", paste(bad, collapse = ", "))
  }
  version <- as.integer(substr(names, 1, 3))
  if (anyDuplicated(version)) {
    stop("Two migration files share a number: ",
         paste(names[version %in% version[duplicated(version)]], collapse = ", "))
  }
  data.frame(
    version  = version,
    filename = names,
    path     = paths,
    sha256   = vapply(paths, db_file_sha256, character(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )
}

#' List the repeatable view files (NN_name.sql) with checksum, in apply order
db_view_files <- function(dir = here::here("database", "views")) {
  paths <- sort(list.files(dir, pattern = "[.]sql$", full.names = TRUE))
  names <- basename(paths)
  bad <- names[!grepl("^[0-9]{2}_[a-z0-9_]+[.]sql$", names)]
  if (length(bad) > 0) {
    stop("View file names must look like 10_what.sql: ", paste(bad, collapse = ", "))
  }
  data.frame(
    filename = names,
    path     = paths,
    sha256   = vapply(paths, db_file_sha256, character(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )
}

#' Refuse SQL files that manage transactions themselves
#'
#' The migration tool wraps each file in a transaction; a COMMIT inside a
#' file would end it early and break the all-or-nothing guarantee.
db_check_sql_text <- function(sql, filename) {
  pattern <- "(?im)^\\s*(commit|rollback|start\\s+transaction|begin\\s*(transaction|work)?\\s*;)"
  if (grepl(pattern, sql, perl = TRUE)) {
    stop(filename, " contains transaction control (BEGIN;/COMMIT/ROLLBACK). ",
         "Remove it: the migration tool runs each file in its own transaction.")
  }
  invisible(TRUE)
}

#' Create the bookkeeping tables if they do not exist yet
db_ensure_bookkeeping <- function(con) {
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS public.schema_migrations (
      version     integer PRIMARY KEY CHECK (version > 0),
      filename    text NOT NULL UNIQUE,
      sha256      text NOT NULL CHECK (sha256 ~ '^[0-9a-f]{64}$'),
      applied_at  timestamptz NOT NULL DEFAULT now(),
      applied_by  text NOT NULL DEFAULT current_user,
      git_commit  text,
      git_dirty   boolean,
      duration_ms integer
    );
    COMMENT ON TABLE public.schema_migrations IS
      'One row per applied file in database/schema/ (tools/db_migrate.R). An applied file is never edited: its sha256 is checked on every run.';
    CREATE TABLE IF NOT EXISTS public.view_versions (
      filename   text PRIMARY KEY,
      sha256     text NOT NULL CHECK (sha256 ~ '^[0-9a-f]{64}$'),
      applied_at timestamptz NOT NULL DEFAULT now(),
      applied_by text NOT NULL DEFAULT current_user,
      git_commit text,
      git_dirty  boolean
    );
    COMMENT ON TABLE public.view_versions IS
      'One row per file in database/views/ as last applied. View files are repeatable: all of them are re-applied when one changes.';
    COMMENT ON COLUMN public.schema_migrations.version     IS 'Number of the migration file (NNN in NNN_name.sql).';
    COMMENT ON COLUMN public.schema_migrations.filename    IS 'File name in database/schema/.';
    COMMENT ON COLUMN public.schema_migrations.sha256      IS 'sha256 of the file when applied; the file must never change afterwards.';
    COMMENT ON COLUMN public.schema_migrations.applied_at  IS 'When it was applied.';
    COMMENT ON COLUMN public.schema_migrations.applied_by  IS 'Database login that applied it.';
    COMMENT ON COLUMN public.schema_migrations.git_commit  IS 'Git commit of the project at that time.';
    COMMENT ON COLUMN public.schema_migrations.git_dirty   IS 'True if database/ had uncommitted changes at that time.';
    COMMENT ON COLUMN public.schema_migrations.duration_ms IS 'How long applying it took, in milliseconds.';
    COMMENT ON COLUMN public.view_versions.filename        IS 'File name in database/views/.';
    COMMENT ON COLUMN public.view_versions.sha256          IS 'sha256 of the file as last applied.';
    COMMENT ON COLUMN public.view_versions.applied_at      IS 'When it was last applied.';
    COMMENT ON COLUMN public.view_versions.applied_by      IS 'Database login that applied it.';
    COMMENT ON COLUMN public.view_versions.git_commit      IS 'Git commit of the project at that time.';
    COMMENT ON COLUMN public.view_versions.git_dirty       IS 'True if database/ had uncommitted changes at that time.';",
    immediate = TRUE)
  invisible(TRUE)
}

#' Stop unless the three project logins exist (they are referenced in grants)
db_check_roles <- function(con) {
  needed <- c("newsmedia_owner", "newsmedia_writer", "newsmedia_reader")
  found  <- DBI::dbGetQuery(con, paste0(
    "SELECT rolname FROM pg_roles WHERE rolname IN (",
    paste(DBI::dbQuoteString(con, needed), collapse = ", "), ")"))$rolname
  missing <- setdiff(needed, found)
  if (length(missing) > 0) {
    stop("Missing database logins: ", paste(missing, collapse = ", "),
         ". Run: bash tools/db_bootstrap.sh")
  }
  invisible(TRUE)
}

#' Compare the files on disk with what the database has applied
db_migration_plan <- function(con,
                              schema_dir = here::here("database", "schema"),
                              view_dir   = here::here("database", "views"),
                              create_bookkeeping = TRUE) {
  if (create_bookkeeping) db_ensure_bookkeeping(con)
  files <- db_migration_files(schema_dir)
  views <- db_view_files(view_dir)
  has_bookkeeping <- DBI::dbGetQuery(con, "
    SELECT to_regclass('public.schema_migrations') IS NOT NULL
       AND to_regclass('public.view_versions') IS NOT NULL AS ok")$ok
  if (has_bookkeeping) {
    applied <- DBI::dbGetQuery(con, "SELECT version, filename, sha256 FROM public.schema_migrations ORDER BY version")
    view_db <- DBI::dbGetQuery(con, "SELECT filename, sha256 FROM public.view_versions")
  } else {
    # Only in a dry run on a database that was never migrated.
    applied <- data.frame(version = integer(), filename = character(), sha256 = character())
    view_db <- data.frame(filename = character(), sha256 = character())
  }

  # An applied migration must still exist, under the same name and content.
  missing_on_disk <- applied[!applied$version %in% files$version, , drop = FALSE]
  both    <- merge(applied, files, by = "version", suffixes = c("_db", "_disk"))
  changed <- both[both$sha256_db != both$sha256_disk | both$filename_db != both$filename_disk, , drop = FALSE]
  pending <- files[!files$version %in% applied$version, , drop = FALSE]

  # A pending file numbered below an applied one means the order was broken.
  if (nrow(pending) > 0 && nrow(applied) > 0 && min(pending$version) < max(applied$version)) {
    stop("Pending migration ", pending$filename[1], " is numbered below the newest applied one (",
         max(applied$version), "). Give it the next free number.")
  }

  views$status <- ifelse(!views$filename %in% view_db$filename, "new",
                  ifelse(views$sha256 != view_db$sha256[match(views$filename, view_db$filename)],
                         "changed", "unchanged"))
  list(
    pending         = pending,
    changed         = changed,
    missing_on_disk = missing_on_disk,
    views           = views,
    views_removed   = setdiff(view_db$filename, views$filename)
  )
}

#' Apply pending migrations and (if needed) all view files
#'
#' @param con Owner connection.
#' @param dry_run If TRUE, only report what would be applied.
#' @param verbose Print progress.
#' @return A list with `applied` (file names) and `views_applied` (logical).
db_migrate <- function(con,
                       schema_dir = here::here("database", "schema"),
                       view_dir   = here::here("database", "views"),
                       dry_run    = FALSE,
                       verbose    = TRUE) {
  say <- function(...) if (verbose) cat(..., "\n", sep = "")

  db_check_roles(con)
  DBI::dbExecute(con, "SET client_min_messages = warning")  # hide "does not exist, skipping" notices
  DBI::dbExecute(con, "SELECT pg_advisory_lock(hashtext('newsmedia:migrate'))")
  on.exit(DBI::dbExecute(con, "SELECT pg_advisory_unlock(hashtext('newsmedia:migrate'))"),
          add = TRUE)

  plan <- db_migration_plan(con, schema_dir, view_dir, create_bookkeeping = !dry_run)
  if (nrow(plan$changed) > 0) {
    stop("Applied migration files were changed on disk: ",
         paste(plan$changed$filename_disk, collapse = ", "),
         ". Never edit an applied file; restore it and add a new numbered file instead.")
  }
  if (nrow(plan$missing_on_disk) > 0) {
    stop("Applied migrations are missing on disk: ",
         paste(plan$missing_on_disk$filename, collapse = ", "),
         ". Is this the right branch?")
  }
  if (length(plan$views_removed) > 0) {
    warning("View files were removed but their views may still exist: ",
            paste(plan$views_removed, collapse = ", "),
            ". Drop those views in a migration.")
  }

  views_needed <- nrow(plan$pending) > 0 || any(plan$views$status != "unchanged")
  say(sprintf("Database %s: %d migration(s) pending, view files %s.",
              DBI::dbGetQuery(con, "SELECT current_database() AS d")$d,
              nrow(plan$pending),
              if (views_needed) "to (re)apply" else "up to date"))
  if (dry_run) {
    for (f in plan$pending$filename) say("  would apply ", f)
    if (views_needed) for (i in seq_len(nrow(plan$views))) {
      say("  would apply view file ", plan$views$filename[i], " (", plan$views$status[i], ")")
    }
    return(invisible(list(applied = character(), views_applied = FALSE, plan = plan)))
  }

  git <- db_git_state()
  applied <- character()
  for (i in seq_len(nrow(plan$pending))) {
    f   <- plan$pending[i, ]
    sql <- paste(readLines(f$path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    db_check_sql_text(sql, f$filename)
    started <- Sys.time()
    DBI::dbWithTransaction(con, {
      DBI::dbExecute(con, sql, immediate = TRUE)
      DBI::dbExecute(con, "
        INSERT INTO public.schema_migrations (version, filename, sha256, git_commit, git_dirty, duration_ms)
        VALUES ($1, $2, $3, $4, $5, $6)",
        params = list(f$version, f$filename, f$sha256, git$commit, git$dirty,
                      as.integer(round(as.numeric(difftime(Sys.time(), started, units = "secs")) * 1000))))
    })
    applied <- c(applied, f$filename)
    say("  applied ", f$filename)
  }

  if (views_needed) {
    DBI::dbWithTransaction(con, {
      for (i in seq_len(nrow(plan$views))) {
        v   <- plan$views[i, ]
        sql <- paste(readLines(v$path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
        db_check_sql_text(sql, v$filename)
        DBI::dbExecute(con, sql, immediate = TRUE)
        DBI::dbExecute(con, "
          INSERT INTO public.view_versions (filename, sha256, git_commit, git_dirty)
          VALUES ($1, $2, $3, $4)
          ON CONFLICT (filename) DO UPDATE
            SET sha256 = EXCLUDED.sha256, applied_at = now(), applied_by = current_user,
                git_commit = EXCLUDED.git_commit, git_dirty = EXCLUDED.git_dirty",
          params = list(v$filename, v$sha256, git$commit, git$dirty))
      }
    })
    say("  applied ", nrow(plan$views), " view file(s)")
  }
  invisible(list(applied = applied, views_applied = views_needed, plan = plan))
}
