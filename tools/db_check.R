# ==============================================================================
# tools/db_check.R: check that the project database is reachable and set up
# ==============================================================================
#
# Purpose:   Connects with all three project logins (owner, writer, reader)
#            and checks the server, the database settings, that every schema
#            migration and view file is applied, the permissions of each login
#            and that dashboard.integrity_checks is empty.
#            Read-only: creates and changes nothing.
# Inputs:    --db main|test (default main). Connection settings from the
#            project `.Renviron` via core/db.R. Passwords are never printed.
# Outputs:   A short report on the console. Exit status 1 if a check fails.
# Run:       Rscript tools/db_check.R [--db test]   (from the project root,
#            without --vanilla: --vanilla skips `.Rprofile`, so renv is not
#            activated and RPostgres, which lives in the renv library, is not
#            found)
#
# ==============================================================================

suppressPackageStartupMessages({
  library(DBI)
  library(RPostgres)
})
source(here::here("core", "db.R"))
source(here::here("core", "db_migrate.R"))

args   <- commandArgs(trailingOnly = TRUE)
target <- if ("--db" %in% args) args[which(args == "--db") + 1] else sub("^--db=", "", grep("^--db=", args, value = TRUE)[1])
if (is.na(target) || !nzchar(target)) target <- "main"
if (!target %in% c("main", "test")) stop("--db must be main or test")

data_schemas <- c("config", "links", "articles", "cleaning", "ops")
all_schemas  <- c(data_schemas, "dashboard", "public")
failures <- character()

check <- function(label, ok, detail = "") {
  ok <- isTRUE(ok)
  cat(sprintf("  [%s] %s%s\n", if (ok) "ok" else "FAIL", label,
              if (nzchar(detail)) paste0(": ", detail) else ""))
  if (!ok) failures <<- c(failures, label)
}

connect_or_fail <- function(role) {
  con <- tryCatch(db_connect(role, target), error = function(e) e)
  if (inherits(con, "error")) {
    check(sprintf("%s can connect", role), FALSE, conditionMessage(con))
    return(NULL)
  }
  con
}

# Tables and views of the project schemas the login cannot use as expected.
privilege_gaps <- function(con, privilege, schemas, expect) {
  sql <- paste0("
    SELECT n.nspname || '.' || c.relname AS name
    FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
    WHERE c.relkind IN ('r', 'p', 'v') AND n.nspname IN (",
    paste(dbQuoteString(con, schemas), collapse = ", "), ")
      AND has_table_privilege(c.oid, ", dbQuoteString(con, privilege), ") <> ", if (expect) "true" else "false")
  dbGetQuery(con, sql)$name
}

cat(sprintf("Database %s (%s) on %s:%s\n",
            Sys.getenv(if (target == "main") "NEWS_DB_NAME" else "NEWS_DB_TEST_NAME"),
            target, Sys.getenv("NEWS_DB_HOST"), Sys.getenv("NEWS_DB_PORT")))

# ---- Owner -----------------------------------------------------------------
owner <- connect_or_fail("owner")
if (!is.null(owner)) {
  info <- dbGetQuery(owner, "
    SELECT current_setting('server_version') AS server_version,
           current_user                      AS login,
           pg_encoding_to_char(d.encoding)   AS encoding,
           d.datlocprovider                  AS locale_provider,
           d.datlocale                       AS locale,
           pg_get_userbyid(d.datdba)         AS db_owner
    FROM pg_database d
    WHERE d.datname = current_database()")
  check("owner can connect", TRUE, sprintf("PostgreSQL %s as %s", info$server_version, info$login))
  check("server is PostgreSQL 18", startsWith(info$server_version, "18."), info$server_version)
  check("database is UTF8 with builtin C.UTF-8 locale",
        info$encoding == "UTF8" && info$locale_provider == "b" && identical(info$locale, "C.UTF-8"),
        sprintf("%s, provider %s, %s", info$encoding, info$locale_provider, info$locale))
  check("database is owned by the owner login", info$db_owner == Sys.getenv("NEWS_DB_USER"), info$db_owner)

  schemas <- dbGetQuery(owner, "SELECT nspname FROM pg_namespace")$nspname
  missing_schemas <- setdiff(all_schemas, schemas)
  check("all project schemas exist", length(missing_schemas) == 0,
        if (length(missing_schemas)) paste("missing:", paste(missing_schemas, collapse = ", ")) else
          paste(all_schemas, collapse = ", "))

  plan <- tryCatch(db_migration_plan(owner, create_bookkeeping = FALSE), error = function(e) e)
  if (inherits(plan, "error")) {
    check("migrations are consistent", FALSE, conditionMessage(plan))
  } else {
    has_table <- !is.na(dbGetQuery(owner, "SELECT to_regclass('public.schema_migrations')::text AS t")$t)
    applied <- if (has_table) dbGetQuery(owner, "SELECT count(*) AS n FROM public.schema_migrations")$n else 0
    check("every schema migration is applied", nrow(plan$pending) == 0 && nrow(plan$changed) == 0 &&
            nrow(plan$missing_on_disk) == 0,
          sprintf("%d applied, %d pending", applied, nrow(plan$pending)))
    check("every view file is applied and current", all(plan$views$status == "unchanged"),
          paste(sprintf("%s (%s)", plan$views$filename[plan$views$status != "unchanged"],
                        plan$views$status[plan$views$status != "unchanged"]), collapse = ", "))
  }
  dbDisconnect(owner)
}

# ---- Writer ----------------------------------------------------------------
writer <- connect_or_fail("writer")
if (!is.null(writer)) {
  check("writer can connect", TRUE, dbGetQuery(writer, "SELECT current_user AS u")$u)
  can_create <- dbGetQuery(writer, paste0(
    "SELECT bool_or(has_schema_privilege(s, 'CREATE')) AS c FROM unnest(ARRAY[",
    paste(dbQuoteString(writer, all_schemas), collapse = ", "), "]) AS s WHERE to_regnamespace(s) IS NOT NULL"))$c
  check("writer cannot create tables", isFALSE(can_create))
  check("writer can create temporary tables (batch uploads)",
        dbGetQuery(writer, "SELECT has_database_privilege(current_database(), 'TEMPORARY') AS t")$t)
  no_insert <- privilege_gaps(writer, "INSERT", data_schemas, expect = TRUE)
  no_insert <- no_insert[!grepl("^cleaning[.](active_exclusions|corpus|article_windows)$", no_insert)]
  check("writer can insert into every data table", length(no_insert) == 0, paste(no_insert, collapse = ", "))
  can_delete <- privilege_gaps(writer, "DELETE", all_schemas, expect = FALSE)
  check("writer can delete nothing", length(can_delete) == 0, paste(can_delete, collapse = ", "))
  can_truncate <- privilege_gaps(writer, "TRUNCATE", all_schemas, expect = FALSE)
  check("writer can empty nothing", length(can_truncate) == 0, paste(can_truncate, collapse = ", "))
  dbDisconnect(writer)
}

# ---- Reader ----------------------------------------------------------------
reader <- connect_or_fail("reader")
if (!is.null(reader)) {
  check("reader can connect", TRUE, dbGetQuery(reader, "SELECT current_user AS u")$u)
  can_create <- dbGetQuery(reader, paste0(
    "SELECT bool_or(has_schema_privilege(s, 'CREATE')) AS c FROM unnest(ARRAY[",
    paste(dbQuoteString(reader, all_schemas), collapse = ", "), "]) AS s WHERE to_regnamespace(s) IS NOT NULL"))$c
  check("reader cannot create tables", isFALSE(can_create))
  check("reader cannot create temporary tables",
        isFALSE(dbGetQuery(reader, "SELECT has_database_privilege(current_database(), 'TEMPORARY') AS t")$t))
  no_select <- privilege_gaps(reader, "SELECT", all_schemas, expect = TRUE)
  check("reader can read every table and view", length(no_select) == 0, paste(no_select, collapse = ", "))
  can_write <- unique(c(privilege_gaps(reader, "INSERT", all_schemas, expect = FALSE),
                        privilege_gaps(reader, "UPDATE", all_schemas, expect = FALSE),
                        privilege_gaps(reader, "DELETE", all_schemas, expect = FALSE)))
  check("reader can change nothing", length(can_write) == 0, paste(can_write, collapse = ", "))

  if (!is.na(dbGetQuery(reader, "SELECT to_regclass('dashboard.integrity_checks') AS v")$v)) {
    problems <- dbGetQuery(reader, "
      SELECT check_name, severity, count(*) AS n
      FROM dashboard.integrity_checks GROUP BY 1, 2 ORDER BY 2, 1")
    check("dashboard.integrity_checks is empty", nrow(problems) == 0,
          paste(sprintf("%s (%s): %s", problems$check_name, problems$severity, problems$n), collapse = "; "))
  }
  dbDisconnect(reader)
}

if (length(failures) > 0) {
  cat(sprintf("\n%d check(s) failed.\n", length(failures)))
  quit(status = 1)
}
cat("\nAll checks passed.\n")
