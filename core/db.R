# ==============================================================================
# core/db.R: the one way to connect to the project database
# ==============================================================================
#
# Purpose:   Opens PostgreSQL connections for the three project logins and
#            runs code inside a transaction. Every stage, job, tool and test
#            gets its connection here and never opens its own
#            (database/database_settings.md, section 8).
# Inputs:    Connection settings from the project `.Renviron` only:
#            NEWS_DB_HOST, NEWS_DB_PORT, NEWS_DB_NAME, NEWS_DB_TEST_NAME,
#            NEWS_DB_RESTORE_NAME (scratch database of the restore check) and the
#            user/password pairs NEWS_DB_USER/_PASSWORD (owner),
#            NEWS_DB_WRITER_USER/_PASSWORD (writer),
#            NEWS_DB_READER_USER/_PASSWORD (reader). Values are never printed.
# Outputs:   DBI connections (RPostgres). bigint columns arrive as R numeric.
# Side effects: none when sourced. db_connect() reads `.Renviron` if the
#            variables are not yet in the environment.
# Roles:     owner  = migrations and deliberate tools in tools/;
#            writer = jobs (insert and update, never delete);
#            reader = dashboard (read only).
# ==============================================================================

#' Read the project `.Renviron` if the database variables are missing
#'
#' `Rscript --vanilla` and some IDE sessions skip `.Renviron`; this makes the
#' connection work either way. Returns TRUE invisibly; stops if the file is
#' missing.
db_load_renviron <- function(root = here::here()) {
  if (nzchar(Sys.getenv("NEWS_DB_HOST"))) return(invisible(TRUE))
  renviron <- file.path(root, ".Renviron")
  if (!file.exists(renviron)) stop("No .Renviron in the project root: ", renviron)
  readRenviron(renviron)
  invisible(TRUE)
}

#' Environment variable names for a role
db_role_vars <- function(role = c("writer", "owner", "reader")) {
  role <- match.arg(role)
  switch(
    role,
    owner  = c(user = "NEWS_DB_USER",        password = "NEWS_DB_PASSWORD"),
    writer = c(user = "NEWS_DB_WRITER_USER", password = "NEWS_DB_WRITER_PASSWORD"),
    reader = c(user = "NEWS_DB_READER_USER", password = "NEWS_DB_READER_PASSWORD")
  )
}

#' Open a connection to the main, the test or the restore-check database
#'
#' @param role "writer" (jobs, default), "owner" (migrations, tools) or
#'   "reader" (dashboard).
#' @param db "main" (the real data), "test" (disposable, for tests only) or
#'   "restore" (scratch database of the backup restore check, DB-5; owner only).
#' @return A DBI connection. Close it with DBI::dbDisconnect().
db_connect <- function(role = c("writer", "owner", "reader"),
                       db = c("main", "test", "restore")) {
  role <- match.arg(role)
  db   <- match.arg(db)
  db_load_renviron()

  role_vars <- db_role_vars(role)
  db_var    <- c(main = "NEWS_DB_NAME", test = "NEWS_DB_TEST_NAME", restore = "NEWS_DB_RESTORE_NAME")[[db]]
  required  <- c("NEWS_DB_HOST", "NEWS_DB_PORT", db_var, unname(role_vars))
  missing   <- required[!nzchar(Sys.getenv(required))]
  if (length(missing) > 0) {
    stop("Missing in .Renviron: ", paste(missing, collapse = ", "))
  }

  DBI::dbConnect(
    RPostgres::Postgres(),
    host     = Sys.getenv("NEWS_DB_HOST"),
    port     = as.integer(Sys.getenv("NEWS_DB_PORT")),
    dbname   = Sys.getenv(db_var),
    user     = Sys.getenv(role_vars[["user"]]),
    password = Sys.getenv(role_vars[["password"]]),
    bigint   = "numeric",
    timezone = "UTC"
  )
}

#' Run code in one transaction: all of it is saved, or none of it
#'
#' A thin wrapper around DBI::dbWithTransaction(), so every caller uses the
#' same pattern. Errors roll back and are re-raised (fail loudly).
#'
#' @param con A connection from db_connect().
#' @param code Code to run; its value is returned.
db_transaction <- function(con, code) {
  DBI::dbWithTransaction(con, code)
}

#' Run code with a recorded override of a database guard
#'
#' The guards in database/schema/007_guards.sql refuse to delete protected
#' rows, to lower a link's status and to change stored content. A deliberate
#' tool (never a normal job) can pass them for one transaction by giving a
#' reason; every override is written to ops.overrides automatically.
#'
#' @param con A connection, normally from db_connect("owner").
#' @param reason Why the guard is overridden (stored with each affected row).
#' @param code Code to run inside the transaction.
db_with_override <- function(con, reason, code) {
  if (!is.character(reason) || length(reason) != 1 || !nzchar(trimws(reason))) {
    stop("db_with_override() needs a non-empty reason")
  }
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(
      con, "SELECT set_config('newsmedia.override_reason', $1, true)",
      params = list(reason)
    )
    code
  })
}
