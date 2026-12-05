# ==============================================================================
# tools/db_check.R: check that the project database is reachable and set up
# ==============================================================================
#
# Purpose:   Connects with both project logins (owner and read-only reader)
#            and checks the server version, the database settings and the
#            reader's permissions. Read-only: creates and changes nothing.
# Inputs:    Connection settings from `.Renviron` in the project root
#            (NEWS_DB_HOST, NEWS_DB_PORT, NEWS_DB_NAME, NEWS_DB_USER,
#            NEWS_DB_PASSWORD, NEWS_DB_READER_USER, NEWS_DB_READER_PASSWORD).
#            Passwords are never printed.
# Outputs:   A short report on the console. Exit status 1 if a check fails.
# Run:       Rscript tools/db_check.R   (from the project root, without
#            --vanilla: --vanilla skips `.Rprofile`, so renv is not activated
#            and RPostgres, which lives in the renv library, is not found)
#
# ==============================================================================

suppressPackageStartupMessages({
  library(DBI)
  library(RPostgres)
})

# `Rscript --vanilla` skips `.Renviron`, so read it explicitly when needed.
if (!nzchar(Sys.getenv("NEWS_DB_HOST"))) {
  renviron <- file.path(here::here(), ".Renviron")
  if (!file.exists(renviron)) stop("No .Renviron in the project root: ", renviron)
  readRenviron(renviron)
}

required_vars <- c(
  "NEWS_DB_HOST", "NEWS_DB_PORT", "NEWS_DB_NAME",
  "NEWS_DB_USER", "NEWS_DB_PASSWORD",
  "NEWS_DB_READER_USER", "NEWS_DB_READER_PASSWORD"
)
missing_vars <- required_vars[!nzchar(Sys.getenv(required_vars))]
if (length(missing_vars) > 0) {
  stop("Missing in .Renviron: ", paste(missing_vars, collapse = ", "))
}

failures <- character()

check <- function(label, ok, detail = "") {
  cat(sprintf("  [%s] %s%s\n", if (ok) "ok" else "FAIL", label,
              if (nzchar(detail)) paste0(": ", detail) else ""))
  if (!ok) failures <<- c(failures, label)
}

connect_as <- function(user_var, password_var) {
  dbConnect(
    Postgres(),
    host     = Sys.getenv("NEWS_DB_HOST"),
    port     = as.integer(Sys.getenv("NEWS_DB_PORT")),
    dbname   = Sys.getenv("NEWS_DB_NAME"),
    user     = Sys.getenv(user_var),
    password = Sys.getenv(password_var)
  )
}

cat(sprintf("Database %s on %s:%s\n",
            Sys.getenv("NEWS_DB_NAME"), Sys.getenv("NEWS_DB_HOST"),
            Sys.getenv("NEWS_DB_PORT")))

# ---- Owner -----------------------------------------------------------------
owner <- tryCatch(connect_as("NEWS_DB_USER", "NEWS_DB_PASSWORD"),
                  error = function(e) e)
if (inherits(owner, "error")) {
  check("owner can connect", FALSE, conditionMessage(owner))
} else {
  info <- dbGetQuery(owner, "
    SELECT current_setting('server_version') AS server_version,
           current_user                      AS login,
           pg_encoding_to_char(d.encoding)   AS encoding,
           d.datlocprovider                  AS locale_provider,
           d.datlocale                       AS locale,
           pg_get_userbyid(d.datdba)         AS db_owner
    FROM pg_database d
    WHERE d.datname = current_database()")
  check("owner can connect", TRUE,
        sprintf("PostgreSQL %s as %s", info$server_version, info$login))
  check("server is PostgreSQL 18", startsWith(info$server_version, "18."),
        info$server_version)
  check("database is UTF8 with builtin C.UTF-8 locale",
        info$encoding == "UTF8" && info$locale_provider == "b" &&
          identical(info$locale, "C.UTF-8"),
        sprintf("%s, provider %s, %s", info$encoding, info$locale_provider,
                info$locale))
  check("database is owned by the owner login",
        info$db_owner == Sys.getenv("NEWS_DB_USER"), info$db_owner)
  dbDisconnect(owner)
}

# ---- Reader ----------------------------------------------------------------
reader <- tryCatch(connect_as("NEWS_DB_READER_USER", "NEWS_DB_READER_PASSWORD"),
                   error = function(e) e)
if (inherits(reader, "error")) {
  check("reader can connect", FALSE, conditionMessage(reader))
} else {
  perms <- dbGetQuery(reader, "
    SELECT current_user                                              AS login,
           has_schema_privilege('public', 'USAGE')                   AS can_use,
           has_schema_privilege('public', 'CREATE')                  AS can_create,
           has_database_privilege(current_database(), 'TEMPORARY')   AS can_temp")
  check("reader can connect", TRUE, perms$login)
  check("reader can use the schema", isTRUE(perms$can_use))
  check("reader cannot create tables", isFALSE(perms$can_create))
  check("reader cannot create temporary tables", isFALSE(perms$can_temp))
  dbDisconnect(reader)
}

if (length(failures) > 0) {
  cat(sprintf("\n%d check(s) failed.\n", length(failures)))
  quit(status = 1)
}
cat("\nAll checks passed.\n")
