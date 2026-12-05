# ==============================================================================
# tools/db_migrate.R: bring a database up to date with database/schema/
# ==============================================================================
#
# Purpose:   Command-line entry for db_migrate() in core/db_migrate.R: applies
#            pending numbered schema files in order (each in its own
#            transaction) and re-applies the view files when needed.
# Inputs:    --db main|test   which database (default: main)
#            --dry-run        only list what would be applied
#            Connection settings from the project .Renviron (owner login).
# Outputs:   A short report; exit status 1 if anything fails (nothing is half
#            applied: a failing file is rolled back completely).
# Run:       Rscript tools/db_migrate.R --db test
#            Rscript tools/db_migrate.R --db main --dry-run
#            (from the project root, without --vanilla, so renv is active)
# ==============================================================================

args <- commandArgs(trailingOnly = TRUE)

parse_db_arg <- function(args) {
  hit <- grep("^--db(=|$)", args)
  if (length(hit) == 0) return("main")
  value <- if (grepl("^--db=", args[hit[1]])) sub("^--db=", "", args[hit[1]]) else args[hit[1] + 1]
  if (is.na(value) || !value %in% c("main", "test")) stop("--db must be main or test")
  value
}

unknown <- setdiff(args[grepl("^--", args)], c("--db", "--dry-run", grep("^--db=", args, value = TRUE)))
if (length(unknown) > 0) stop("Unknown option(s): ", paste(unknown, collapse = ", "))

target  <- parse_db_arg(args)
dry_run <- "--dry-run" %in% args

source(here::here("core", "db.R"))
source(here::here("core", "db_migrate.R"))

run_migrations <- function(target, dry_run) {
  con <- db_connect("owner", target)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  db_migrate(con, dry_run = dry_run)
  0L
}

status <- tryCatch(run_migrations(target, dry_run), error = function(e) {
  message("Migration failed: ", conditionMessage(e))
  1L
})

quit(save = "no", status = status)
