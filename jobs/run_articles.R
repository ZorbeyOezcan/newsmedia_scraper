# ==============================================================================
# jobs/run_articles.R: scrape the articles of a date window (TODO ART-4)
# ==============================================================================
#
# Purpose:   Entry point of an articles run (pipeline/2_articles/run.R): VPN
#            gate, eligible links of the window, a proportional round-robin
#            chunk, requests with the old session and aggressiveness logic,
#            every result into the buffer and the database, every page stored.
#            What the dashboard's "articles" button starts; also for the
#            terminal and a schedule. For overnight runs keep the Mac awake:
#              caffeinate -i Rscript jobs/run_articles.R ...
# Inputs:    --from YYYY-MM-DD --to YYYY-MM-DD   the window (required)
#            --outlets a.de,b.de   (default: every active outlet)
#            --size N  (default config/settings.yaml)   --aggressiveness 1-5
#            --sleep S or --sleep MIN,MAX   --include-parse-failures
#            --dry-run (show the chunk only, no requests)   --db main|test
# Outputs:   one run in ops.runs; exit status 0 if done, 1 otherwise.
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default

main <- function() {
  from <- arg_value("--from"); to <- arg_value("--to")
  if (is.null(from) || is.null(to)) stop("--from and --to are required (YYYY-MM-DD)")
  sleep <- arg_value("--sleep")
  sleep <- if (is.null(sleep)) NULL else as.numeric(strsplit(sleep, ",")[[1]])
  outlets <- arg_value("--outlets")
  con <- db_connect("writer", arg_value("--db", "main"))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  res <- articles_run(con, as.Date(from), as.Date(to),
                      outlets = if (is.null(outlets)) NULL else strsplit(outlets, ",")[[1]],
                      size = if (is.null(arg_value("--size"))) NULL else as.integer(arg_value("--size")),
                      level = arg_value("--aggressiveness"), sleep = sleep,
                      include_parse_failures = "--include-parse-failures" %in% args,
                      dry_run = "--dry-run" %in% args, started_by = Sys.getenv("NEWS_STARTED_BY", "terminal"))
  if ("--dry-run" %in% args) {
    cat(sprintf("Eligible links: %d; the chunk would take %d:\n", res$eligible, res$chunk))
    print(res$plan, row.names = FALSE)
    return(0L)
  }
  cat(sprintf("Run %s: %s. Requests: %s (article %s, error %s, parse failure %s, retry %s); skipped: %s.\n",
              res$run_id, res$status, res$summary$requests %||% 0, res$summary$by_route[["article"]] %||% 0,
              res$summary$by_route[["error"]] %||% 0, res$summary$by_route[["parse_failure"]] %||% 0,
              res$summary$by_route[["retry"]] %||% 0, res$summary$skipped %||% 0))
  if (!is.null(res$run_id)) {
    run_report_print(con, res$run_id)
    bk <- tryCatch(backup_after_run(con, res$run_id, arg_value("--db", "main"), config_read_settings()),
                   error = function(e) list(started = FALSE, reason = paste("could not start:", conditionMessage(e))))
    cat(if (isTRUE(bk$started)) sprintf("Backup started in the background (log: %s).\n", bk$log)
        else sprintf("No backup: %s.\n", bk$reason))
  }
  if (res$status == "done") 0L else 1L
}

status <- tryCatch(main(), error = function(e) { message("Articles run failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
