# ==============================================================================
# jobs/run_articles.R: scrape the articles of a date window (TODO ART-4, ART-11)
# ==============================================================================
#
# Purpose:   Entry point of an articles run (pipeline/2_articles/run.R): VPN
#            gate, eligible links of the window, a chunk split over the outlets
#            and interleaved round-robin, requests with the old session and
#            aggressiveness logic, every result into the buffer and the
#            database, every page stored. What the dashboard's "articles"
#            button starts; also for the terminal and a schedule. For overnight
#            runs keep the Mac awake (plugged in, lid open):
#              caffeinate -i Rscript jobs/run_articles.R ...
# Inputs:    --from YYYY-MM-DD --to YYYY-MM-DD   the window (required)
#            --outlets a.de,b.de   (default: every active outlet)
#            --size N  (default config/settings.yaml)   --aggressiveness 1-5
#            --sleep S or --sleep MIN,MAX
#            The shape of the run (ART-11; defaults in config/settings.yaml articles.chunk):
#            --spread proportional|equal|custom   how the size is split over the outlets:
#                proportional to their open links (thesis), the same for each, or:
#            --per-outlet a.de=500,b.de=200   a number per domain (implies --spread custom;
#                without --outlets these domains are the run's outlets; --size is not used)
#            --order random|oldest|newest   which open links of a domain first
#                (by the date the sitemaps gave them; undated links last)
#            --statuses pending,retry,parse_failure   which open links (default pending,retry)
#            --include-parse-failures (= add parse_failure to the statuses)
#            --dry-run (show the plan per domain only, no requests)   --db main|test
# Outputs:   one run in ops.runs; exit status 0 if done, 1 otherwise.
# Example:   Rscript jobs/run_articles.R --from 2025-03-01 --to 2025-03-31 --size 25000 --spread equal --dry-run
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default
arg_list <- function(name) { v <- arg_value(name); if (is.null(v)) NULL else strsplit(v, ",")[[1]] }

main <- function() {
  from <- arg_value("--from"); to <- arg_value("--to")
  if (is.null(from) || is.null(to)) stop("--from and --to are required (YYYY-MM-DD)")
  sleep <- arg_value("--sleep")
  sleep <- if (is.null(sleep)) NULL else as.numeric(strsplit(sleep, ",")[[1]])
  per_outlet <- arg_value("--per-outlet")
  con <- db_connect("writer", arg_value("--db", "main"))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  res <- articles_run(con, as.Date(from), as.Date(to), outlets = arg_list("--outlets"),
                      size = if (is.null(arg_value("--size"))) NULL else as.integer(arg_value("--size")),
                      level = arg_value("--aggressiveness"), sleep = sleep,
                      include_parse_failures = "--include-parse-failures" %in% args,
                      spread = arg_value("--spread"), per_outlet = if (is.null(per_outlet)) NULL else quota_parse(per_outlet),
                      link_order = arg_value("--order"), statuses = arg_list("--statuses"),
                      dry_run = "--dry-run" %in% args, started_by = Sys.getenv("NEWS_STARTED_BY", "terminal"))
  if ("--dry-run" %in% args) {
    sh <- res$shape
    cat(sprintf("Open links: %d (%s); the run would take %d, spread %s, %s links of a domain first.\n",
                res$eligible, paste(sh$statuses, collapse = ", "), res$chunk, sh$spread,
                switch(sh$link_order, random = "random", oldest = "the oldest", newest = "the newest")))
    if ("retry" %in% sh$statuses) cat(sprintf("Retry links waiting in the back-off: %d.\n", res$waiting_backoff %||% 0L))
    if (nrow(res$plan)) print(res$plan, row.names = FALSE)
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
