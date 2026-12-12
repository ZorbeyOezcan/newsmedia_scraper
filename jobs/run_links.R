# ==============================================================================
# jobs/run_links.R: collect the article links of a date window from the sitemaps (TODO LINKS-2)
# ==============================================================================
#
# Purpose:   Entry point of a links run (pipeline/1_links/run.R): VPN gate,
#            crawl of every active top-level sitemap with the old Phase 2
#            rules, Wayback backfill, second crawl; every link found goes to
#            links.links (the window is applied later by links.population()).
#            What the dashboard's "links" button starts; also for the terminal
#            and a schedule. For overnight runs keep the Mac awake:
#              caffeinate -i Rscript jobs/run_links.R ...
#            Retry pass (old 03): switch the VPN server, then
#              Rscript jobs/run_links.R --from ... --to ... --retry-of <run id>
#            Wayback pass (LINKS-18): the Wayback lookups a finished run left
#            open (e.g. archive.org answered 429), then a crawl of what they add:
#              Rscript jobs/run_links.R --wayback-of <run id>
#            Recovery (LINKS-19): also the archived versions of the urlsets inside
#            the window, for outlets that took articles out of their sitemaps:
#              Rscript jobs/run_links.R --wayback-of <run id> --all-files --outlets a.de
# Inputs:    --from YYYY-MM-DD --to YYYY-MM-DD   the window (required, except for
#                                  a Wayback pass, which takes its run's window)
#            --outlets a.de,b.de   (default: every active outlet that collects links)
#            --sitemaps URL,URL    only these top-level sitemaps
#            --retry-of RUN_ID     retry the block-type failures of that run (and its Wayback passes)
#            --wayback-of RUN_ID   a Wayback pass for that run (LINKS-18)
#            --all-files           with --wayback-of: every urlset of the window (recovery, LINKS-19)
#            --no-wayback          skip the Wayback steps
#            --dry-run             show what would be crawled, no requests
#            --db main|test
# Outputs:   one run in ops.runs and its completeness verdict per newspaper
#            (links.completeness_checks, printed at the end; LINKS-8);
#            exit status 0 if done, 1 otherwise.
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default

main <- function() {
  from <- arg_value("--from"); to <- arg_value("--to")
  wayback_of <- arg_value("--wayback-of")
  if (is.null(wayback_of) && (is.null(from) || is.null(to))) stop("--from and --to are required (YYYY-MM-DD)")
  outlets <- arg_value("--outlets")
  retry_of <- arg_value("--retry-of")
  sitemaps <- arg_value("--sitemaps")
  con <- db_connect("writer", arg_value("--db", "main"))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  res <- links_run(con, if (is.null(from)) NULL else as.Date(from), if (is.null(to)) NULL else as.Date(to),
                   outlets = if (is.null(outlets)) NULL else strsplit(outlets, ",")[[1]],
                   sitemaps = if (is.null(sitemaps)) NULL else strsplit(sitemaps, ",")[[1]],
                   retry_of = if (is.null(retry_of)) NULL else as.numeric(retry_of),
                   wayback_of = if (is.null(wayback_of)) NULL else as.numeric(wayback_of),
                   all_files = "--all-files" %in% args,
                   wayback = !"--no-wayback" %in% args, dry_run = "--dry-run" %in% args,
                   started_by = Sys.getenv("NEWS_STARTED_BY", "terminal"))
  if ("--dry-run" %in% args) {
    cat(sprintf("%s pass: %d top-level sitemaps, %d to crawl%s.\n", res$pass, res$sitemaps, res$crawled,
                if (is.null(res$lookups)) "" else sprintf(", %d open Wayback lookups", res$lookups)))
    if (nrow(res$excluded)) { cat("Excluded at input:\n"); print(res$excluded, row.names = FALSE) }
    print(res$per_outlet, row.names = FALSE)
    return(0L)
  }
  sm <- res$summary
  cat(sprintf("Run %s: %s. Requests: %s; crawls: %s; links seen: %s (new: %s).\n", res$run_id, res$status, sm$requests,
              paste(sprintf("%s %s", names(sm$crawls), unlist(sm$crawls)), collapse = ", "),
              sm$links$links_seen %||% NA, sm$links$new_links %||% NA))
  if (!is.null(res$run_id)) {
    run_report_print(con, res$run_id)
    links_completeness_print(con, sm$completeness$run_id %||% res$run_id)   # LINKS-8: what counts as collected
    bk <-tryCatch(backup_after_run(con, res$run_id, arg_value("--db", "main"), config_read_settings()),
                   error = function(e) list(started = FALSE, reason = paste("could not start:", conditionMessage(e))))
    cat(if (isTRUE(bk$started)) sprintf("Backup started in the background (log: %s).\n", bk$log)
        else sprintf("No backup: %s.\n", bk$reason))
  }
  if (res$status == "done") 0L else 1L
}

status <- tryCatch(main(), error = function(e) { message("Links run failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
