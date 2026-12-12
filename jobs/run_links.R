# ==============================================================================
# jobs/run_links.R: collect the article links of a date window from the sitemaps (TODO LINKS-2)
# ==============================================================================
#
# Purpose:   Entry point of a links run (pipeline/1_links/run.R): VPN gate,
#            crawl of every active top-level sitemap with the old Phase 2
#            rules; every link found goes to links.links (the window is applied
#            later by links.population()). Since WB-2 (Zorbey 2026-12-12) a
#            sitemap run reads only the live sitemaps (links.wayback.in_sitemap_runs:
#            false); --with-wayback adds the old Wayback backfill, re-check and
#            second crawl (the thesis way). The Wayback check is its own run:
#              Rscript jobs/run_links.R --wayback --from ... --to ... [--outlets a.de]
#            (one Wayback pass per finished sitemap run covering the window, for the
#            chosen outlets with open lookups; dry run first; WB-3).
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
#            --wayback             a Wayback run for the window --from/--to and the outlets (WB-3)
#            --all-files           with --wayback-of or --wayback: every urlset of the window (recovery, LINKS-19)
#            --with-wayback        a sitemap run with its own Wayback steps (the thesis way)
#            --no-wayback          without them (the default since WB-2; still accepted)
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

#' Print what a finished run did (report per outlet, completeness verdicts of its main run)
job_print_run <- function(con, res) {
  sm <- res$summary
  cat(sprintf("Run %s: %s. Requests: %s; crawls: %s; links seen: %s (new: %s).\n", res$run_id, res$status, sm$requests,
              paste(sprintf("%s %s", names(sm$crawls), unlist(sm$crawls)), collapse = ", "),
              sm$links$links_seen %||% NA, sm$links$new_links %||% NA))
  if (is.null(res$run_id)) return(invisible())
  run_report_print(con, res$run_id)
  links_completeness_print(con, sm$completeness$run_id %||% res$run_id)   # LINKS-8: what counts as collected
}

#' Start a backup after runs that sent requests (backup_after_run decides)
job_print_backup <- function(con, run_id) {
  bk <- tryCatch(backup_after_run(con, run_id, arg_value("--db", "main"), config_read_settings()),
                 error = function(e) list(started = FALSE, reason = paste("could not start:", conditionMessage(e))))
  cat(if (isTRUE(bk$started)) sprintf("Backup started in the background (log: %s).\n", bk$log)
      else sprintf("No backup: %s.\n", bk$reason))
}

#' A Wayback run for a window (WB-3): the plan per outlet, then one Wayback pass per base run
job_wayback_window <- function(con, from, to, outlets) {
  dry <- "--dry-run" %in% args
  res <- links_wayback_window(con, as.Date(from), as.Date(to), outlets = outlets, all_files = "--all-files" %in% args,
                              dry_run = dry, started_by = Sys.getenv("NEWS_STARTED_BY", "terminal"))
  p <- res$plan
  cat(sprintf("Wayback %s for %s to %s: %d outlet(s) with open lookups, about %s requests (%s h at the pacing).\n",
              if ("--all-files" %in% args) "recovery" else "run", from, to, sum(p$open > 0, na.rm = TRUE),
              format(sum(p$requests, na.rm = TRUE), big.mark = ","), sum(p$hours, na.rm = TRUE)))
  print(p[, c("domain", "run_id", "open", "open_backfill", "open_recheck", "open_recovery", "due", "verdict", "requests", "hours")],
        row.names = FALSE)
  if (any(is.na(p$run_id))) cat("No finished sitemap run covers the window for:", paste(p$domain[is.na(p$run_id)], collapse = ", "), "\n")
  if (nrow(res$busy)) cat(sprintf("Note: run %s (%s) reads from the Wayback Machine now; a real run waits for it to end.\n",
                                  res$busy$run_id[1], res$busy$label[1]))
  if (dry) return(0L)
  if (!length(res$passes)) { cat("Nothing to do: no open Wayback lookups.\n"); return(0L) }
  for (r in res$passes) job_print_run(con, r)
  job_print_backup(con, res$passes[[length(res$passes)]]$run_id)
  if (all(vapply(res$passes, function(r) identical(r$status, "done"), TRUE))) 0L else 1L
}

main <- function() {
  from <- arg_value("--from"); to <- arg_value("--to")
  wayback_of <- arg_value("--wayback-of")
  if (is.null(wayback_of) && (is.null(from) || is.null(to))) stop("--from and --to are required (YYYY-MM-DD)")
  outlets <- arg_value("--outlets")
  retry_of <- arg_value("--retry-of")
  sitemaps <- arg_value("--sitemaps")
  con <- db_connect("writer", arg_value("--db", "main"))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  outlets <- if (is.null(outlets)) NULL else strsplit(outlets, ",")[[1]]
  if ("--wayback" %in% args) {
    if (!is.null(wayback_of) || !is.null(retry_of)) stop("--wayback is a run of its own: not with --wayback-of or --retry-of")
    return(job_wayback_window(con, from, to, outlets))
  }
  wayback <- if ("--with-wayback" %in% args) TRUE else if ("--no-wayback" %in% args) FALSE else NULL   # NULL: the setting (WB-2)
  res <- links_run(con, if (is.null(from)) NULL else as.Date(from), if (is.null(to)) NULL else as.Date(to),
                   outlets = outlets,
                   sitemaps = if (is.null(sitemaps)) NULL else strsplit(sitemaps, ",")[[1]],
                   retry_of = if (is.null(retry_of)) NULL else as.numeric(retry_of),
                   wayback_of = if (is.null(wayback_of)) NULL else as.numeric(wayback_of),
                   all_files = "--all-files" %in% args,
                   wayback = wayback, dry_run = "--dry-run" %in% args,
                   started_by = Sys.getenv("NEWS_STARTED_BY", "terminal"))
  if ("--dry-run" %in% args) {
    cat(sprintf("%s pass: %d top-level sitemaps, %d to crawl%s.\n", res$pass, res$sitemaps, res$crawled,
                if (is.null(res$lookups)) "" else sprintf(", %d open Wayback lookups", res$lookups)))
    if (nrow(res$excluded)) { cat("Excluded at input:\n"); print(res$excluded, row.names = FALSE) }
    print(res$per_outlet, row.names = FALSE)
    return(0L)
  }
  job_print_run(con, res)
  if (!is.null(res$run_id)) job_print_backup(con, res$run_id)
  if (res$status == "done") 0L else 1L
}

status <- tryCatch(main(), error = function(e) { message("Links run failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
