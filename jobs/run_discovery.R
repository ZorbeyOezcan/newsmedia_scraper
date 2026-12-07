# ==============================================================================
# jobs/run_discovery.R: find the outlets' top-level sitemaps (old Phase 1; TODO LINKS-3)
# ==============================================================================
#
# Purpose:   Entry point of a discovery run (pipeline/1_links/discovery.R): robots.txt,
#            declared sitemaps, typical paths, downloads and the six exclusion filters,
#            every decision stored in links.sitemap_discovery. Rarely needed (when
#            outlets are added or sitemaps change). It never edits config/: it writes
#            a proposal (data/logs/discovery/run_<id>_proposal.yaml) and prints it;
#            Zorbey edits config/sitemaps.yaml by hand.
#            Sends requests to news sites: refuses to start without a confirmed VPN.
# Inputs:    --outlets a.de,b.de   (default: every registry outlet in the old scope, L-01)
#            --dry-run             show the outlets in scope, send nothing
#            --db main|test
# Outputs:   one run in ops.runs; exit status 0 if done, 1 otherwise.
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default

main <- function() {
  con <- db_connect("writer", arg_value("--db", "main"))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  outlets <- if (is.null(arg_value("--outlets"))) NULL else strsplit(arg_value("--outlets"), ",", fixed = TRUE)[[1]]
  res <- links_discovery_run(con, outlets = outlets, dry_run = "--dry-run" %in% args,
                             started_by = Sys.getenv("NEWS_STARTED_BY", "terminal"))
  if ("--dry-run" %in% args) {
    cat(sprintf("%d outlet(s) in scope, at most %d requests each:\n", nrow(res$targets), res$max_requests_per_outlet))
    cat(strwrap(paste(res$targets$domain, collapse = ", "), 100), sep = "\n")
    return(0L)
  }
  if (!is.null(res$results)) {
    cat("\nDecisions:\n"); print(table(res$results$decision))
    p <- res$proposals
    cat(sprintf("\nProposals for config/sitemaps.yaml (nothing was changed): %d new, %d active ones to review, %d excluded ones accepted again.\n",
                nrow(p$add), nrow(p$review_active), nrow(p$review_excluded)))
    if (nrow(p$add)) { cat("\nNew:\n"); print(utils::head(p$add, 30), row.names = FALSE) }
    if (nrow(p$review_active)) { cat("\nActive, not accepted today:\n"); print(utils::head(p$review_active, 30), row.names = FALSE) }
    cat("\nFull proposal:", res$proposal_file, "\n")
  }
  cat(sprintf("Run %s: %s.\n", res$run_id, res$status))
  if (res$status == "done") 0L else 1L
}

status <- tryCatch(main(), error = function(e) { message("Discovery run failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
