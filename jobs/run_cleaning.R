# ==============================================================================
# jobs/run_cleaning.R: label non-article links and duplicate texts (TODO CLEAN-2)
# ==============================================================================
#
# Purpose:   Entry point of a cleaning run (pipeline/3_cleaning/run.R): applies
#            config/rules/exclusions.yaml to every link as labels (nothing is
#            deleted) and labels duplicate article texts. Local work only, no
#            requests, no VPN needed. What the dashboard's cleaning button starts.
# Inputs:    --dry-run   report what would be labelled, write nothing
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
  res <- clean_run(con, dry_run = "--dry-run" %in% args, started_by = Sys.getenv("NEWS_STARTED_BY", "terminal"))
  rep <- if ("--dry-run" %in% args) res else res$summary
  cat(sprintf("Rule hits: %d; new labels: %d (%s); links newly excluded: %d.\n", rep$rule_hits, rep$new_labels,
              paste(sprintf("%s %s", names(rep$new_labels_by_kind), unlist(rep$new_labels_by_kind)), collapse = ", "),
              rep$links_newly_excluded))
  by_outlet <- res$newly_excluded_by_outlet
  if (length(by_outlet)) { cat("Newly excluded per outlet:\n"); print(utils::head(by_outlet, 20)) }
  cat(sprintf("Labels the rules no longer give (lifted): %d; links back in the queue and corpus: %d.\n",
              rep$labels_lifted %||% 0L, rep$links_restored %||% 0L))
  if (length(res$restored_by_outlet)) { cat("Restored per outlet:\n"); print(utils::head(res$restored_by_outlet, 20)) }
  if ("--dry-run" %in% args) return(0L)
  cat(sprintf("Run %s: %s. Duplicate-text labels written: %s.\n", res$run_id, res$status, res$summary$duplicate_labels_written %||% NA))
  if (res$status == "done") 0L else 1L
}

status <- tryCatch(main(), error = function(e) { message("Cleaning run failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
