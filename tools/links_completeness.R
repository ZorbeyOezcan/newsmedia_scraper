# ==============================================================================
# tools/links_completeness.R: check a links run again, or accept a newspaper by hand (LINKS-8)
# ==============================================================================
#
# Purpose:   Every links run judges its newspapers when it ends
#            (pipeline/1_links/completeness.R). This tool
#            - checks a run again (e.g. a run from before the check existed, or
#              after the thresholds in config/settings.yaml changed) and prints
#              the verdicts;
#            - shows the newest verdicts without checking again (--show);
#            - records Zorbey's decision that a newspaper is complete after all
#              (--accept, with --note saying why), e.g. a holiday without
#              articles. The reasons stay visible; the newspaper then counts as
#              collected for that run's window.
# Inputs:    --run RUN_ID (a main links run)  [--show]  [--accept domain --note "why"]  [--db main|test]
# Outputs:   rows in links.completeness_checks; the verdicts on the terminal.
# Side effects: database inserts (never changes or deletes a check).
# Usage:     Rscript tools/links_completeness.R --run 157
#            Rscript tools/links_completeness.R --run 157 --accept wz.de --note "Christmas, checked by hand"
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default

main <- function() {
  run_id <- suppressWarnings(as.numeric(arg_value("--run")))
  if (length(run_id) != 1 || is.na(run_id)) stop("--run RUN_ID is required (a main links run)")
  con <- db_connect("writer", arg_value("--db", "main"))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  run <- DBI::dbGetQuery(con, "SELECT kind, parameters->>'pass' AS pass, parent_run_id FROM ops.runs WHERE run_id = $1::bigint",
                         params = list(run_id))
  if (!nrow(run) || run$kind != "links") stop(sprintf("Run %s is not a links run.", run_id))
  if (run$pass %in% c("retry", "wayback")) {
    stop(sprintf("Run %s is a %s pass: check its main run %s instead.", run_id, run$pass, run$parent_run_id))
  }
  accept <- arg_value("--accept")
  if (!is.null(accept)) {
    id <- links_completeness_accept(con, run_id, accept, arg_value("--note"))
    cat(sprintf("Accepted %s for run %s (check %s).\n", accept, run_id, id))
  } else if (!"--show" %in% args) {
    n <- nrow(links_completeness_check(con, run_id, config_read_settings()))
    cat(sprintf("Checked %d newspaper(s) of run %s.\n", n, run_id))
  }
  links_completeness_print(con, run_id)
  0L
}

status <- tryCatch(main(), error = function(e) { message("Completeness tool failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
