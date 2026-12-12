# ==============================================================================
# tools/verify_cleaning_translation.R: do the exported rules reproduce the thesis exclusions?
# ==============================================================================
#
# Purpose:   Read-only check for CLEAN-2 on a database that holds the thesis
#            import (DB-4): applies config/rules/exclusions.yaml to every link
#            (core/exclusions.R, nothing written) and compares the
#            links it hits with the links the thesis excluded (legacy labels
#            from discarded.rds, 62,632 rows). Reports both differences per
#            outlet: thesis exclusions the current rules no longer hit, and
#            thesis links the current rules would newly exclude.
# Inputs:    --db test|main (default test)
# Run:       Rscript tools/once/verify_cleaning_translation.R --db test
# Status:    ONE-TIME TOOL (ran 2026-12-06, CLEAN-2; moved to tools/once/ on 2026-12-12).
#            Since CLEAN-3 (Q-35, 2026-12-11) it reports the rule fixes by design; the
#            cleaning job's dry run (jobs/run_cleaning.R --dry-run) is the everyday check.
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

verify_cleaning <- function(db) {
  con <- db_connect("reader", db)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  plan_links <- DBI::dbGetQuery(con, "SELECT l.link_id, l.url, o.domain, l.legacy_input_id IS NOT NULL AS in_input
                                      FROM links.links l JOIN config.outlets o USING (outlet_id)")
  gone410 <- DBI::dbGetQuery(con, "SELECT DISTINCT link_id FROM ops.requests WHERE outcome = 'http_error_410' AND link_id IS NOT NULL")$link_id
  hits <- exclusion_rule_hits(plan_links[, c("link_id", "url", "domain")], exclusion_load_rules(), gone410)
  legacy <- DBI::dbGetQuery(con, "SELECT link_id, rule_kind, legacy_source_file FROM cleaning.exclusion_labels WHERE legacy_source_file IS NOT NULL
                                  OR rule_kind = 'legacy_unrecorded'")
  scope <- unique(c(legacy$link_id, plan_links$link_id[plan_links$in_input],
                    DBI::dbGetQuery(con, "SELECT DISTINCT link_id FROM articles.articles")$link_id))
  L <- unique(legacy$link_id); H <- intersect(unique(hits$link_id), scope)
  cat(sprintf("Thesis exclusions: %d labels on %d links. Links in the thesis scope: %d.\n", nrow(legacy), length(L), length(scope)))
  cat(sprintf("Current rules hit %d links of that scope (%d links of all %d).\n", length(H), length(unique(hits$link_id)), nrow(plan_links)))
  cat(sprintf("Both: %d | thesis only (no current rule hits them): %d | current rules only (newly excluded): %d\n",
              length(intersect(L, H)), length(setdiff(L, H)), length(setdiff(H, L))))
  dom <- function(ids) sort(table(plan_links$domain[match(ids, plan_links$link_id)]), decreasing = TRUE)
  cat("\nThesis only, per outlet and legacy reason:\n")
  lo <- legacy[legacy$link_id %in% setdiff(L, H), ]
  print(utils::head(sort(table(paste(plan_links$domain[match(lo$link_id, plan_links$link_id)], lo$rule_kind)), decreasing = TRUE), 15))
  cat("\nCurrent rules only, per outlet:\n"); print(utils::head(dom(setdiff(H, L)), 15))
  ex <- plan_links$url[match(utils::head(setdiff(H, L), 5), plan_links$link_id)]
  if (length(ex)) { cat("Examples:\n"); print(ex) }
  ex2 <- plan_links$url[match(utils::head(setdiff(L, H), 5), plan_links$link_id)]
  if (length(ex2)) { cat("Examples of thesis-only:\n"); print(ex2) }
  invisible(NULL)
}

args <- commandArgs(trailingOnly = TRUE)
db <- if ("--db" %in% args) args[which(args == "--db") + 1] else "test"
status <- tryCatch({ verify_cleaning(db); 0L }, error = function(e) { message("Check failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
