# ==============================================================================
# jobs/run_parser_check.R: robustness check of the parsing rules (TODO ART-6, ART-9)
# ==============================================================================
#
# Purpose:   Checks every parsing rule against its source, paperboy
#            (pipeline/2_articles/parser_check.R):
#              1. upstream: is the vendored copy still the current paperboy?
#              2. static: does every vendored file load, and what would the old
#                 line-based extraction have broken?
#              3. thesis: are the thesis parsers custom, the 2025 upstream code,
#                 or identical to today's paperboy?
#              4. samples: on stored pages (no new requests), how often do the
#                 thesis parser and today's paperboy parser find date and text?
#            With --live (ART-9, pipeline/2_articles/parser_check_live.R) it
#            also fetches a few current article pages per active outlet,
#            through the VPN gate, and runs the parsers on today's HTML.
#            Records the run in ops.runs and one row per outlet in
#            ops.parser_checks; prints a report. Never changes a rule:
#            re-vendoring is tools/paperboy_vendor.R, switching a thesis outlet
#            to a newer parser is a decision (ART-7).
#            Without --live it makes no request to a news site (only a git
#            clone from GitHub), so it needs no VPN; with --live the VPN gate
#            must pass first (no request otherwise).
# Inputs:    --db main|test (default main); --no-upstream (skip the GitHub
#            fetch); --no-samples; --baseline <dir> (paperboy clone the thesis
#            rules came from; default data/get_articles_data/config/paperboy_git);
#            --live; --outlets a.de,b.de (live part; default every active
#            outlet); --per-outlet N (default config/settings.yaml).
# Outputs:   ops.runs (kind parser_check), ops.parser_checks, with --live also
#            ops.requests (stage parser_check) and data/raw/; console report.
# Run:       Rscript jobs/run_parser_check.R [--db test] [--no-upstream]
#            caffeinate -i Rscript jobs/run_parser_check.R --live --no-upstream --no-samples
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NA_character_) if (name %in% args) args[which(args == name) + 1] else default
target   <- arg_value("--db", "main")
baseline <- arg_value("--baseline", here::here("data", "get_articles_data", "config", "paperboy_git"))
if (!dir.exists(file.path(baseline, "R"))) baseline <- NULL

run_parser_check <- function() {
  con <- db_connect("writer", target)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  outlets <- arg_value("--outlets")
  per <- arg_value("--per-outlet")
  res <- articles_parser_check_run(
    con, live = "--live" %in% args,
    outlets = if (is.na(outlets)) NULL else strsplit(outlets, ",")[[1]],
    per_outlet = if (is.na(per)) NULL else as.integer(per),
    upstream = !"--no-upstream" %in% args, samples = !"--no-samples" %in% args, baseline_dir = baseline)
  if (res$status != "done") stop(sprintf("run %s failed: %s", res$run_id, res$error))
  report_parser_check(res$result, res$run_id)
  if (!is.null(res$live)) report_live_check(res$result$rows)
  invisible(res)
}

#' Console report of one check
report_parser_check <- function(result, run_id) {
  s <- result$summary
  r <- result$rows
  cat(sprintf("\nParser robustness check (run %s): %d vendored paperboy files, %d outlets checked.\n",
              run_id, s$vendored_files, nrow(r)))
  if (!is.null(s$upstream)) {
    cat(sprintf("Upstream paperboy %s vs vendored: %s\n", substr(s$upstream_commit, 1, 7),
                paste(names(s$upstream), unlist(s$upstream), collapse = ", ")))
    if (length(s$new_upstream_classes)) cat("  new upstream:", paste(s$new_upstream_classes, collapse = ", "), "\n")
  }
  cat("Thesis parsers vs paperboy:", paste(names(s$thesis), unlist(s$thesis), collapse = ", "), "\n")
  cat(sprintf("Vendored files that do not load: %d\n", sum(!r$vendored_parses, na.rm = TRUE)))
  sm <- r[!is.na(r$sample_pages), ]
  if (nrow(sm)) {
    cat(sprintf("\nOffline test on %d stored pages of %d outlets: pages where a date and a text were found.\n",
                sum(sm$sample_pages), nrow(sm)))
    cat("Note: the pages are from 2025; a parser paperboy repaired for newer HTML can fail on them.\n\n")
    flag <- ifelse(!is.na(sm$sample_ok_thesis) & sm$sample_ok_paperboy < sm$sample_ok_thesis, "today's paperboy finds less",
            ifelse(!is.na(sm$sample_ok_thesis) & sm$sample_ok_paperboy > sm$sample_ok_thesis, "today's paperboy finds more",
            ifelse(sm$sample_ok_paperboy == 0 & (is.na(sm$sample_ok_thesis) | sm$sample_ok_thesis == 0), "both find nothing", "")))
    ord <- order(flag == "", sm$domain)
    cat(sprintf("  %-26s %5s %7s %9s %10s  %-26s %s\n", "outlet", "pages", "thesis", "paperboy", "same text", "thesis parser", ""))
    for (i in ord) {
      cat(sprintf("  %-26s %5d %7s %9d %10s  %-26s %s\n", sm$domain[i], sm$sample_pages[i],
                  ifelse(is.na(sm$sample_ok_thesis[i]), "-", sm$sample_ok_thesis[i]), sm$sample_ok_paperboy[i],
                  ifelse(is.na(sm$sample_same_text[i]), "-", sm$sample_same_text[i]),
                  ifelse(is.na(sm$thesis_rule_status[i]), "-", sm$thesis_rule_status[i]), flag[i]))
    }
  }
}

#' Console report of the live part (ART-9)
report_live_check <- function(rows) {
  lv <- rows[!is.na(rows$live_pages), ]
  if (!nrow(lv)) return(invisible())
  lv$verdict <- articles_live_verdict(lv$live_fetched, lv$live_ok_chosen)
  cat(sprintf("\nLive test: %d pages of %d outlets fetched today. 'chosen' = the parser the articles stage uses.\n",
              sum(lv$live_pages), nrow(lv)))
  cat(sprintf("  %-26s %5s %7s %7s %9s %7s  %s\n", "outlet", "pages", "fetched", "chosen", "paperboy", "thesis", "verdict"))
  ord <- order(match(lv$verdict, c("broken", "partial", "not_fetched", "ok")), lv$domain)
  na_dash <- function(x) ifelse(is.na(x), "-", x)
  for (i in ord) {
    cat(sprintf("  %-26s %5d %7d %7d %9s %7s  %s\n", lv$domain[i], lv$live_pages[i], lv$live_fetched[i], lv$live_ok_chosen[i],
                na_dash(lv$live_ok_paperboy[i]), na_dash(lv$live_ok_thesis[i]), lv$verdict[i]))
  }
  cat(sprintf("\nVerdicts: %s\n", paste(names(table(lv$verdict)), table(lv$verdict), collapse = ", ")))
}

status <- tryCatch({ run_parser_check(); 0L },
                   error = function(e) { message("Parser check failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
