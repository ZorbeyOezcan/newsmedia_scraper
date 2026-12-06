# ==============================================================================
# jobs/run_parser_check.R: robustness check of the parsing rules (TODO ART-6)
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
#            Records the run in ops.runs and one row per outlet in
#            ops.parser_checks; prints a report. Never changes a rule:
#            re-vendoring is tools/paperboy_vendor.R, switching a thesis outlet
#            to a newer parser is a decision (ART-7).
#            Makes no request to a news site (only a git clone from GitHub), so
#            it needs no VPN check.
# Inputs:    --db main|test (default main); --no-upstream (skip the GitHub
#            fetch); --no-samples; --baseline <dir> (paperboy clone the thesis
#            rules came from; default data/get_articles_data/config/paperboy_git).
# Outputs:   ops.runs (kind parser_check), ops.parser_checks; console report.
# Run:       Rscript jobs/run_parser_check.R [--db test] [--no-upstream]
# ==============================================================================

source(here::here("core", "db.R"))
source(here::here("core", "config.R"))
source(here::here("pipeline", "2_articles", "parsers.R"))
source(here::here("pipeline", "2_articles", "parser_check.R"))

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NA_character_) if (name %in% args) args[which(args == name) + 1] else default
target   <- arg_value("--db", "main")
baseline <- arg_value("--baseline", here::here("data", "get_articles_data", "config", "paperboy_git"))
if (!dir.exists(file.path(baseline, "R"))) baseline <- NULL

run_parser_check <- function() {
  con <- db_connect("writer", target)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  sync <- config_sync(con)  # every job starts from the current git config/
  cat(sprintf("Config synced: %d outlets, %d sitemaps, %d parsers changed.\n", sync$outlets, sync$sitemaps, sync$parsers))

  git_commit <- tryCatch(system2("git", c("-C", shQuote(here::here()), "rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA)
  git_dirty  <- length(tryCatch(system2("git", c("-C", shQuote(here::here()), "status", "--porcelain"), stdout = TRUE), error = function(e) character())) > 0
  params <- jsonlite::toJSON(list(upstream = !"--no-upstream" %in% args, samples = !"--no-samples" %in% args,
                                  baseline = !is.null(baseline)), auto_unbox = TRUE)
  # Run record (minimal; replace with the CORE-1 run helpers once they exist).
  run_id <- DBI::dbGetQuery(con, "
    INSERT INTO ops.runs (kind, status, label, parameters, git_commit, git_dirty, host, pid, r_version,
                          started_by, started_at, heartbeat_at)
    VALUES ('parser_check', 'running', 'Parser robustness check', $1::jsonb, $2, $3, $4, $5, $6, 'terminal', now(), now())
    RETURNING run_id",
    params = list(as.character(params), if (length(git_commit) == 1 && grepl("^[0-9a-f]{40}$", git_commit)) git_commit else NA,
                  git_dirty, Sys.info()[["nodename"]], Sys.getpid(), R.version.string))$run_id

  result <- tryCatch({
    outlets <- DBI::dbGetQuery(con, "SELECT outlet_id, domain, status, paperboy_file FROM config.outlets ORDER BY domain")
    tm <- yaml::read_yaml(here::here("config", "parsers", "thesis_2025", "MANIFEST.yaml"))$parsers
    thesis_manifest <- data.frame(
      clean_name = vapply(tm, `[[`, "", "clean_name"),
      domain     = vapply(tm, `[[`, "", "domain"),
      path       = here::here("config", "parsers", "thesis_2025", vapply(tm, `[[`, "", "file")),
      stringsAsFactors = FALSE)
    upstream <- if ("--no-upstream" %in% args) NULL else articles_fetch_paperboy()
    samples <- if ("--no-samples" %in% args) NULL else
      articles_load_sample_pages(outlets$domain[outlets$status %in% c("active", "paused", "removed")])
    articles_run_parser_check(outlets, thesis_manifest, upstream, baseline, samples)
  }, error = function(e) e)

  if (inherits(result, "error")) {
    DBI::dbExecute(con, "UPDATE ops.runs SET status = 'failed', finished_at = now(), error_message = $2 WHERE run_id = $1",
                   params = list(run_id, conditionMessage(result)))
    stop(result)
  }

  rows <- result$rows
  rows$run_id <- run_id
  DBI::dbWithTransaction(con, {
    DBI::dbWriteTable(con, "check_rows", rows, temporary = TRUE, overwrite = TRUE)
    DBI::dbExecute(con, "
      INSERT INTO ops.parser_checks (run_id, outlet_id, checked_at, our_sha256, upstream_repo, upstream_commit,
        upstream_file, upstream_sha256, status, thesis_rule_status, vendored_parses, static_issues,
        sample_pages, sample_ok_paperboy, sample_ok_thesis, sample_same_text, details)
      SELECT run_id, outlet_id, now(), our_sha256, upstream_repo, upstream_commit, upstream_file, upstream_sha256,
             status, thesis_rule_status, vendored_parses, static_issues::text[], sample_pages, sample_ok_paperboy,
             sample_ok_thesis, sample_same_text, details::jsonb
      FROM check_rows")
    DBI::dbExecute(con, "DROP TABLE check_rows")
    DBI::dbExecute(con, "UPDATE ops.runs SET status = 'done', finished_at = now(), heartbeat_at = now(), counts = $2::jsonb
                         WHERE run_id = $1",
                   params = list(run_id, as.character(jsonlite::toJSON(c(list(ops.parser_checks = nrow(rows)), result$summary),
                                                                    auto_unbox = TRUE, null = "null"))))
  })
  report_parser_check(result, run_id)
  invisible(result)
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

status <- tryCatch({ run_parser_check(); 0L },
                   error = function(e) { message("Parser check failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
