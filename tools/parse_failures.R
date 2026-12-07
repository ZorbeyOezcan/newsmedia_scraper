# ==============================================================================
# tools/parse_failures.R: inspect and repair parse failures offline (TODO ART-5)
# ==============================================================================
#
# Purpose:   The commands of old parsing_debug/01_parse_error_inspector.R on
#            the database (pipeline/2_articles/reparse.R). No request is sent:
#            every failure's page is stored in data/raw/.
#              overview  open failures per outlet; which fields were missing
#              sample    write N failed pages as .html files to a folder (open them in a browser)
#              test      re-parse stored pages through the normal routing and show what would
#                        become an article (writes nothing)
#              compare   thesis and paperboy parser side by side on the same pages (writes nothing)
#              apply     write the repaired pages as articles (run kind 'reparse'); shows the
#                        test report first and asks before writing. Changes the corpus:
#                        only with Zorbey's OK on the test report (CLAUDE.md section 11a).
#            Repairing a parser: copy config/parsers/thesis_2025/<name>.R to
#            config/parsers/custom/<name>.R, edit it, run `test --parser custom`
#            until the report is right; to use it for live runs too, set the
#            outlet's parser to custom in config/outlets.yaml.
# Inputs:    <command> [--outlets a.de,b.de] [--ids 1,2] [--parser thesis_2025|paperboy|custom]
#            [--n 5] [--out <folder>] [--csv <file>] [--yes] [--db main|test]
# Outputs:   printed reports; sample: .html files; apply: rows in articles.*, links.links.
# Run:       Rscript tools/parse_failures.R overview
#            Rscript tools/parse_failures.R test --outlets businessinsider.de --parser thesis_2025
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default
arg_list <- function(name) { v <- arg_value(name); if (is.null(v)) NULL else strsplit(v, ",", fixed = TRUE)[[1]] }

print_table <- function(df, n = 40) {
  if (!nrow(df)) { cat("(nothing)\n"); return(invisible()) }
  print(utils::head(df, n), row.names = FALSE)
  if (nrow(df) > n) cat(sprintf("... %d more rows (use --csv for all)\n", nrow(df) - n))
}

main <- function() {
  cmd <- args[1]
  if (is.na(cmd) || !cmd %in% c("overview", "sample", "test", "compare", "apply")) {
    stop("Usage: Rscript tools/parse_failures.R overview|sample|test|compare|apply [options] (see the file header)")
  }
  db <- arg_value("--db", "main")
  con <- db_connect(if (cmd == "apply") "writer" else "reader", db)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  settings <- config_read_settings()
  outlets <- arg_list("--outlets"); ids <- arg_list("--ids"); parser <- arg_value("--parser")
  cand <- articles_reparse_candidates(con, outlets, ids)
  cat(sprintf("%d open parse failure(s)%s.\n", nrow(cand), if (is.null(outlets)) "" else paste(" for", paste(outlets, collapse = ", "))))

  if (cmd == "overview") {
    print_table(articles_reparse_overview(cand))
    return(0L)
  }
  if (cmd == "sample") {
    n <- as.integer(arg_value("--n", "5"))
    out <- arg_value("--out", file.path(dirname(tempdir()), "newsmedia_parse_samples"))
    dir.create(out, recursive = TRUE, showWarnings = FALSE)
    pick <- cand[sample(nrow(cand), min(n, nrow(cand))), ]
    for (i in seq_len(nrow(pick))) {
      f <- file.path(out, sprintf("failure_%s_%s.html", pick$failure_id[i], sub("[.].*$", "", pick$domain[i])))
      writeLines(raw_read(pick$rel_path[i], raw_root(settings)), f, useBytes = TRUE)
    }
    utils::write.table(pick[, c("failure_id", "domain", "url", "missing_fields")], file.path(out, "index.tsv"),
                       sep = "\t", row.names = FALSE, quote = FALSE)
    cat(sprintf("%d page(s) written to %s (index.tsv lists them).\n", nrow(pick), out))
    return(0L)
  }
  if (cmd == "compare") {
    cmp <- articles_reparse_compare(cand, raw_root(settings))
    cat("\nSame value from both parsers (share of pages):\n"); print_table(cmp$summary)
    cat("\nPer page:\n"); print_table(cmp$pages[, setdiff(names(cmp$pages), "url")])
    if (!is.null(arg_value("--csv"))) utils::write.csv(cmp$pages, arg_value("--csv"), row.names = FALSE)
    return(0L)
  }

  # test and apply: the same report first
  res <- articles_reparse(cand, raw_root(settings), parser)
  cat(sprintf("\nRe-parse with %s parser(s), per outlet:\n", parser %||% "each outlet's configured"))
  print_table(articles_reparse_summary(res))
  cat("\nOutcomes:\n"); print(table(res$outcome, useNA = "ifany"))
  if (!is.null(arg_value("--csv"))) {
    utils::write.csv(res[, c("failure_id", "domain", "url", "outcome", "route", "new_published_at", "new_headline", "new_author",
                             "new_paywall", "fetched_at")], arg_value("--csv"), row.names = FALSE)
    cat("Details written to", arg_value("--csv"), "\n")
  }
  if (cmd == "test") return(0L)

  n_new <- sum(res$route %in% "article" & !is.na(res$fetched_at))
  if (!n_new) { cat("\nNothing to write.\n"); return(0L) }
  if (!"--yes" %in% args) {
    cat(sprintf("\nWrite %d repaired page(s) as articles into %s? This changes the corpus. [y/N] ", n_new, db))
    answer <- readLines(file("stdin"), n = 1)
    if (!tolower(trimws(answer)) %in% c("y", "yes")) { cat("Nothing written.\n"); return(0L) }
  }
  run <- articles_reparse_run(con, outlets, ids, parser, apply = TRUE, label = arg_value("--label"))
  cat(sprintf("Run %s: %d article(s) written, %d failure(s) resolved, %d link(s) now done, %d skipped (fetch time unknown).\n",
              run$run_id, run$applied$articles, run$applied$failures_resolved, run$applied$links_done,
              run$applied$skipped_no_fetch_time))
  0L
}

status <- tryCatch(main(), error = function(e) { message("Failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
