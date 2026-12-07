# Tests for the offline parse-failure tools (pipeline/2_articles/reparse.R, ART-5)
# on the TEST database: stored pages are re-parsed through the normal routing,
# nothing is fetched, and only an explicit apply writes.

repaired_page <- paste0(
  '<html><head><meta name="author" content="Anna Autorin"><title>Titel</title></head><body>',
  '<article aria-label="Eine Überschrift"><time datetime="2025-01-15T10:00:00Z">15.01.2025</time>',
  '<div class="RichText"><p>Erster Absatz.</p><p>Zweiter Absatz.</p></div></article></body></html>')
broken_page <- "<html><body><p>nichts</p></body></html>"

#' A stored page and a parse failure for a new link; with_request = the page's request is recorded
fixture_parse_failure <- function(con, base, url, html, root, seq, with_request = TRUE) {
  link <- fixture_link(con, base, url)
  req <- if (with_request) test_query(con, "
    INSERT INTO ops.requests (run_id, local_seq, stage, url, outlet_id, link_id, identity_id, user_agent_id,
                              requested_at, status_code, outcome, route)
    VALUES ($1, $2, 'articles', $3, $4, $5, $6, $7, '2025-02-01 08:00:00+00', 200, 'parsing_failed_no_paywall', 'parse_failure')
    RETURNING request_id", base$articles_run, seq, url, base$outlet, link, base$identity, base$ua)$request_id else NA
  f <- raw_store(html, "article_html", root)
  file_id <- test_query(con, "
    INSERT INTO ops.raw_files (kind, run_id, request_id, rel_path, sha256, bytes, stored_bytes)
    VALUES ('article_html', $1, $2, $3, $4, $5, $6) RETURNING file_id",
    base$articles_run, req, f$rel_path, f$sha256, f$bytes, f$stored_bytes)$file_id
  test_exec(con, "
    INSERT INTO articles.parse_failures (link_id, run_id, request_id, reason, headline, paywall, html_file_id)
    VALUES ($1, $2, $3, 'parsing_failed_no_paywall', 'Titel', false, $4)", link, base$articles_run, req, file_id)
  test_exec(con, "UPDATE links.links SET status = 'parse_failure', status_reason = 'parsing_failed_no_paywall', attempts = 1, last_attempt_at = now() WHERE link_id = $1", link)
  link
}

test_that("stored pages are re-parsed offline and only an explicit apply writes", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  owner <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(owner), add = TRUE)
  base <- fixture_base_synced(owner)
  root <- file.path(tempdir(), paste0("raw_reparse_", Sys.getpid()))
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  settings <- config_read_settings(); settings$raw_files$root <- root
  l1 <- fixture_parse_failure(owner, base, "https://www.spiegel.de/a-1", repaired_page, root, 1)
  l2 <- fixture_parse_failure(owner, base, "https://www.spiegel.de/a-2", broken_page, root, 2)
  l3 <- fixture_parse_failure(owner, base, "https://www.spiegel.de/a-3", sub("Erster", "Dritter", repaired_page), root, 3,
                              with_request = FALSE)

  cand <- articles_reparse_candidates(con)
  expect_equal(nrow(cand), 3)
  ov <- articles_reparse_overview(cand)
  expect_equal(ov$failures, 3); expect_equal(ov$no_text, 3); expect_equal(ov$fetch_time_known, 2)

  # dry run: the configured (paperboy) parser now reads two pages; nothing is written
  dry <- articles_reparse_run(con, settings = settings)
  expect_null(dry$run_id)
  expect_equal(sort(dry$results$route[dry$results$link_id %in% c(l1, l3)]), c("article", "article"))
  expect_false(dry$results$route[dry$results$link_id == l2] == "article")
  expect_equal(dry$summary$no_fetch_time, 1)
  expect_equal(test_query(con, "SELECT count(*) AS n FROM articles.articles")$n, 0)

  # a custom parser that does not exist yet is refused with the way to create it
  expect_error(articles_reparse(cand, root, "custom"), "copy config/parsers/thesis_2025")

  # compare: both parsers on the same pages, nothing written
  cmp <- articles_reparse_compare(cand, root)
  expect_equal(nrow(cmp$pages), 3)
  expect_true(all(c("date", "headline", "author", "text", "all") %in% cmp$summary$field))

  # apply: one article (the page with a known fetch time), failure resolved, link done; l3 skipped
  run <- articles_reparse_run(con, apply = TRUE, started_by = "test", settings = settings)
  expect_equal(run$applied$articles, 1)
  expect_equal(run$applied$skipped_no_fetch_time, 1)
  a <- test_query(con, "SELECT link_id, source, paywall_source, is_current, accessed_at, parser_version_id, request_id
                        FROM articles.articles")
  expect_equal(a$link_id, l1)
  expect_equal(a$source, "offline_reparse"); expect_equal(a$paywall_source, "rule"); expect_true(a$is_current)
  expect_equal(format(a$accessed_at, tz = "UTC"), "2025-02-01 08:00:00")
  expect_false(is.na(a$parser_version_id)); expect_false(is.na(a$request_id))
  expect_equal(test_query(con, "SELECT status FROM links.links WHERE link_id = $1", l1)$status, "done")
  expect_equal(test_query(con, "SELECT status FROM links.links WHERE link_id = $1", l2)$status, "parse_failure")
  expect_equal(test_query(con, "SELECT count(*) AS n FROM articles.parse_failures WHERE resolved_article_id IS NULL")$n, 2)
  expect_equal(test_query(con, "SELECT kind, status FROM ops.runs WHERE run_id = $1", run$run_id)$status, "done")
  # a second apply has nothing new for l1 (its failure is resolved)
  run2 <- articles_reparse_run(con, apply = TRUE, started_by = "test", settings = settings)
  expect_equal(run2$applied$articles, 0)
  expect_equal(nrow(test_query(owner, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})
