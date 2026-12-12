# Tests that the database itself enforces the old double checks
# (database/schema/007_guards.sql, constraints in 002-006). TEST database only.

skip_if_no_test_db()
test_db_fresh()
con  <- db_connect("owner", "test")
base <- fixture_base(con)

# Bring a link in line with its logged requests, as the uploader will.
sync_link_with_requests <- function(link, status, reason) {
  test_exec(con, "
    UPDATE links.links l
    SET attempts = q.n, last_request_id = q.last_id, last_attempt_at = now(),
        status = $2, status_reason = $3
    FROM (SELECT link_id, count(*) AS n, max(request_id) AS last_id
          FROM ops.requests WHERE link_id = $1 GROUP BY link_id) q
    WHERE l.link_id = q.link_id", link, status, reason)
}

test_that("a consistent scrape passes every integrity check", {
  link <- fixture_link(con, base, "https://www.spiegel.de/politik/a-1")
  ids  <- fixture_scrape_article(con, base, link, seq = 1)
  expect_equal(test_query(con, "SELECT status FROM links.links WHERE link_id = $1", link)$status, "done")
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks")), 0)
})

test_that("invalid values fail loudly (A-02, A-35, Q-30)", {
  expect_error(
    test_exec(con, "INSERT INTO links.links (url, outlet_id, status, status_reason, attempts,
                                             first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at)
                    VALUES ('https://www.spiegel.de/x-bad', $1, 'finished', 'valid', 1, $2, now(), $2, now())",
              base$outlet, base$links_run),
    "links_status_valid")
  expect_error(
    test_exec(con, "INSERT INTO config.outlets (domain, status, status_reason, scrape_links, scrape_articles,
                                                unavailable_category, unavailable_reason)
                    VALUES ('www.Spiegel.de', 'excluded', 'test', false, false, 'not_checked', 'test')"),
    "outlets_domain_format")
})

test_that("a URL is stored once and only normalised (A-38, Q-29)", {
  fixture_link(con, base, "https://www.spiegel.de/politik/a-2")
  expect_error(fixture_link(con, base, "https://www.spiegel.de/politik/a-2"), "duplicate key")
  expect_error(fixture_link(con, base, "https://www.spiegel.de/politik/a-3/"), "links_url_normalised")
  expect_equal(test_query(con, "SELECT links.normalize_url(' https://x.de/a/ ') AS u")$u, "https://x.de/a")
})

test_that("only one current article per link; older versions are kept", {
  link <- fixture_link(con, base, "https://www.spiegel.de/politik/a-4")
  first <- fixture_scrape_article(con, base, link, seq = 4)
  expect_error(
    test_exec(con, "INSERT INTO articles.articles (link_id, run_id, accessed_at, published_at, text, paywall_source, source)
                    VALUES ($1, $2, now(), now(), 'zweite Version', 'import', 'thesis_import')",
              link, base$links_run),
    "articles_one_current_per_link")
  muffle_open_result(DBI::dbWithTransaction(con, {
    test_exec(con, "UPDATE articles.articles SET is_current = false WHERE article_id = $1", first$article)
    test_exec(con, "INSERT INTO articles.articles (link_id, run_id, accessed_at, published_at, text, paywall_source, source)
                    VALUES ($1, $2, now(), now(), 'zweite Version', 'import', 'thesis_import')",
              link, base$links_run)
  }))
  versions <- test_query(con, "SELECT count(*) AS n, count(*) FILTER (WHERE is_current) AS current
                               FROM articles.articles WHERE link_id = $1", link)
  expect_equal(versions$n, 2)
  expect_equal(versions$current, 1)
})

test_that("stored article content cannot be changed", {
  link <- fixture_link(con, base, "https://www.spiegel.de/politik/a-5")
  ids  <- fixture_scrape_article(con, base, link, seq = 5)
  expect_error(test_exec(con, "UPDATE articles.articles SET text = 'anders' WHERE article_id = $1", ids$article),
               "cannot be changed")
  expect_error(test_exec(con, "UPDATE ops.requests SET status_code = 404 WHERE request_id = $1", ids$request),
               "cannot be changed")
})

test_that("a link's status only rises; lowering needs a recorded override (A-38, A-40)", {
  link <- fixture_link(con, base, "https://www.spiegel.de/politik/a-6")
  fixture_scrape_article(con, base, link, seq = 6)
  expect_error(test_exec(con, "UPDATE links.links SET status = 'retry' WHERE link_id = $1", link),
               "cannot go from status done")
  expect_error(test_exec(con, "UPDATE links.links SET attempts = 0 WHERE link_id = $1", link),
               "cannot go from status")

  before <- test_query(con, "SELECT count(*) AS n FROM ops.overrides")$n
  db_with_override(con, "test: re-parse lowers the status", {
    test_exec(con, "UPDATE links.links SET status = 'parse_failure', status_reason = 'parsing_failed_no_paywall'
                    WHERE link_id = $1", link)
  })
  ov <- test_query(con, "SELECT operation, reason FROM ops.overrides ORDER BY override_id DESC LIMIT 1")
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.overrides")$n, before + 1)
  expect_equal(ov$operation, "STATUS_DOWNGRADE")
  expect_match(ov$reason, "re-parse")
  # Raising it again needs no override.
  expect_equal(test_exec(con, "UPDATE links.links SET status = 'done', status_reason = 'valid' WHERE link_id = $1", link), 1)
})

test_that("nothing is deleted or emptied without a recorded override (A-44)", {
  link <- fixture_link(con, base, "https://www.spiegel.de/politik/a-7")
  expect_error(test_exec(con, "DELETE FROM links.link_sightings WHERE link_id = $1", link), "never deleted")
  expect_error(test_exec(con, "TRUNCATE ops.run_events"), "never emptied")

  db_with_override(con, "test: remove a sighting", {
    test_exec(con, "DELETE FROM links.link_sightings WHERE link_id = $1", link)
  })
  kept <- test_query(con, "SELECT old_row ->> 'url_as_found' AS url FROM ops.overrides
                           WHERE operation = 'DELETE' ORDER BY override_id DESC LIMIT 1")
  expect_equal(kept$url, "https://www.spiegel.de/politik/a-7")
})

test_that("two runs can never claim the same link or crawl the same sitemap (CORE-3)", {
  link <- fixture_link(con, base, "https://www.spiegel.de/politik/a-8")
  other_run <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, started_by)
                                VALUES ('articles', 'running', now(), 'test') RETURNING run_id")$run_id
  test_exec(con, "INSERT INTO ops.run_links (run_id, link_id, position) VALUES ($1, $2, 1)", base$articles_run, link)
  expect_error(test_exec(con, "INSERT INTO ops.run_links (run_id, link_id, position) VALUES ($1, $2, 1)", other_run, link),
               "run_links_one_open_claim")
  test_exec(con, "UPDATE ops.run_links SET released_at = now(), result_status = 'skipped'
                  WHERE run_id = $1 AND link_id = $2", base$articles_run, link)
  expect_equal(test_exec(con, "INSERT INTO ops.run_links (run_id, link_id, position) VALUES ($1, $2, 1)", other_run, link), 1)
  test_exec(con, "UPDATE ops.run_links SET released_at = now(), result_status = 'skipped'
                  WHERE run_id = $1 AND link_id = $2", other_run, link)

  links_run2 <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, started_by)
                                 VALUES ('links', 'running', now(), 'test') RETURNING run_id")$run_id
  links_run3 <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, started_by)
                                 VALUES ('links', 'running', now(), 'test') RETURNING run_id")$run_id
  test_exec(con, "INSERT INTO links.sitemap_crawls (run_id, sitemap_id, started_at) VALUES ($1, $2, now())",
            links_run2, base$sitemap)
  expect_error(test_exec(con, "INSERT INTO links.sitemap_crawls (run_id, sitemap_id, started_at) VALUES ($1, $2, now())",
                         links_run3, base$sitemap),
               "sitemap_crawls_one_in_progress")
  test_exec(con, "UPDATE links.sitemap_crawls SET status = 'fully_processed', finished_at = now()
                  WHERE run_id = $1", links_run2)
  for (r in c(links_run2, links_run3, other_run)) {
    test_exec(con, "UPDATE ops.runs SET status = 'done', finished_at = now() WHERE run_id = $1", r)
  }
})

test_that("the old routing table is enforced for article requests (A-25, A-30)", {
  link <- fixture_link(con, base, "https://www.spiegel.de/politik/a-9")
  insert_request <- function(seq, status, outcome, route) {
    test_exec(con, "INSERT INTO ops.requests (run_id, local_seq, stage, url, outlet_id, link_id, identity_id,
                                              requested_at, status_code, outcome, route)
                    VALUES ($1, $2, 'articles', 'https://www.spiegel.de/politik/a-9', $3, $4, $8, now(), $5, $6, $7)",
              base$articles_run, seq, base$outlet, link, status, outcome, route, base$identity)
  }
  expect_error(insert_request(901, 200, "valid", "retry"), "requests_articles_routing")
  expect_error(insert_request(902, 404, "http_error_404", "retry"), "requests_articles_routing")
  expect_error(insert_request(903, 500, "http_error_404", "error"), "requests_http_error_matches_status")
  expect_error(insert_request(904, NA, "http_error_404", "error"), "requests_http_error_matches_status")
  expect_error(insert_request(905, NA, "valid", "article"), "requests_parsed_means_200")
  expect_equal(insert_request(906, 503, "http_error_503", "retry"), 1)
  expect_equal(insert_request(907, NA, "network_error", "retry"), 1)
  sync_link_with_requests(link, "retry", "network_error")
})

test_that("uploads are idempotent: the same buffer row twice gives one row", {
  link <- fixture_link(con, base, "https://www.spiegel.de/politik/a-10")
  sql <- "INSERT INTO ops.requests (run_id, local_seq, stage, url, outlet_id, link_id, identity_id, requested_at,
                                    outcome, route)
          VALUES ($1, 1000, 'articles', 'https://www.spiegel.de/politik/a-10', $2, $3, $4, now(), 'network_error', 'retry')
          ON CONFLICT (run_id, local_seq) DO NOTHING"
  expect_equal(test_exec(con, sql, base$articles_run, base$outlet, link, base$identity), 1)
  expect_equal(test_exec(con, sql, base$articles_run, base$outlet, link, base$identity), 0)
  sync_link_with_requests(link, "retry", "network_error")
})

test_that("a parse failure with date and text is refused (it would be an article)", {
  link <- fixture_link(con, base, "https://www.spiegel.de/politik/a-11")
  file <- test_query(con, "INSERT INTO ops.raw_files (kind, run_id, rel_path, sha256, bytes)
                           VALUES ('article_html', $1, 'html/spiegel.de/a-11.html.gz', public.sha256_hex('a-11'), 4)
                           RETURNING file_id", base$articles_run)$file_id
  expect_error(
    test_exec(con, "INSERT INTO articles.parse_failures (link_id, run_id, reason, published_at, text, paywall, html_file_id)
                    VALUES ($1, $2, 'parsing_failed_no_paywall', now(), 'Text', false, $3)",
              link, base$articles_run, file),
    "parse_failures_really_failed")
  req <- test_query(con, "INSERT INTO ops.requests (run_id, local_seq, stage, url, outlet_id, link_id, identity_id,
                                                    requested_at, status_code, outcome, route)
                          VALUES ($1, 1100, 'articles', 'https://www.spiegel.de/politik/a-11', $2, $3, $4, now(),
                                  200, 'parsing_failed_no_paywall', 'parse_failure') RETURNING request_id",
                    base$articles_run, base$outlet, link, base$identity)$request_id
  expect_equal(
    test_exec(con, "INSERT INTO articles.parse_failures (link_id, run_id, request_id, reason, headline, paywall, html_file_id)
                    VALUES ($1, $2, $3, 'parsing_failed_no_paywall', 'Nur Titel', false, $4)",
              link, base$articles_run, req, file), 1)
  sync_link_with_requests(link, "parse_failure", "parsing_failed_no_paywall")
  missing <- test_query(con, "SELECT missing_fields::text AS m FROM articles.parse_failures WHERE link_id = $1", link)$m
  expect_equal(missing, "{published_at,author,text}")
})

test_that("a finished run stays finished", {
  run <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, finished_at, started_by)
                          VALUES ('cleaning', 'done', now(), now(), 'test') RETURNING run_id")$run_id
  expect_error(test_exec(con, "UPDATE ops.runs SET status = 'running', finished_at = NULL WHERE run_id = $1", run),
               "cannot go from status done")
  expect_error(test_exec(con, "UPDATE ops.runs SET kind = 'links' WHERE run_id = $1", run), "cannot be changed")
})

test_that("generated columns: Berlin publication date and text hash", {
  link <- fixture_link(con, base, "https://www.spiegel.de/politik/a-12")
  db_with_override(con, "test: pretend this link came from the thesis import", {
    test_exec(con, "UPDATE links.links SET legacy_input_id = 12 WHERE link_id = $1", link)
  })
  art <- test_query(con, "
    INSERT INTO articles.articles (link_id, run_id, accessed_at, published_at, text, paywall_source, source)
    VALUES ($1, $2, now(), '2025-01-01 23:30:00+00', 'Grüße aus Köln', 'import', 'thesis_import')
    RETURNING published_date_berlin, text_bytes, text_sha256", link, base$links_run)
  expect_equal(as.character(art$published_date_berlin), "2025-01-02")
  expect_equal(art$text_bytes, nchar("Grüße aus Köln", type = "bytes"))
  expect_equal(art$text_sha256, digest::digest("Grüße aus Köln", algo = "sha256", serialize = FALSE))
  test_exec(con, "UPDATE links.links SET status = 'done', status_reason = 'valid', attempts = 1 WHERE link_id = $1", link)
})

test_that("the window population keeps undated links (fail-open, L-34) and eligibility follows A-12", {
  inside  <- fixture_link(con, base, "https://www.spiegel.de/w/inside",  lastmod = "2025-02-01")
  outside <- fixture_link(con, base, "https://www.spiegel.de/w/outside", lastmod = "2025-05-01")
  undated <- test_query(con, "
    INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at)
    VALUES ('https://www.spiegel.de/w/undated', $1, $2, now(), $2, now()) RETURNING link_id",
    base$outlet, base$links_run)$link_id
  test_exec(con, "INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, seen_at)
                  VALUES ($1, $2, $3, 'https://www.spiegel.de/w/undated', now())",
            undated, base$links_run, base$node)

  pop <- test_query(con, "SELECT link_id FROM links.population('2025-01-01', '2025-02-23')")$link_id
  expect_true(all(c(inside, undated) %in% pop))
  expect_false(outside %in% pop)

  # An excluded link and a claimed link are not eligible.
  test_exec(con, "INSERT INTO cleaning.exclusion_labels (link_id, rule_kind, rule_key, run_id, labeled_at, legacy_source_file)
                  VALUES ($1, 'exact_url', 'https://www.spiegel.de/w/inside', $2, now(), 'input')", inside, base$links_run)
  eligible <- test_query(con, "SELECT link_id FROM links.eligible_links('2025-01-01', '2025-02-23')")$link_id
  expect_false(inside %in% eligible)
  expect_true(undated %in% eligible)
  test_exec(con, "INSERT INTO ops.run_links (run_id, link_id, position) VALUES ($1, $2, 2)", base$articles_run, undated)
  eligible <- test_query(con, "SELECT link_id FROM links.eligible_links('2025-01-01', '2025-02-23')")$link_id
  expect_false(undated %in% eligible)
  test_exec(con, "UPDATE ops.run_links SET released_at = now(), result_status = 'skipped'
                  WHERE run_id = $1 AND link_id = $2", base$articles_run, undated)
})

test_that("retry links back off after enough attempts and come back after the wait (G-10)", {
  fresh <- fixture_link(con, base, "https://www.spiegel.de/b/fresh-retry", lastmod = "2025-02-02")
  tired <- fixture_link(con, base, "https://www.spiegel.de/b/tired-retry", lastmod = "2025-02-02")
  old   <- fixture_link(con, base, "https://www.spiegel.de/b/old-retry",   lastmod = "2025-02-02")
  test_exec(con, "UPDATE links.links SET status = 'retry', status_reason = 'http_error_403', attempts = 2,
                  last_attempt_at = now() - interval '1 day' WHERE link_id = $1", fresh)
  test_exec(con, "UPDATE links.links SET status = 'retry', status_reason = 'http_error_403', attempts = 5,
                  last_attempt_at = now() - interval '1 day' WHERE link_id = $1", tired)
  test_exec(con, "UPDATE links.links SET status = 'retry', status_reason = 'http_error_403', attempts = 9,
                  last_attempt_at = now() - interval '8 days' WHERE link_id = $1", old)
  ids <- c(fresh, tired, old)
  with_backoff <- test_query(con, "SELECT link_id FROM links.eligible_links('2025-01-01', '2025-02-23', NULL, false, 5, 7)")$link_id
  expect_true(fresh %in% with_backoff)     # below the attempt threshold
  expect_false(tired %in% with_backoff)    # 5 attempts, last one a day ago: waits
  expect_true(old %in% with_backoff)       # waited longer than 7 days: back, never given up
  thesis_rule <- test_query(con, "SELECT link_id FROM links.eligible_links('2025-01-01', '2025-02-23')")$link_id
  expect_true(all(ids %in% thesis_rule))   # no back-off arguments = old rule
  waiting <- articles_count_backoff(con, "2025-01-01", "2025-02-23", NA, list(after_attempts = 5L, wait_days = 7L))
  expect_equal(waiting, 1L)
  expect_equal(articles_backoff_settings(config_read_settings()), list(after_attempts = 5L, wait_days = 7L))
  expect_equal(articles_backoff_settings(list()), list(after_attempts = NA_integer_, wait_days = NA_integer_))
  # these retry links have no request rows: back to pending, or the integrity check below would flag them
  db_with_override(con, "test: undo the back-off fixtures", {
    test_exec(con, "UPDATE links.links SET status = 'pending', status_reason = NULL, attempts = 0, last_attempt_at = NULL
                    WHERE link_id = ANY($1::bigint[])", paste0("{", paste(ids, collapse = ","), "}"))
  })
})

test_that("the integrity view catches drift that constraints allow", {
  link <- fixture_link(con, base, "https://www.spiegel.de/politik/a-13")
  test_exec(con, "UPDATE links.links SET status = 'done', status_reason = 'valid', attempts = 1 WHERE link_id = $1", link)
  problems <- test_query(con, "SELECT check_name, row_id FROM dashboard.integrity_checks")
  expect_true("link_done_without_current_article" %in% problems$check_name)
  expect_true(link %in% problems$row_id[problems$check_name == "link_done_without_current_article"])
  db_with_override(con, "test: undo the drift", {
    test_exec(con, "UPDATE links.links SET status = 'pending', status_reason = NULL, attempts = 0 WHERE link_id = $1", link)
  })
})

test_that("the writer can add and update but never delete; the reader only reads", {
  writer <- db_connect("writer", "test")
  reader <- db_connect("reader", "test")
  on.exit(muffle_open_result({ DBI::dbDisconnect(writer); DBI::dbDisconnect(reader) }), add = TRUE)

  link <- fixture_link(writer, base, "https://www.spiegel.de/politik/a-14")
  expect_true(link > 0)
  expect_equal(test_exec(writer, "UPDATE links.links SET last_seen_at = now() WHERE link_id = $1", link), 1)
  expect_error(test_exec(writer, "DELETE FROM links.link_sightings WHERE link_id = $1", link), "permission denied")
  expect_error(muffle_open_result(db_with_override(writer, "writer tries", {
    test_exec(writer, "DELETE FROM links.link_sightings WHERE link_id = $1", link)
  })), "permission denied")
  expect_error(test_exec(writer, "TRUNCATE ops.run_events"), "permission denied")
  expect_error(test_exec(writer, "CREATE TABLE ops.sneaky (a int)"), "permission denied")
  expect_error(test_exec(writer, "INSERT INTO public.schema_migrations (version, filename, sha256)
                                  VALUES (998, 'x.sql', repeat('a', 64))"), "permission denied")

  for (s in c("config.outlets", "links.links", "articles.articles", "cleaning.exclusion_labels",
              "ops.requests", "dashboard.integrity_checks", "public.schema_migrations")) {
    expect_silent(test_query(reader, paste("SELECT count(*) FROM", s)))
  }
  expect_error(test_exec(reader, "UPDATE links.links SET last_seen_at = now() WHERE link_id = $1", link),
               "permission denied")
})

test_that("every data table carries the delete guard and the integrity view is clean at the end", {
  problems <- test_query(con, "SELECT check_name, table_name, row_id, details FROM dashboard.integrity_checks")
  expect_equal(nrow(problems), 0, info = paste(capture.output(print(problems)), collapse = "\n"))
})

DBI::dbDisconnect(con)
