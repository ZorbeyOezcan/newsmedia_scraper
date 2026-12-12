# Tests for the old Phase 3 quirks Zorbey decided to fix on 2026-12-11 (ART-8): Q-20 early stop,
# Q-27 paywall rules without markers / all_paywall / script markers, Q-28 no parser or rule -> parse failure.

test_that("paywall flag: all_paywall is paywalled, a paywall without markers is unknown, script markers count (Q-27)", {
  doc <- xml2::read_html('<html><head><script>var cfg = {isPaywalled: true};</script></head><body><div class="x">t</div></body></html>')
  expect_true(articles_detect_paywall(doc, "text", list(has_paywall = TRUE, all_paywall = TRUE)))
  expect_true(is.na(articles_detect_paywall(doc, "text", list(has_paywall = TRUE))))                 # the thesis said FALSE
  expect_true(articles_detect_paywall(doc, "text", list(has_paywall = TRUE, markers = list(script_blocks = list("isPaywalled\\s*:\\s*true")))))
  expect_false(articles_detect_paywall(doc, "text", list(has_paywall = TRUE, markers = list(css_selectors = list("div.paywall")))))
  expect_true(articles_detect_paywall(doc, "text", list(has_paywall = TRUE, markers = list(css_selectors = list("div.x")))))
  expect_false(articles_detect_paywall(doc, "text", list(has_paywall = FALSE)))
  expect_true(is.na(articles_detect_paywall(doc, "text", NULL)))
  pw <- articles_load_rules()$paywall
  expect_true(isTRUE(pw[["freiepresse.de"]]$all_paywall))                                           # the outlet this is about
})

test_that("a page of an outlet without parser or paywall rule is a parse failure, not an error (Q-28)", {
  resp <- list(success = TRUE, status_code = 200L, body = "<html><body><h1>Titel</h1><p>Text</p></body></html>")
  bot <- list(css_selectors = list(), text_keywords = list(), js_patterns = list())
  outlet <- data.frame(domain = "nirgends.de", parser_choice = "thesis_2025", paperboy_file = NA_character_)
  r <- articles_route_response(resp, "https://nirgends.de/a", outlet, list(sandbox = NULL, functions = list()),
                               list(paywall = list(), bot = bot))
  expect_equal(c(r$outcome, r$route), c("parsing_failed_no_paywall", "parse_failure"))              # the thesis: error
  # with a parser and a rule that says "unknown", missing fields stay an error (unchanged)
  parsers <- list(sandbox = NULL, functions = list("nirgends.de" = function(doc) list(headline = "Titel")))
  r2 <- articles_route_response(resp, "https://nirgends.de/a", outlet, parsers, list(paywall = list("nirgends.de" = list(domain = "nirgends.de")), bot = bot))
  expect_equal(c(r2$outcome, r2$route), c("paywalled_content_or_missing_fields", "error"))
  # a rule that says "no paywall": parse failure, as before
  r3 <- articles_route_response(resp, "https://nirgends.de/a", outlet, parsers,
                                list(paywall = list("nirgends.de" = list(domain = "nirgends.de", has_paywall = FALSE)), bot = bot))
  expect_equal(r3$route, "parse_failure")
})

test_that("a run ends early only when every outlet is stopped or out of sessions (Q-20)", {
  skip_if_no_test_db()
  skip_if_not_installed("webfakes")
  app <- webfakes::new_app()
  app$get(webfakes::new_regexp("^/q[0-9]+$"), function(req, res) res$set_status(503L)$send("busy"))
  web <- webfakes::local_app_process(app)
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  config_sync(con)
  out <- test_query(con, "SELECT outlet_id FROM config.outlets WHERE domain = 'zeit.de'")$outlet_id
  sm  <- test_query(con, "SELECT sitemap_id FROM config.sitemaps WHERE outlet_id = $1 AND status = 'active' LIMIT 1", out)$sitemap_id
  lrun <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, finished_at, window_from, window_to, started_by)
                           VALUES ('links', 'done', now(), now(), '2025-01-01', '2025-02-23', 'test') RETURNING run_id")$run_id
  crawl <- test_query(con, "INSERT INTO links.sitemap_crawls (run_id, sitemap_id, status, started_at, finished_at)
                            VALUES ($1, $2, 'fully_processed', now(), now()) RETURNING crawl_id", lrun, sm)$crawl_id
  node <- test_query(con, "INSERT INTO links.sitemap_nodes (crawl_id, url, root_tag, processing_status, range_check, first_seen_at)
                           VALUES ($1, 'https://www.zeit.de/sitemap.xml', 'urlset', 'scraped', 'in_range', now()) RETURNING node_id", crawl)$node_id
  u <- web$url(paste0("/q", 1:110))
  ids <- test_query(con, "INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at)
                          SELECT x, $2, $3, now(), $3, now() FROM unnest($1::text[]) x RETURNING link_id, url",
                    paste0("{", paste(u, collapse = ","), "}"), out, lrun)
  test_exec(con, "INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, lastmod_raw, lastmod_date, seen_at)
                  SELECT link_id, $2, $3, url, '2025-01-10', '2025-01-10', now() FROM links.links WHERE link_id = ANY ($1::bigint[])",
            paste0("{", paste(ids$link_id, collapse = ","), "}"), lrun, node)
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  vpn <- function(...) list(ok = TRUE, ip = "198.51.100.23", org = "AS64500 Test VPN", country = "NL", latency_ms = 1L, error = NA)
  # level 3: 10 identical errors kill a session, kill limit 10; 10 sessions per outlet
  res <- articles_run(con, as.Date("2025-01-01"), as.Date("2025-02-23"), outlets = "zeit.de", size = 110, level = 3, sleep = 0,
                      lookup = vpn, spool_dir = file.path(tempdir(), "spool_q20"), raw_root_dir = file.path(tempdir(), "raw_q20"),
                      started_by = "test")
  expect_equal(res$status, "done")
  expect_true(res$summary$early_stop)
  expect_equal(res$summary$requests, 100L)       # every session used up; the thesis stopped after 51 (5 kills, hardcoded)
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.blocks WHERE run_id = $1 AND kind = 'session_killed'", res$run_id)$n, 10)
})
