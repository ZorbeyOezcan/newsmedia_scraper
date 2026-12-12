# Tests for the articles stage: chunk building, the per-outlet tracker,
# response routing, and one end-to-end run against a local test server and the
# TEST database (no news site is contacted).

settings <- config_read_settings()
article_page <- paste0(
  '<html><head><meta name="author" content="Anna Autorin"><title>Titel</title></head><body>',
  '<article aria-label="Eine Überschrift"><time datetime="2025-01-15T10:00:00Z">15.01.2025</time>',
  '<div class="RichText"><p>Erster Absatz.</p><p>Zweiter Absatz.</p></div></article></body></html>')
bot_page <- '<html><head><title>Just a moment...</title></head><body><div id="cf-wrapper">checking</div></body></html>'

test_that("chunks are proportional per outlet and interleaved round-robin (A-13)", {
  set.seed(1)
  eligible <- data.frame(link_id = 1:100, outlet_id = rep(c(1, 2, 3), c(50, 30, 20)))
  ch <- articles_build_chunk(eligible, size = 10)
  expect_equal(nrow(ch), 10)
  expect_equal(as.vector(table(ch$outlet_id)), c(5, 3, 2))
  expect_false(any(ch$outlet_id[-1] == ch$outlet_id[-nrow(ch)] & seq_len(nrow(ch) - 1) < 6))  # first rounds alternate
  expect_equal(nrow(articles_build_chunk(eligible, size = 500)), 100)
  expect_error(articles_build_chunk(eligible[0, ], size = 5), "No eligible links")
})

test_that("the tracker counts identical consecutive retry errors only (A-16, Q-23)", {
  t <- articles_tracker(1)[["1"]]
  t <- articles_tracker_update(t, "retry", "network_error"); t <- articles_tracker_update(t, "retry", "network_error")
  expect_equal(t$errors, 2L)
  t <- articles_tracker_update(t, "retry", "http_error_503"); expect_equal(t$errors, 1L)
  t <- articles_tracker_update(t, "error", "http_error_404"); expect_equal(t$errors, 0L)
})

test_that("responses are routed like old 07 + 06 (A-25...A-31)", {
  rules <- articles_load_rules()
  spiegel <- list(domain = "spiegel.de", parser_choice = "paperboy", paperboy_file = "deliver_spiegel_de.R")
  parsers <- list(sandbox = articles_paperboy_sandbox(), functions = list())
  ok <- function(status, body) list(success = TRUE, status_code = status, body = body)
  expect_equal(articles_route_response(list(success = FALSE), "u", spiegel, parsers, rules)[c("outcome", "route")],
               list(outcome = "network_error", route = "retry"))
  expect_equal(articles_route_response(ok(404L, "x"), "u", spiegel, parsers, rules)$route, "error")
  expect_equal(articles_route_response(ok(503L, "x"), "u", spiegel, parsers, rules)$outcome, "http_error_503")
  expect_equal(articles_route_response(ok(200L, ""), "u", spiegel, parsers, rules)$outcome, "empty_html_content")
  expect_equal(articles_route_response(ok(200L, bot_page), "u", spiegel, parsers, rules)$outcome, "bot_detected")
  a <- articles_route_response(ok(200L, article_page), "u", spiegel, parsers, rules)
  expect_equal(a$route, "article"); expect_equal(a$fields$headline, "Eine Überschrift")
  expect_false(a$paywall)   # spiegel's markers do not match this page
  # missing fields: free outlet -> parse_failure; no parser and no paywall rule -> parse_failure too (Q-28 fixed;
  # the thesis routed it to error); an outlet whose rule says "unknown" -> error (test-articles-quirks.R)
  empty <- "<html><body><p>nichts</p></body></html>"
  shz <- list(domain = "shz.de", parser_choice = "paperboy", paperboy_file = "deliver_shz_de.R")
  expect_equal(articles_route_response(ok(200L, empty), "u", shz, parsers, rules)$route, "parse_failure")
  unknown <- list(domain = "example.de", parser_choice = "none", paperboy_file = NA)
  expect_equal(articles_route_response(ok(200L, empty), "u", unknown, parsers, rules)$outcome, "parsing_failed_no_paywall")
  # volksstimme: text length decides (300 to 500 characters = paywalled teaser)
  expect_true(articles_detect_paywall(NULL, strrep("a", 400), rules$paywall[["volksstimme.de"]]))
  expect_false(articles_detect_paywall(NULL, strrep("a", 900), rules$paywall[["volksstimme.de"]]))
})

test_that("an articles run works end to end: gate, chunk, claim, requests, buffer, upload, statuses", {
  skip_if_no_test_db()
  skip_if_not_installed("webfakes")
  app <- webfakes::new_app()
  # the server runs in another R process: the page text is written into the handler itself
  app$get("/a1", eval(bquote(function(req, res) res$send(.(article_page)))))
  app$get("/a2", function(req, res) res$set_status(404L)$send("not found"))
  app$get("/a3", function(req, res) res$set_status(503L)$send("busy"))
  app$get("/a4", eval(bquote(function(req, res) res$send(.(bot_page)))))
  web <- webfakes::local_app_process(app)

  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  config_sync(con)
  out <- test_query(con, "SELECT outlet_id FROM config.outlets WHERE domain = 'spiegel.de'")$outlet_id
  sm  <- test_query(con, "SELECT sitemap_id FROM config.sitemaps WHERE outlet_id = $1 AND status = 'active' LIMIT 1", out)$sitemap_id
  lrun <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, finished_at, window_from, window_to, started_by)
                           VALUES ('links', 'done', now(), now(), '2025-01-01', '2025-02-23', 'test') RETURNING run_id")$run_id
  crawl <- test_query(con, "INSERT INTO links.sitemap_crawls (run_id, sitemap_id, status, started_at, finished_at)
                            VALUES ($1, $2, 'fully_processed', now(), now()) RETURNING crawl_id", lrun, sm)$crawl_id
  node <- test_query(con, "INSERT INTO links.sitemap_nodes (crawl_id, url, root_tag, processing_status, range_check, first_seen_at)
                           VALUES ($1, 'https://www.spiegel.de/sitemap.xml', 'urlset', 'scraped', 'in_range', now()) RETURNING node_id", crawl)$node_id
  urls <- web$url(paste0("/a", 1:4))
  for (u in urls) {
    l <- test_query(con, "INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at)
                          VALUES ($1, $2, $3, now(), $3, now()) RETURNING link_id", u, out, lrun)$link_id
    test_exec(con, "INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, lastmod_raw, lastmod_date, seen_at)
                    VALUES ($1, $2, $3, $4, '2025-01-10', '2025-01-10', now())", l, lrun, node, u)
  }
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  vpn <- function(...) list(ok = TRUE, ip = "198.51.100.20", org = "AS64500 Test VPN", country = "NL", latency_ms = 1L, error = NA)

  plan <- articles_run(con, as.Date("2025-01-01"), as.Date("2025-02-23"), outlets = "spiegel.de", size = 10, dry_run = TRUE)
  expect_equal(plan$chunk, 4)
  res <- articles_run(con, as.Date("2025-01-01"), as.Date("2025-02-23"), outlets = "spiegel.de", size = 10, sleep = 0,
                      lookup = vpn, spool_dir = file.path(tempdir(), "spool_e2e"), raw_root_dir = file.path(tempdir(), "raw_e2e"),
                      started_by = "test")
  expect_equal(res$status, "done")
  expect_equal(res$summary$requests, 4L)
  st <- test_query(con, "SELECT url, status, attempts FROM links.links WHERE outlet_id = $1 ORDER BY url", out)
  expect_equal(st$status, c("done", "error", "retry", "retry"))
  art <- test_query(con, "SELECT headline, paywall, parser_version_id IS NOT NULL AS versioned FROM articles.articles WHERE run_id = $1", res$run_id)
  expect_equal(art$headline, "Eine Überschrift"); expect_true(art$versioned)
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.raw_files WHERE run_id = $1", res$run_id)$n, 2)   # the two 200 pages
  expect_equal(test_query(con, "SELECT result FROM ops.identity_checks WHERE run_id = $1", res$run_id)$result, "ok")
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.run_links WHERE run_id = $1 AND released_at IS NULL", res$run_id)$n, 0)
  expect_equal(test_query(con, "SELECT status FROM ops.runs WHERE run_id = $1", res$run_id)$status, "done")
  rep <- run_report(con, res$run_id)                                   # AUTO-2
  expect_equal(rep$domain, "spiegel.de"); expect_equal(rep$requests, 4); expect_equal(rep$articles, 1); expect_equal(rep$retries, 2)
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)

  # the gate refuses the home network: no request is sent, the run fails with the reason
  home <- function(...) list(ok = TRUE, ip = "203.0.113.50", org = "AS3320 Deutsche Telekom AG", country = "DE", latency_ms = 1L, error = NA)
  test_exec(con, "UPDATE links.links SET status = status WHERE outlet_id = $1", out)
  res2 <- articles_run(con, as.Date("2025-01-01"), as.Date("2025-02-23"), outlets = "spiegel.de", size = 10, lookup = home,
                       spool_dir = file.path(tempdir(), "spool_e2e"), raw_root_dir = file.path(tempdir(), "raw_e2e"), started_by = "test")
  expect_equal(res2$status, "failed")
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1", res2$run_id)$n, 0)
  expect_match(test_query(con, "SELECT error_message FROM ops.runs WHERE run_id = $1", res2$run_id)$error_message, "refused_home")
})

test_that("block defence: rotation after identical errors, outlet stopped, early stop, untouched links stay eligible", {
  skip_if_no_test_db()
  skip_if_not_installed("webfakes")
  app <- webfakes::new_app()
  app$get(webfakes::new_regexp("^/z[0-9]+$"), function(req, res) res$set_status(503L)$send("busy"))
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
  for (u in web$url(paste0("/z", 1:15))) {
    l <- test_query(con, "INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at)
                          VALUES ($1, $2, $3, now(), $3, now()) RETURNING link_id", u, out, lrun)$link_id
    test_exec(con, "INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, lastmod_raw, lastmod_date, seen_at)
                    VALUES ($1, $2, $3, $4, '2025-01-10', '2025-01-10', now())", l, lrun, node, u)
  }
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  vpn <- function(...) list(ok = TRUE, ip = "198.51.100.21", org = "AS64500 Test VPN", country = "NL", latency_ms = 1L, error = NA)

  # level 1: rotate after 3 identical retry errors; requests 1-3, rotate, 4-6, rotate, 7-9, rotate, 10 -> 3 kills -> early stop
  res <- articles_run(con, as.Date("2025-01-01"), as.Date("2025-02-23"), outlets = "zeit.de", size = 15, level = 1, sleep = 0,
                      lookup = vpn, spool_dir = file.path(tempdir(), "spool_block"), raw_root_dir = file.path(tempdir(), "raw_block"),
                      started_by = "test")
  expect_equal(res$status, "done")
  expect_true(res$summary$early_stop)
  expect_equal(res$summary$requests, 10L)
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.blocks WHERE run_id = $1 AND kind = 'session_killed'", res$run_id)$n, 3)
  expect_equal(test_query(con, "SELECT count(DISTINCT session_id) AS n FROM ops.requests WHERE run_id = $1", res$run_id)$n, 4)
  st <- test_query(con, "SELECT status, count(*) AS n FROM links.links WHERE outlet_id = $1 GROUP BY status ORDER BY status", out)
  expect_equal(st$status, c("pending", "retry")); expect_equal(st$n, c(5, 10))
  rl <- test_query(con, "SELECT result_status, count(*) AS n FROM ops.run_links WHERE run_id = $1 GROUP BY 1 ORDER BY 1", res$run_id)
  expect_equal(rl$result_status, c("retry", "skipped")); expect_equal(rl$n, c(10, 5))
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.run_events WHERE run_id = $1 AND kind = 'early_stop'", res$run_id)$n, 1)
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})

test_that("an outage waits for the connection, does not count against the outlet, and a reconnect is followed (CORE-7)", {
  skip_if_no_test_db()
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
  for (u in paste0("http://127.0.0.1:9/n", 1:6)) {                # nothing listens there: no answer at all, like a lost connection
    l <- test_query(con, "INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at)
                          VALUES ($1, $2, $3, now(), $3, now()) RETURNING link_id", u, out, lrun)$link_id
    test_exec(con, "INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, lastmod_raw, lastmod_date, seen_at)
                    VALUES ($1, $2, $3, $4, '2025-01-10', '2025-01-10', now())", l, lrun, node, u)
  }
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  calls <- 0L
  vpn <- function(...) {                                          # gate: A; after 3 failures: gone once, then back as B (same provider)
    calls <<- calls + 1L
    if (calls == 2L) return(list(ok = FALSE, ip = NA, org = NA, country = NA, latency_ms = 1L, error = "offline"))
    list(ok = TRUE, ip = if (calls == 1L) "198.51.100.21" else "198.51.100.22", org = "AS64500 Test VPN", country = "NL",
         latency_ms = 1L, error = NA)
  }
  s <- config_read_settings()
  s$articles$network <- list(check_after_failures = 5L, wait_minutes = 1, wait_poll_seconds = 0)
  s$identity$adopt_same_provider <- TRUE

  # level 1 (3 identical errors kill a session): the check comes after 3 answerless requests, before any kill
  res <- articles_run(con, as.Date("2025-01-01"), as.Date("2025-02-23"), outlets = "zeit.de", size = 6, level = 1, sleep = 0,
                      lookup = vpn, spool_dir = file.path(tempdir(), "spool_outage"), raw_root_dir = file.path(tempdir(), "raw_outage"),
                      started_by = "test", settings = s)
  expect_equal(res$status, "done")
  expect_equal(res$summary$requests, 6L)
  expect_false(res$summary$early_stop)
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.blocks WHERE run_id = $1", res$run_id)$n, 0)   # no false blocks
  ev <- test_query(con, "SELECT kind FROM ops.run_events WHERE run_id = $1 AND kind IN ('network_lost', 'network_back', 'identity_changed')
                         ORDER BY event_id", res$run_id)$kind
  expect_equal(ev, c("network_lost", "network_back", "identity_changed"))
  ip <- test_query(con, "SELECT host(i.ip_address) AS ip FROM ops.requests r JOIN ops.identities i USING (identity_id)
                         WHERE r.run_id = $1 ORDER BY r.local_seq", res$run_id)$ip
  expect_equal(ip, rep(c("198.51.100.21", "198.51.100.22"), each = 3))   # each request with the address it was sent from
  expect_true("ok_changed" %in% test_query(con, "SELECT result FROM ops.identity_checks WHERE run_id = $1", res$run_id)$result)
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})

test_that("the rule files have no unparsable selectors (A-29)", {
  expect_equal(nrow(articles_load_rules()$broken_selectors), 0)
})
