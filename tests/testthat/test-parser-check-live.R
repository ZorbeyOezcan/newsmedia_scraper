# Tests for the live parser test (ART-9): pages fetched from a local test
# server (no news site is contacted), the TEST database only.

live_article_page <- paste0(
  '<html><head><meta name="author" content="Anna Autorin"><title>Titel</title></head><body>',
  '<article aria-label="Eine Überschrift"><time datetime="2025-01-15T10:00:00Z">15.01.2025</time>',
  '<div class="RichText"><p>Erster Absatz.</p><p>Zweiter Absatz.</p></div></article></body></html>')
live_bot_page <- '<html><head><title>Just a moment...</title></head><body><div id="cf-wrapper">checking</div></body></html>'

test_that("live verdicts and per-outlet counts", {
  expect_equal(articles_live_verdict(c(3, 3, 3, 0, NA), c(3, 1, 0, 0, NA)),
               c("ok", "partial", "broken", "not_fetched", NA))
  pages <- data.frame(outlet_id = c(1, 1, 1, 2), fetched = c(TRUE, TRUE, FALSE, TRUE), ok_chosen = c(TRUE, FALSE, FALSE, TRUE),
                      ok_paperboy = c(TRUE, TRUE, NA, NA), ok_thesis = c(FALSE, NA, NA, NA), same_text = c(FALSE, NA, NA, NA),
                      has_thesis = c(TRUE, TRUE, TRUE, FALSE), has_paperboy = c(TRUE, TRUE, TRUE, FALSE))
  s <- articles_live_summary(pages)
  expect_equal(s$live_pages, c(3L, 1L)); expect_equal(s$live_fetched, c(2L, 1L))
  expect_equal(s$live_ok_chosen, c(1L, 1L)); expect_equal(s$live_ok_paperboy, c(2L, NA))
  expect_equal(s$live_ok_thesis, c(0L, NA))
})

test_that("the live check fetches through the gate, records requests and leaves the link queue untouched", {
  skip_if_no_test_db()
  skip_if_not_installed("webfakes")
  app <- webfakes::new_app()
  app$get("/p1", eval(bquote(function(req, res) res$send(.(live_article_page)))))
  app$get("/p2", function(req, res) res$set_status(404L)$send("not found"))
  app$get("/p3", eval(bquote(function(req, res) res$send(.(live_bot_page)))))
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
  for (u in web$url(paste0("/p", 1:3))) {
    l <- test_query(con, "INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at)
                          VALUES ($1, $2, $3, now(), $3, now()) RETURNING link_id", u, out, lrun)$link_id
    test_exec(con, "INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, lastmod_raw, lastmod_date, seen_at)
                    VALUES ($1, $2, $3, $4, '2025-01-10', '2025-01-10', now())", l, lrun, node, u)
  }
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  vpn  <- function(...) list(ok = TRUE, ip = "198.51.100.20", org = "AS64500 Test VPN", country = "NL", latency_ms = 1L, error = NA)
  home <- function(...) list(ok = TRUE, ip = "203.0.113.50", org = "AS3320 Home", country = "DE", latency_ms = 1L, error = NA)
  tmp <- file.path(tempdir(), "live_check")

  # refused gate: the run fails and no request is sent
  refused <- articles_parser_check_run(con, live = TRUE, outlets = "spiegel.de", upstream = FALSE, samples = FALSE,
                                       lookup = home, spool_dir = file.path(tmp, "spool"), raw_root_dir = file.path(tmp, "raw"),
                                       sleep = 0, started_by = "test")
  expect_equal(refused$status, "failed")
  expect_match(refused$error, "refused_home")
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1", refused$run_id)$n, 0)

  res <- articles_parser_check_run(con, live = TRUE, outlets = "spiegel.de", per_outlet = 3, upstream = FALSE, samples = FALSE,
                                   lookup = vpn, spool_dir = file.path(tmp, "spool"), raw_root_dir = file.path(tmp, "raw"),
                                   sleep = 0, started_by = "test")
  expect_equal(res$status, "done")
  pc <- test_query(con, "SELECT live_pages, live_fetched, live_ok_chosen, live_ok_paperboy, details->'live'->>'verdict' AS verdict
                         FROM ops.parser_checks WHERE run_id = $1 AND outlet_id = $2", res$run_id, out)
  expect_equal(pc$live_pages, 3L)     # article, 404, bot page
  expect_equal(pc$live_fetched, 1L)   # only the article page counts as fetched
  expect_equal(pc$live_ok_chosen, 1L)
  expect_equal(pc$live_ok_paperboy, 1L)
  expect_equal(pc$verdict, "ok")
  rq <- test_query(con, "SELECT stage, link_id, route, outcome FROM ops.requests WHERE run_id = $1 ORDER BY outcome", res$run_id)
  expect_equal(nrow(rq), 3)
  expect_true(all(rq$stage == "parser_check" & is.na(rq$link_id) & rq$route == "none"))
  expect_setequal(rq$outcome, c("valid", "http_error_404", "bot_detected"))
  # the queue is untouched: still pending, no attempt counted
  st <- test_query(con, "SELECT status, attempts FROM links.links WHERE outlet_id = $1", out)
  expect_true(all(st$status == "pending" & st$attempts == 0))
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.raw_files WHERE run_id = $1", res$run_id)$n, 2)   # the two 200 pages
  expect_gt(test_query(con, "SELECT count(*) AS n FROM ops.parser_checks WHERE run_id = $1", res$run_id)$n, 40)  # offline rows too
  # the test server's URLs are not on spiegel.de (link_host_not_outlet_domain); nothing else may be flagged
  problems <- test_query(con, "SELECT check_name FROM dashboard.integrity_checks")$check_name
  expect_true(all(problems == "link_host_not_outlet_domain"))
})
