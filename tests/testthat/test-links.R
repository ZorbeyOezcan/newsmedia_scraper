# Tests for the links stage (old Phase 2): date checks, link extraction, and
# whole runs against a local test server that plays sitemaps and the Wayback
# Machine, written to the TEST database. No news site is contacted.

from <- as.Date("2025-01-01"); to <- as.Date("2025-02-23")

test_that("the URL date check follows old step_5_2, quirks included (L-10, Q-05)", {
  chk <- function(u) links_date_check_url(u, from, to)
  expect_equal(chk("https://x.de/sitemap-2025-01.xml")$reason, "in_range")
  expect_equal(chk("https://x.de/sitemap-2024-12.xml")$reason, "out_of_range")
  expect_equal(chk("https://x.de/sitemap-2025.xml")$reason, "in_range")              # year only = whole year
  expect_equal(chk("https://x.de/sitemap-2024.xml")$reason, "out_of_range")
  expect_equal(chk("https://x.de/sitemap.xml")$reason, "no_date")                    # fail-open
  expect_equal(chk("https://x.de/2025-02-28/news.xml")$reason, "in_range")           # month granularity
  expect_equal(chk("https://x.de/s-20250115.xml")$matched_pattern, "ymd_compact")
  expect_equal(chk("https://x.de/s-jan2025.xml")$reason, "in_range")
  expect_equal(chk("https://x.de/s-mar2025.xml")$start_date, as.Date("2025-03-01"))  # Q-05 fixed (the thesis read month 5)
  expect_equal(chk("https://x.de/s-apr2025.xml")$start_date, as.Date("2025-04-01"))  # (the thesis read June)
  expect_equal(chk("https://x.de/s-januar2025.xml")$reason, "in_range")              # German long names (the thesis stopped)
  expect_equal(chk("https://x.de/s-m\u00e4rz2025.xml")$start_date, as.Date("2025-03-01"))
  expect_equal(chk("https://x.de/s-15062025.xml")$start_date, as.Date("2025-06-01")) # compact day-month-year
  expect_equal(chk("https://x.de/s-15132025.xml")$reason, "no_date")                 # Q-06 fixed: no month 13
  expect_equal(chk("https://x.de/2024/2025-01.xml")$start_date, as.Date("2024-01-01"))  # first occurrence wins
})

test_that("the lastmod check keeps undated urlsets (L-11)", {
  expect_equal(links_date_check_lastmods(c("2025-01-10T08:00:00+01:00", "2024-01-01"), from, to)$reason, "in_range")
  expect_equal(links_date_check_lastmods(character(), from, to)$reason, "no_lastmod_found")
  expect_equal(links_date_check_lastmods(c("2025-03-01"), from, to)$decision, "exclude")
})

test_that("link extraction reads every <url> entry on its own, in any namespace (Q-11, Q-12 fixed)", {
  xml <- '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" xmlns:news="http://www.google.com/schemas/sitemap-news/0.9">
    <url><loc>https://a.de/1/</loc><lastmod>2025-01-02T10:00:00Z</lastmod></url>
    <url><loc>
      https://a.de/2</loc></url>
    <url><loc>https://a.de/3</loc><lastmod>2025-01-04</lastmod><news:news><news:publication_date>2025-01-03</news:publication_date></news:news></url>
    <url><loc>/relative</loc></url></urlset>'
  ex <- links_extract_urlset(xml2::read_xml(xml))
  expect_equal(ex$url, c("https://a.de/1", "https://a.de/3"))     # a <loc> starting with whitespace is dropped, as in the thesis
  expect_equal(ex$lastmod_date, as.Date(c("2025-01-02", "2025-01-04")))   # each entry its own date (the thesis shifted them, Q-12)
  expect_equal(ex$publication_date, as.Date(c(NA, "2025-01-03")))
  other_ns <- '<urlset xmlns="http://www.google.com/schemas/sitemap/0.84"><url><loc>https://a.de/x</loc><lastmod>2025-01-05</lastmod></url></urlset>'
  ex2 <- links_extract_urlset(xml2::read_xml(other_ns))
  expect_equal(c(ex2$url, format(ex2$lastmod_date)), c("https://a.de/x", "2025-01-05"))   # another namespace (the thesis read 0 links, Q-11)
  no_ns <- '<urlset><url><loc>https://a.de/y</loc></url><url><lastmod>2025-01-06</lastmod></url></urlset>'
  expect_equal(links_extract_urlset(xml2::read_xml(no_ns))$url, "https://a.de/y")         # no namespace; an entry without <loc> is skipped
})

test_that("live progress counts sitemap files, clean links and outlet states (APP-8)", {
  nodes <- data.frame(
    processing_status = c("scraped", "excluded_by_string", "excluded_by_date", "excluded_by_date", "excluded_by_date",
                          "response_error", "in_progress", "all_child_links_processed"),
    excluded_by = c(NA, "string", "url_date", "pagination_abort", "lastmod", NA, NA, NA),
    root_tag = c("urlset", "unknown", "unknown", "unknown", "urlset", "unknown", "unknown", "sitemapindex"))
  expect_equal(links_progress_files(nodes), c(files = 5, files_done = 4, files_failed = 1))   # 3 never fetched, 1 still to fetch

  st <- links_outlet_state
  expect_equal(st(character(), 0, 0, FALSE, FALSE, "crawl"), "skipped")
  expect_equal(st("excluded_at_input", 0, 0, FALSE, FALSE, "crawl"), "skipped")
  expect_equal(st("in_progress", 0, 0, FALSE, FALSE, "crawl"), "waiting")
  expect_equal(st("in_progress", 3, 0, TRUE, FALSE, "crawl"), "crawling")
  expect_equal(st("fully_processed", 3, 0, TRUE, TRUE, "crawl"), "wayback")           # the Wayback steps can still reopen it
  expect_equal(st("in_progress", 3, 0, TRUE, FALSE, "wayback_recheck"), "wayback")    # reopened by the backfill
  expect_equal(st(c("fully_processed", "excluded_at_input"), 3, 0, TRUE, FALSE, "second_crawl"), "done")
  expect_equal(st("partially_processed_and_moved_to_retry", 3, 1, TRUE, FALSE, "finished"), "done_errors")
  expect_equal(st(c("total_error", "fully_processed"), 3, 0, TRUE, FALSE, "finished"), "failed")

  ctx <- new.env()
  ctx$window_from <- as.Date("2025-01-01"); ctx$window_to <- as.Date("2025-01-31")
  rules <- list(exact_urls = "https://www.zeit.de/x", special_rules = list(),
                path_rules = list(list(domain = "zeit.de", paths = list("thema/"))))
  links_progress_init(ctx, data.frame(domain = c("zeit.de", "taz.de")), wayback = TRUE, rules = rules)
  ex <- data.frame(url = paste0("https://www.zeit.de/", c("a", "thema/b", "x", "old", "u")),
                   lastmod_date = as.Date(c("2025-01-05", "2025-01-06", "2025-01-07", "2024-12-01", NA)),
                   publication_date = as.Date(rep(NA, 5)))
  expect_equal(links_count_found(ctx, "zeit.de", ex), 4)       # "old" is outside the window; undated "u" counts (fail-open, L-34)
  expect_equal(links_count_found(ctx, "zeit.de", ex), 0)       # each URL counts once per outlet
  ex2 <- data.frame(url = "https://www.zeit.de/old", lastmod_date = as.Date("2024-12-01"), publication_date = as.Date("2025-01-20"))
  expect_equal(links_count_found(ctx, "zeit.de", ex2), 1)      # the publication date wins over lastmod (sitemap_date)
  ex3 <- data.frame(url = "https://www.zeit.de/edited", lastmod_date = as.Date("2026-03-01"), publication_date = as.Date(NA))
  expect_equal(links_count_found(ctx, "zeit.de", ex3), 0)      # dated after the window in a file without a date ...
  expect_equal(links_count_found(ctx, "zeit.de", ex3, as.Date(c("2025-01-01", "2025-01-31"))), 1)   # ... or in January's file: edited later
  expect_true(links_file_edited_later(as.Date(c("2025-01-01", "2025-01-31")), as.Date(c("2025-06-01", "2026-03-01")),
                                      as.Date("2025-01-01"), as.Date("2025-03-31")))
  expect_false(links_file_edited_later(as.Date(c("2025-01-01", "2025-01-31")), as.Date("2025-03-01"),     # still inside the window
                                       as.Date("2025-01-01"), as.Date("2025-03-31")))
  expect_false(links_file_edited_later(as.Date(c("2025-05-01", "2025-05-31")), as.Date("2026-03-01"),     # the file is not of the window
                                       as.Date("2025-01-01"), as.Date("2025-03-31")))
  expect_false(links_file_edited_later(as.Date(c(NA, NA)), as.Date("2026-03-01"), as.Date("2025-01-01"), as.Date("2025-03-31")))
  p <- links_progress(ctx)
  z <- p$outlets[p$outlets$domain == "zeit.de", ]
  expect_equal(c(z$links_window, z$links_clean), c(6, 4))      # thema/ (path rule) and /x (exact URL) are not clean
  expect_equal(p$outlets$state[p$outlets$domain == "taz.de"], "skipped")   # planned, but no crawl (e.g. busy in another run)
  expect_equal(p$phase, "crawl")
})

# ---- a whole links run against a local test server -------------------------------
links_test_app <- function() {
  app <- webfakes::new_app()
  app$locals$broken <- 0L
  base <- function(req) paste0("http://", req$get_header("Host"))
  us <- function(entries) paste0('<?xml version="1.0"?><urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" ',
                                 'xmlns:news="http://www.google.com/schemas/sitemap-news/0.9">', entries, '</urlset>')
  u <- function(loc, lastmod = NULL) paste0("<url><loc>", loc, "</loc>", if (!is.null(lastmod)) paste0("<lastmod>", lastmod, "</lastmod>"), "</url>")
  idx <- function(b, files) paste0('<?xml version="1.0"?><sitemapindex xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
                                   paste0("<sitemap><loc>", b, "/", files, "</loc></sitemap>", collapse = ""), "</sitemapindex>")
  xml <- function(res, body) res$set_type("application/xml")$send(body)
  app$get("/sitemap.xml", function(req, res) xml(res, idx(base(req), c("news-2025-01.xml", "news-2024-06.xml", "video-sitemap.xml",
    paste0("archive-", 1:6, ".xml"), "broken.xml", "bad.xml", "undated.xml", "late.xml", "edited-2025-01.xml"))))
  app$get("/news-2025-01.xml", function(req, res) xml(res, us(paste0(
    '<url><loc>https://www.zeit.de/politik/a1</loc><lastmod>2025-01-10</lastmod><news:news><news:publication_date>2025-01-09</news:publication_date></news:news></url>',
    u("https://www.zeit.de/politik/a2/", "2025-01-20T10:00:00+01:00")))))
  for (k in 1:6) local({
    kk <- k
    app$get(paste0("/archive-", kk, ".xml"), function(req, res) xml(res, us(paste0(
      "<url><loc>https://www.zeit.de/archiv/", kk, "</loc><lastmod>2023-0", 7 - kk, "-01</lastmod></url>"))))
  })
  app$get("/broken.xml", function(req, res) {
    res$app$locals$broken <- res$app$locals$broken + 1L
    if (res$app$locals$broken == 1L) return(res$set_status(503L)$send("busy"))
    xml(res, paste0('<?xml version="1.0"?><urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"><url><loc>https://www.zeit.de/politik/retry1</loc><lastmod>2025-02-01</lastmod></url></urlset>'))
  })
  app$get("/bad.xml", function(req, res) xml(res, "<urlset><url>"))
  app$get("/undated.xml", function(req, res) xml(res, us("<url><loc>https://www.zeit.de/politik/u1</loc></url>")))
  app$get("/late.xml", function(req, res) xml(res, us("<url><loc>https://www.zeit.de/politik/late1</loc><lastmod>2025-03-10</lastmod></url>")))
  # January's own file, its article edited after the window (LINKS-11): kept, the link counts for the window
  app$get("/edited-2025-01.xml", function(req, res) xml(res, us("<url><loc>https://www.zeit.de/politik/edited1</loc><lastmod>2026-03-01</lastmod></url>")))
  app$get("/old-2025-01.xml", function(req, res) xml(res, us("<url><loc>https://www.zeit.de/politik/old1</loc><lastmod>2025-01-05</lastmod></url>")))
  app$locals$cdx429 <- FALSE
  app$get("/toggle-429", function(req, res) { res$app$locals$cdx429 <- TRUE; res$send("ok") })   # next late.xml lookup: 429 once
  app$get("/cdx/search/cdx", function(req, res) {
    q <- req$query$url
    if (isTRUE(res$app$locals$cdx429) && grepl("/late\\.xml$", q)) {
      res$app$locals$cdx429 <- FALSE
      return(res$set_status(429L)$send("Too Many Requests"))
    }
    d <- function(x) strrep(x, 32)
    # sitemap.xml: two archived versions in the Wayback window with the same content (read once, LINKS-18)
    body <- if (grepl("/sitemap\\.xml$", q)) sprintf('[["timestamp","digest"],["20250115000000","%s"],["20250120000000","%s"],["20240101000000","%s"]]',
                                                    d("A"), d("A"), d("B"))
            else if (grepl("/late\\.xml$", q)) '[["timestamp"],["20250220000000"]]'
            else if (grepl("/news-2025-01\\.xml$", q)) sprintf('[["timestamp","digest"],["20250130000000","%s"]]', d("C"))
            else "[]"
    res$set_type("application/json")$send(body)
  })
  app$get(webfakes::new_regexp("^/web/"), function(req, res) {
    target <- sub("^/web/[0-9]{14}id_/", "", req$path)
    b <- paste0("http://", req$get_header("Host"))
    if (grepl("/sitemap\\.xml$", target)) return(xml(res, idx(b, c("old-2025-01.xml", "news-2025-01.xml"))))
    if (grepl("/late\\.xml$", target)) return(xml(res, us("<url><loc>https://www.zeit.de/politik/late1</loc><lastmod>2025-02-01</lastmod></url>")))
    # January's file as archived then: it still listed an article the outlet took out later (recovery, LINKS-19)
    if (grepl("/news-2025-01\\.xml$", target)) return(xml(res, us(paste0(u("https://www.zeit.de/politik/a1", "2025-01-10"),
                                                                         u("https://www.zeit.de/politik/gone1", "2025-01-25")))))
    res$set_status(404L)$send("no snapshot")
  })
  app
}

test_that("a links run crawls, filters, backfills from the Wayback Machine and stores every decision", {
  skip_if_no_test_db()
  skip_if_not_installed("webfakes")
  web <- webfakes::local_app_process(links_test_app(), port = 47811)
  base <- sub("/$", "", web$url("/"))
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  config_sync(con)
  zeit <- test_query(con, "SELECT outlet_id FROM config.outlets WHERE domain = 'zeit.de'")$outlet_id
  sm_urls <- c(paste0(base, "/sitemap.xml"), paste0(base, "/video/sitemap.xml"))
  for (u in sm_urls) test_exec(con, "INSERT INTO config.sitemaps (outlet_id, url, status, source) VALUES ($1, $2, 'active', 'manual')", zeit, u)
  s <- config_read_settings()
  s$links$wayback$base_url <- base; s$links$wayback$cdx_pause_seconds <- 0; s$links$wayback$min_interval_seconds <- 0
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  vpn <- function(...) list(ok = TRUE, ip = "198.51.100.30", org = "AS64500 Test VPN", country = "NL", latency_ms = 1L, error = NA)
  args <- list(con = con, window_from = from, window_to = to, outlets = "zeit.de", sitemaps = sm_urls, settings = s, lookup = vpn,
               spool_dir = file.path(tempdir(), "spool_links"), raw_root_dir = file.path(tempdir(), "raw_links"), started_by = "test",
               wayback = TRUE)                                   # the thesis way: Wayback steps inside the run (WB-2: not the default)

  plan <- do.call(links_run, c(args, dry_run = TRUE))
  expect_equal(plan$crawled, 1); expect_equal(plan$excluded$excluded, "input_string")

  res <- do.call(links_run, args)
  expect_equal(res$status, "done")
  expect_equal(res$summary$requests, 19L)       # 13 in the first pass (3 of them probes), 5 Wayback, 1 in the second crawl
  # (sitemap.xml has two archived versions in the window with the same digest: fetched once, LINKS-18)
  cr <- test_query(con, "SELECT status, request_count FROM links.sitemap_crawls WHERE run_id = $1 ORDER BY status", res$run_id)
  expect_equal(cr$status, c("excluded_at_input", "partially_processed_and_moved_to_retry"))
  nd <- test_query(con, "SELECT regexp_replace(n.url, '^.*/', '') AS f, processing_status, excluded_by, pagination_group_status, source
                         FROM links.sitemap_nodes n JOIN links.sitemap_crawls c USING (crawl_id) WHERE c.run_id = $1", res$run_id)
  st <- setNames(nd$processing_status, nd$f)
  expect_equal(unname(st[c("news-2025-01.xml", "undated.xml", "late.xml", "old-2025-01.xml", "edited-2025-01.xml")]), rep("scraped", 5))
  # January's file whose only article was edited after the window: kept (LINKS-11), still re-checked in the Wayback Machine
  expect_equal(test_query(con, "SELECT range_check FROM links.sitemap_nodes n JOIN links.sitemap_crawls c USING (crawl_id)
                                WHERE c.run_id = $1 AND n.url LIKE '%/edited-2025-01.xml'", res$run_id)$range_check, "out_of_range")
  expect_equal(unname(st["news-2024-06.xml"]), "excluded_by_date")
  expect_equal(unname(st["video-sitemap.xml"]), "excluded_by_string")
  expect_equal(unname(st[c("broken.xml", "bad.xml")]), c("response_error", "xml_error"))
  expect_equal(nd$pagination_group_status[nd$f %in% paste0("archive-", 1:3, ".xml")], rep("date_before_range", 3))
  expect_equal(nd$pagination_group_status[nd$f %in% paste0("archive-", 4:6, ".xml")], rep("aborted", 3))
  expect_equal(nd$source[nd$f == "old-2025-01.xml"], "wayback_index")
  expect_equal(nd$source[nd$f == "late.xml"], "wayback_recheck")
  expect_equal(nd$processing_status[nd$f == "sitemap.xml" & nd$processing_status != "excluded_by_string"], "all_processed_some_errors")
  lk <- test_query(con, "SELECT url, lastmod_latest, publication_date FROM links.links WHERE first_seen_run_id = $1 ORDER BY url", res$run_id)
  expect_equal(lk$url, paste0("https://www.zeit.de/politik/", c("a1", "a2", "edited1", "late1", "old1", "u1")))
  expect_equal(lk$publication_date[1], as.Date("2025-01-09"))
  expect_equal(test_query(con, "SELECT count(*) AS n FROM links.link_sightings WHERE run_id = $1", res$run_id)$n, 6)
  rq <- test_query(con, "SELECT route, count(*) AS n FROM ops.requests WHERE run_id = $1 GROUP BY route ORDER BY route", res$run_id)
  expect_equal(rq$n[rq$route == "retry"], 2)       # broken.xml (503) and, since Q-09 was fixed, bad.xml (broken XML)
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1 AND identity_id IS NULL", res$run_id)$n, 0)
  expect_gt(test_query(con, "SELECT count(*) AS n FROM links.sitemap_nodes n JOIN links.sitemap_crawls c USING (crawl_id)
                             WHERE c.run_id = $1 AND xml_file_id IS NOT NULL", res$run_id)$n, 8)
  pop <- test_query(con, "SELECT count(*) AS n FROM links.population('2025-01-01', '2025-02-23', NULL)")$n
  expect_equal(pop, 6)                        # every link is in the window, undated (u1) or edited later in a file of it (edited1)
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)

  # live progress (APP-8): the final per-outlet progress stays with the run
  pg <- jsonlite::fromJSON(test_query(con, "SELECT progress::text AS p FROM ops.runs WHERE run_id = $1", res$run_id)$p)
  expect_equal(pg$phase, "finished")
  expect_true(pg$wayback)
  expect_equal(c(pg$crawls_done, pg$crawls, pg$requests), c(2, 2, 19))
  z <- pg$outlets[pg$outlets$domain == "zeit.de", ]
  expect_equal(z$state, "done_errors")                      # broken.xml (503, moved to retry) and bad.xml failed
  expect_equal(c(z$sitemaps, z$sitemaps_done), c(2, 2))     # one crawled, one excluded at input
  expect_equal(c(z$files, z$files_done, z$files_failed), c(11, 11, 2))
  expect_equal(c(z$links_window, z$links_clean), c(pop, pop))   # same rule as links.population(); no exclusion rule hits

  # completeness (LINKS-8): judged when the run ends; the test database has no earlier window
  ck <- test_query(con, "SELECT verdict, reasons::text AS reasons, files_failed, sitemaps_retry, wayback_lookups, wayback_failed
                         FROM dashboard.links_completeness WHERE run_id = $1", res$run_id)
  expect_equal(ck$verdict, "incomplete")
  expect_equal(ck$reasons, "{files_failed,retry_open}")      # broken.xml (503, retry) and bad.xml (XML error)
  expect_equal(c(ck$files_failed, ck$sitemaps_retry, ck$wayback_failed), c(2, 1, 0))
  expect_gt(ck$wayback_lookups, 0)
  expect_equal(res$summary$completeness$incomplete, 1L)

  # retry pass after a VPN change (old 03): only the block-type failure, with the retry user agents
  res2 <- do.call(links_run, modifyList(args, list(retry_of = res$run_id, sitemaps = sm_urls[1])))
  expect_equal(res2$status, "done")
  expect_equal(res2$summary$requests, 2L)          # broken.xml and bad.xml get their second try (Q-09 fixed)
  expect_equal(test_query(con, "SELECT status FROM links.sitemap_crawls WHERE run_id = $1", res2$run_id)$status, "fully_processed")
  expect_equal(test_query(con, "SELECT count(*) AS n FROM links.links WHERE url = 'https://www.zeit.de/politik/retry1'")$n, 1)
  pg2 <- jsonlite::fromJSON(test_query(con, "SELECT progress::text AS p FROM ops.runs WHERE run_id = $1", res2$run_id)$p)
  expect_false(pg2$wayback)                                 # a retry pass does no Wayback steps
  expect_equal(pg2$outlets$state, "done_errors")                       # bad.xml is still broken after its second try
  expect_equal(c(pg2$outlets$files, pg2$outlets$files_done, pg2$outlets$files_failed, pg2$outlets$links_window), c(2, 2, 1, 1))
  expect_equal(test_query(con, "SELECT kind FROM ops.run_events WHERE run_id = $1 AND kind = 'vpn_not_changed'", res2$run_id)$kind,
               "vpn_not_changed")
  expect_equal(unique(test_query(con, "SELECT u.pool FROM ops.requests r JOIN config.user_agents u USING (user_agent_id) WHERE r.run_id = $1",
                                 res2$run_id)$pool), "links_retry")
  # the retry pass re-judged the main run: broken.xml came through, bad.xml is still broken after its second try (Q-09)
  ck2 <- test_query(con, "SELECT verdict, reasons::text AS reasons, files_failed, sitemaps_retry, checked_by_run_id
                          FROM dashboard.links_completeness WHERE run_id = $1", res$run_id)
  expect_equal(ck2$checked_by_run_id, res2$run_id)
  expect_equal(ck2$reasons, "{files_failed}")
  expect_equal(c(ck2$files_failed, ck2$sitemaps_retry), c(1, 0))
  expect_equal(res2$summary$completeness$run_id, res$run_id)
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})

test_that("a Wayback pass does the lookups a run left open, and the run's completeness counts it (LINKS-18, LINKS-19)", {
  skip_if_no_test_db()
  skip_if_not_installed("webfakes")
  web <- webfakes::local_app_process(links_test_app(), port = 47812)
  base <- sub("/$", "", web$url("/"))
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  config_sync(con)
  zeit <- test_query(con, "SELECT outlet_id FROM config.outlets WHERE domain = 'zeit.de'")$outlet_id
  sm_url <- paste0(base, "/sitemap.xml")
  test_exec(con, "INSERT INTO config.sitemaps (outlet_id, url, status, source) VALUES ($1, $2, 'active', 'manual')", zeit, sm_url)
  s <- config_read_settings()
  s$links$wayback$base_url <- base; s$links$wayback$cdx_pause_seconds <- 0; s$links$wayback$min_interval_seconds <- 0
  s$links$wayback$rate_limit_wait_seconds <- 0.01
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  vpn <- function(...) list(ok = TRUE, ip = "198.51.100.30", org = "AS64500 Test VPN", country = "NL", latency_ms = 1L, error = NA)
  args <- list(con = con, outlets = "zeit.de", settings = s, lookup = vpn, spool_dir = file.path(tempdir(), "spool_wb"),
               raw_root_dir = file.path(tempdir(), "raw_wb"), started_by = "test")

  # a main run without the Wayback steps, crawled long after its window (2025): the rule requires the
  # Wayback run (WB-1, late crawl), so its open lookups keep the newspaper from counting as collected
  main <- do.call(links_run, c(args, list(window_from = from, window_to = to, wayback = FALSE)))
  expect_equal(main$status, "done")
  ck0 <- test_query(con, "SELECT verdict, reasons::text AS r, wayback_due FROM dashboard.links_completeness WHERE run_id = $1",
                    main$run_id)
  expect_match(ck0$r, "wayback_required")
  expect_true(ck0$wayback_due)
  expect_error(do.call(links_run, c(args, list(wayback_of = main$run_id, window_from = as.Date("2025-01-02")))), "window of its run")
  expect_error(do.call(links_run, c(args, list(retry_of = main$run_id, wayback_of = main$run_id))), "either a retry pass")

  plan <- do.call(links_run, c(args, list(wayback_of = main$run_id, dry_run = TRUE)))
  expect_equal(plan$pass, "wayback")
  expect_equal(plan$lookups, 3L)                 # sitemap.xml (backfill), late.xml and edited-2025-01.xml (re-check)

  httr2::req_perform(httr2::request(paste0(base, "/toggle-429")))   # the first late.xml lookup gets 429, waited out
  wb <- do.call(links_run, c(args, list(wayback_of = main$run_id)))
  expect_equal(wb$status, "done")
  r <- test_query(con, "SELECT parent_run_id, window_from, parameters->>'pass' AS pass, label FROM ops.runs WHERE run_id = $1", wb$run_id)
  expect_equal(c(r$parent_run_id, r$pass), c(main$run_id, "wayback"))
  expect_equal(r$window_from, from)
  expect_match(r$label, "Wayback pass")
  expect_equal(test_query(con, "SELECT DISTINCT pass FROM links.sitemap_crawls WHERE run_id = $1", wb$run_id)$pass, "wayback")
  # 3 CDX calls + one 429 before the second, 2 archived versions, 1 live fetch of what the backfill added
  expect_equal(wb$summary$requests, 7L)
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1 AND status_code = 429", wb$run_id)$n, 1)
  expect_equal(test_query(con, "SELECT kind FROM ops.run_events WHERE run_id = $1 AND kind = 'wayback_rate_limited'", wb$run_id)$kind,
               "wayback_rate_limited")
  nd <- test_query(con, "SELECT regexp_replace(n.url, '^.*/', '') AS f, processing_status, source
                         FROM links.sitemap_nodes n JOIN links.sitemap_crawls c USING (crawl_id) WHERE c.run_id = $1", wb$run_id)
  expect_setequal(nd$f, c("sitemap.xml", "late.xml", "edited-2025-01.xml", "old-2025-01.xml"))   # only what the pass worked on
  expect_equal(nd$source[nd$f == "old-2025-01.xml"], "wayback_index")
  expect_equal(nd$processing_status[nd$f == "old-2025-01.xml"], "scraped")
  expect_equal(nd$source[nd$f == "late.xml"], "wayback_recheck")
  lk <- test_query(con, "SELECT url FROM links.links WHERE first_seen_run_id = $1 ORDER BY url", wb$run_id)$url
  expect_equal(lk, paste0("https://www.zeit.de/politik/", c("late1", "old1")))
  # the main run is judged again, with the pass: every lookup done, the Wayback steps no longer missing
  ck <- test_query(con, "SELECT verdict, reasons::text AS r, warnings::text AS w, wayback_due, wayback_lookups, wayback_failed,
                                links_window, checked_by_run_id
                         FROM dashboard.links_completeness WHERE run_id = $1", main$run_id)
  expect_equal(ck$checked_by_run_id, wb$run_id)
  expect_equal(c(ck$wayback_lookups, ck$wayback_failed), c(3, 0))
  expect_false(grepl("wayback", paste(ck$r, ck$w)))
  expect_false(ck$wayback_due)
  expect_equal(ck$links_window, 6)               # a1, a2, u1, edited1 (main) + late1, old1 (pass)
  expect_true(all(test_query(con, "SELECT done FROM links.wayback_lookups($1)", main$run_id)$done))
  expect_error(do.call(links_run, c(args, list(wayback_of = main$run_id))), "no open Wayback lookups")
  expect_false(wb$run_id %in% links_crawled_windows(con)$run_id)        # a pass is no window of its own

  # recovery (--all-files): the archived January file still lists an article taken out since
  rc <- do.call(links_run, c(args, list(wayback_of = main$run_id, all_files = TRUE)))
  expect_equal(rc$status, "done")
  expect_match(test_query(con, "SELECT label FROM ops.runs WHERE run_id = $1", rc$run_id)$label, "Wayback recovery")
  expect_equal(test_query(con, "SELECT url FROM links.links WHERE first_seen_run_id = $1", rc$run_id)$url, "https://www.zeit.de/politik/gone1")
  ck2 <- test_query(con, "SELECT links_window, wayback_failed FROM dashboard.links_completeness WHERE run_id = $1", main$run_id)
  expect_equal(c(ck2$links_window, ck2$wayback_failed), c(7, 0))
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})

test_that("a sitemap run reads only the live sitemaps; a Wayback run for a window does the rest (WB-2, WB-3)", {
  skip_if_no_test_db()
  skip_if_not_installed("webfakes")
  web <- webfakes::local_app_process(links_test_app(), port = 47813)
  base <- sub("/$", "", web$url("/"))
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  config_sync(con)
  zeit <- test_query(con, "SELECT outlet_id FROM config.outlets WHERE domain = 'zeit.de'")$outlet_id
  test_exec(con, "INSERT INTO config.sitemaps (outlet_id, url, status, source) VALUES ($1, $2, 'active', 'manual')",
            zeit, paste0(base, "/sitemap.xml"))
  s <- config_read_settings()
  s$links$wayback$base_url <- base; s$links$wayback$cdx_pause_seconds <- 0; s$links$wayback$min_interval_seconds <- 0
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  vpn <- function(...) list(ok = TRUE, ip = "198.51.100.30", org = "AS64500 Test VPN", country = "NL", latency_ms = 1L, error = NA)
  args <- list(con = con, settings = s, lookup = vpn, spool_dir = file.path(tempdir(), "spool_wb3"),
               raw_root_dir = file.path(tempdir(), "raw_wb3"), started_by = "test")

  # the default (links.wayback.in_sitemap_runs: false): not a single Wayback request, no Wayback phase
  expect_false(isTRUE(s$links$wayback$in_sitemap_runs))
  main <- do.call(links_run, c(args, list(window_from = from, window_to = to, outlets = "zeit.de")))
  expect_equal(main$status, "done")
  r <- test_query(con, "SELECT parameters->>'wayback' AS wb, progress->>'wayback' AS pwb, progress->>'phase' AS phase
                        FROM ops.runs WHERE run_id = $1", main$run_id)
  expect_equal(c(r$wb, r$pwb, r$phase), c("false", "false", "finished"))
  wb_req <- test_query(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1 AND (url LIKE '%/cdx/%' OR url ~ '/web/[0-9]{14}')",
                       main$run_id)$n
  expect_equal(wb_req, 0)

  # the candidates for a window inside the run's: 3 open lookups (1 index backfill, 2 urlset re-checks), required
  # by the rule because the 2025 window was crawled long after it ended (WB-1); an outlet no run covers
  cand <- links_wayback_candidates(con, as.Date("2025-01-10"), as.Date("2025-01-20"), c("zeit.de", "spiegel.de"), settings = s)
  expect_equal(cand$domain, c("spiegel.de", "zeit.de"))                         # alphabetical
  z <- cand[cand$domain == "zeit.de", ]
  expect_equal(z$run_id, main$run_id)
  expect_equal(c(z$open, z$open_backfill, z$open_recheck, z$open_recovery), c(3, 1, 2, 0))
  expect_true(z$due)
  expect_equal(z$requests, 3 * (1 + s$links$wayback$estimate_versions_per_lookup))
  expect_true(is.na(cand$run_id[cand$domain == "spiegel.de"]))
  expect_equal(links_wayback_candidates(con, from, to, "zeit.de", all_files = TRUE, settings = s)$open_recovery,
               sum(test_query(con, "SELECT NOT done AND kind = 'recovery' AS r FROM links.wayback_lookups($1, true)", main$run_id)$r))

  # one archive.org job at a time: a running Wayback pass (another process) refuses a second one
  busy <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, window_from, window_to, started_by, parameters, label)
                           VALUES ('links', 'running', now(), $1::date, $2::date, 'test', jsonb_build_object('pass', 'wayback'), 'other pass')
                           RETURNING run_id", as.character(from), as.character(to))$run_id
  expect_equal(wayback_busy(con)$run_id, busy)
  dry <- links_wayback_window(con, from, to, "zeit.de", dry_run = TRUE, settings = s)
  expect_equal(length(dry$passes), 0)
  expect_equal(nrow(dry$busy), 1)
  expect_error(do.call(links_wayback_window, c(args, list(window_from = from, window_to = to, outlets = "zeit.de"))),
               "one archive.org job at a time")
  expect_error(do.call(links_run, c(args, list(wayback_of = main$run_id))), "one archive.org job at a time")
  test_exec(con, "UPDATE ops.runs SET status = 'failed', finished_at = now(), error_message = 'test: ended' WHERE run_id = $1", busy)

  # the Wayback run for the window: one pass of the main run, its lookups done, the requirement gone
  res <- do.call(links_wayback_window, c(args, list(window_from = from, window_to = to, outlets = "zeit.de")))
  expect_equal(length(res$passes), 1)
  p1 <- res$passes[[1]]
  expect_equal(p1$status, "done")
  r <- test_query(con, "SELECT parent_run_id, parameters->>'pass' AS pass, label FROM ops.runs WHERE run_id = $1", p1$run_id)
  expect_equal(c(r$parent_run_id, r$pass), c(main$run_id, "wayback"))
  expect_equal(r$label, sprintf("Wayback backfill %s to %s", from, to))
  expect_equal(links_wayback_candidates(con, from, to, "zeit.de", settings = s)$open, 0)
  ck <- test_query(con, "SELECT reasons::text AS r, wayback_due FROM dashboard.links_completeness WHERE run_id = $1", main$run_id)
  expect_false(grepl("wayback", ck$r))
  expect_false(ck$wayback_due)
  expect_equal(length(do.call(links_wayback_window, c(args, list(window_from = from, window_to = to, outlets = "zeit.de")))$passes), 0)
})
