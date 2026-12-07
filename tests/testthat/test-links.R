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
  expect_equal(chk("https://x.de/s-mar2025.xml")$start_date, as.Date("2025-05-01"))  # Q-05 kept: "mar" -> month 5
  expect_equal(chk("https://x.de/s-januar2025.xml")$reason, "no_date")               # impossible month: old code stopped
  expect_equal(chk("https://x.de/2024/2025-01.xml")$start_date, as.Date("2024-01-01"))  # first occurrence wins
})

test_that("the lastmod check keeps undated urlsets (L-11)", {
  expect_equal(links_date_check_lastmods(c("2025-01-10T08:00:00+01:00", "2024-01-01"), from, to)$reason, "in_range")
  expect_equal(links_date_check_lastmods(character(), from, to)$reason, "no_lastmod_found")
  expect_equal(links_date_check_lastmods(c("2025-03-01"), from, to)$decision, "exclude")
})

test_that("link extraction reproduces old 03 Step 6 (fixed namespaces, positional dates; Q-11, Q-12)", {
  xml <- '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9" xmlns:news="http://www.google.com/schemas/sitemap-news/0.9">
    <url><loc>https://a.de/1/</loc><lastmod>2025-01-02T10:00:00Z</lastmod></url>
    <url><loc>
      https://a.de/2</loc></url>
    <url><loc>https://a.de/3</loc><lastmod>2025-01-04</lastmod><news:news><news:publication_date>2025-01-03</news:publication_date></news:news></url>
    <url><loc>/relative</loc></url></urlset>'
  ex <- links_extract_urlset(xml2::read_xml(xml))
  expect_equal(ex$url, c("https://a.de/1", "https://a.de/3"))     # a <loc> starting with whitespace was dropped, as in the thesis
  expect_equal(ex$lastmod_date, as.Date(c("2025-01-02", "2025-01-02")))   # Q-12: the 2nd lastmod is aligned to the 3rd row
  expect_equal(ex$publication_date, as.Date(c("2025-01-03", "2025-01-03")))
  other_ns <- '<urlset xmlns="http://www.google.com/schemas/sitemap/0.84"><url><loc>https://a.de/x</loc></url></urlset>'
  expect_equal(nrow(links_extract_urlset(xml2::read_xml(other_ns))), 0)   # Q-11 kept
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
    paste0("archive-", 1:6, ".xml"), "broken.xml", "bad.xml", "undated.xml", "late.xml"))))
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
  app$get("/old-2025-01.xml", function(req, res) xml(res, us("<url><loc>https://www.zeit.de/politik/old1</loc><lastmod>2025-01-05</lastmod></url>")))
  app$get("/cdx/search/cdx", function(req, res) {
    q <- req$query$url
    body <- if (grepl("/sitemap\\.xml$", q)) '[["timestamp"],["20250115000000"],["20240101000000"]]'
            else if (grepl("/late\\.xml$", q)) '[["timestamp"],["20250220000000"]]' else "[]"
    res$set_type("application/json")$send(body)
  })
  app$get(webfakes::new_regexp("^/web/"), function(req, res) {
    target <- sub("^/web/[0-9]{14}id_/", "", req$path)
    b <- paste0("http://", req$get_header("Host"))
    if (grepl("/sitemap\\.xml$", target)) return(xml(res, idx(b, c("old-2025-01.xml", "news-2025-01.xml"))))
    if (grepl("/late\\.xml$", target)) return(xml(res, us("<url><loc>https://www.zeit.de/politik/late1</loc><lastmod>2025-02-01</lastmod></url>")))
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
  s$links$wayback$base_url <- base; s$links$wayback$cdx_pause_seconds <- 0
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  vpn <- function(...) list(ok = TRUE, ip = "198.51.100.30", org = "AS64500 Test VPN", country = "NL", latency_ms = 1L, error = NA)
  args <- list(con = con, window_from = from, window_to = to, outlets = "zeit.de", sitemaps = sm_urls, settings = s, lookup = vpn,
               spool_dir = file.path(tempdir(), "spool_links"), raw_root_dir = file.path(tempdir(), "raw_links"), started_by = "test")

  plan <- do.call(links_run, c(args, dry_run = TRUE))
  expect_equal(plan$crawled, 1); expect_equal(plan$excluded$excluded, "input_string")

  res <- do.call(links_run, args)
  expect_equal(res$status, "done")
  expect_equal(res$summary$requests, 17L)       # 12 in the first pass (3 of them probes), 4 Wayback, 1 in the second crawl
  cr <- test_query(con, "SELECT status, request_count FROM links.sitemap_crawls WHERE run_id = $1 ORDER BY status", res$run_id)
  expect_equal(cr$status, c("excluded_at_input", "partially_processed_and_moved_to_retry"))
  nd <- test_query(con, "SELECT regexp_replace(n.url, '^.*/', '') AS f, processing_status, excluded_by, pagination_group_status, source
                         FROM links.sitemap_nodes n JOIN links.sitemap_crawls c USING (crawl_id) WHERE c.run_id = $1", res$run_id)
  st <- setNames(nd$processing_status, nd$f)
  expect_equal(unname(st[c("news-2025-01.xml", "undated.xml", "late.xml", "old-2025-01.xml")]), rep("scraped", 4))
  expect_equal(unname(st["news-2024-06.xml"]), "excluded_by_date")
  expect_equal(unname(st["video-sitemap.xml"]), "excluded_by_string")
  expect_equal(unname(st[c("broken.xml", "bad.xml")]), c("response_error", "xml_error"))
  expect_equal(nd$pagination_group_status[nd$f %in% paste0("archive-", 1:3, ".xml")], rep("date_before_range", 3))
  expect_equal(nd$pagination_group_status[nd$f %in% paste0("archive-", 4:6, ".xml")], rep("aborted", 3))
  expect_equal(nd$source[nd$f == "old-2025-01.xml"], "wayback_index")
  expect_equal(nd$source[nd$f == "late.xml"], "wayback_recheck")
  expect_equal(nd$processing_status[nd$f == "sitemap.xml" & nd$processing_status != "excluded_by_string"], "all_processed_some_errors")
  lk <- test_query(con, "SELECT url, lastmod_latest, publication_date FROM links.links WHERE first_seen_run_id = $1 ORDER BY url", res$run_id)
  expect_equal(lk$url, paste0("https://www.zeit.de/politik/", c("a1", "a2", "late1", "old1", "u1")))
  expect_equal(lk$publication_date[1], as.Date("2025-01-09"))
  expect_equal(test_query(con, "SELECT count(*) AS n FROM links.link_sightings WHERE run_id = $1", res$run_id)$n, 5)
  rq <- test_query(con, "SELECT route, count(*) AS n FROM ops.requests WHERE run_id = $1 GROUP BY route ORDER BY route", res$run_id)
  expect_equal(rq$n[rq$route == "retry"], 1)
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1 AND identity_id IS NULL", res$run_id)$n, 0)
  expect_gt(test_query(con, "SELECT count(*) AS n FROM links.sitemap_nodes n JOIN links.sitemap_crawls c USING (crawl_id)
                             WHERE c.run_id = $1 AND xml_file_id IS NOT NULL", res$run_id)$n, 8)
  pop <- test_query(con, "SELECT count(*) AS n FROM links.population('2025-01-01', '2025-02-23', NULL)")$n
  expect_equal(pop, 5)                        # every link is in the window or undated (u1)
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)

  # retry pass after a VPN change (old 03): only the block-type failure, with the retry user agents
  res2 <- do.call(links_run, modifyList(args, list(retry_of = res$run_id, sitemaps = sm_urls[1])))
  expect_equal(res2$status, "done")
  expect_equal(res2$summary$requests, 1L)
  expect_equal(test_query(con, "SELECT status FROM links.sitemap_crawls WHERE run_id = $1", res2$run_id)$status, "fully_processed")
  expect_equal(test_query(con, "SELECT count(*) AS n FROM links.links WHERE url = 'https://www.zeit.de/politik/retry1'")$n, 1)
  expect_equal(test_query(con, "SELECT kind FROM ops.run_events WHERE run_id = $1 AND kind = 'vpn_not_changed'", res2$run_id)$kind,
               "vpn_not_changed")
  expect_equal(test_query(con, "SELECT u.pool FROM ops.requests r JOIN config.user_agents u USING (user_agent_id) WHERE r.run_id = $1",
                          res2$run_id)$pool, "links_retry")
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})
