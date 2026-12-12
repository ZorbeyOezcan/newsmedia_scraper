# Tests for numbered sitemap pages (LINKS-12, pipeline/1_links/pages.R): the page
# URLs, the stop rule, and a whole links run with a retry pass against a local
# test server, written to the TEST database. No news site is contacted.

test_that("page URLs and page numbers of a sitemap with numbered pages", {
  expect_equal(links_page_url("https://h.de/news/sitemap.xml", "page", 2), "https://h.de/news/sitemap.xml?page=2")
  expect_equal(links_page_url("https://h.de/s.xml?lang=de", "page", 3), "https://h.de/s.xml?lang=de&page=3")
  expect_equal(links_page_url("https://h.de/s.xml?page=1", "page", 4), "https://h.de/s.xml?page=4")
  b <- "https://h.de/news/sitemap.xml"
  expect_equal(links_page_number(b, b, "page"), 1L)
  expect_equal(links_page_number(paste0(b, "?page=7"), b, "page"), 7L)
  expect_true(is.na(links_page_number("https://h.de/ct/sitemap.xml?page=7", b, "page")))   # another sitemap's page
  expect_true(is.na(links_page_number("https://h.de/news/other.xml", b, "page")))
})

test_that("the next page is fetched until a page reaches past the window, ends, or repeats", {
  from <- as.Date("2025-03-01"); to <- as.Date("2025-12-31")
  d <- function(...) as.Date(c(...))
  stop_at <- function(n, d, n_first = 10L, same = FALSE, k = 2L) links_pages_stop(n, n_first, d, same, k, from, to)
  expect_true(is.na(stop_at(10L, d("2026-12-11", "2026-03-24"))))          # newest first, after the window: go on
  expect_true(is.na(stop_at(10L, d("2026-03-24", "2025-06-28"))))          # inside the window: go on
  expect_equal(stop_at(10L, d("2025-06-27", "2024-09-15")), "past_window") # reaches back before the window start
  expect_true(is.na(stop_at(10L, d("2025-06-27", "2025-02-28"))))          # within the 2-day tolerance: one more page
  expect_equal(stop_at(10L, d("2025-06-01", "2026-02-01")), "past_window")  # oldest first, past the window end ...
  expect_true(is.na(stop_at(10L, d("2023-01-01", "2024-06-01"))))          # ... or still before the window: go on
  expect_equal(stop_at(4L, d("2026-12-11", "2026-03-24")), "last_page")    # shorter than the first page
  expect_equal(stop_at(0L, as.Date(character())), "empty")
  expect_equal(stop_at(10L, d("2026-12-11", "2026-03-24"), same = TRUE), "repeated")
  expect_true(is.na(stop_at(10L, as.Date(character()))))                   # no dates: only the end of the pages stops it
  expect_equal(links_pages_stop(10L, 10L, as.Date(character()), FALSE, 1000L, from, to, max_pages = 1000L), "max_pages")
})

# ---- a whole links run against a local test server -------------------------------
links_pages_app <- function() {
  app <- webfakes::new_app()
  app$locals$flaky <- 0L
  app$locals$hits <- character()
  us <- function(...) {
    x <- c(...)
    paste0('<?xml version="1.0"?><urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
           paste0("<url><loc>https://taz.de/", names(x), "</loc><lastmod>", x, "</lastmod></url>", collapse = ""), "</urlset>")
  }
  xml <- function(res, body) res$set_type("application/xml")$send(body)
  page <- function(req) if (is.null(req$query$page)) 1L else as.integer(req$query$page)
  # newest first, 3 links a page: page 1 after the window, 2 inside, 3 reaches back before it, 4 must never be fetched
  app$get("/paged.xml", function(req, res) {
    res$app$locals$hits <- c(res$app$locals$hits, paste0("paged-", page(req)))
    switch(page(req),
           xml(res, us(p1a = "2025-04-10", p1b = "2025-03-20", p1c = "2025-03-01")),
           xml(res, us(p2a = "2025-02-20", p2b = "2025-02-01", p2c = "2025-01-15")),
           xml(res, us(p3a = "2025-01-10", p3b = "2024-12-31", p3c = "2024-12-01")),
           xml(res, us(p4a = "2024-11-30", p4b = "2024-11-20", p4c = "2024-11-01")))
  })
  # one full page, then 404 past the end
  app$get("/short.xml", function(req, res) {
    if (page(req) > 1L) return(res$set_status(404L)$send("not found"))
    xml(res, us(s1 = "2025-02-10", s2 = "2025-02-01", s3 = "2025-01-20"))
  })
  # ignores the page number
  app$get("/same.xml", function(req, res) xml(res, us(m1 = "2025-02-01", m2 = "2025-01-25")))
  # page 2 answers 503 once (blocked: moved to the retry pass), page 3 reaches back before the window
  app$get("/flaky.xml", function(req, res) {
    k <- page(req)
    if (k == 2L) {
      res$app$locals$flaky <- res$app$locals$flaky + 1L
      if (res$app$locals$flaky == 1L) return(res$set_status(503L)$send("busy"))
    }
    switch(k, xml(res, us(f1 = "2025-02-15", f2 = "2025-02-10")), xml(res, us(f3 = "2025-02-05", f4 = "2025-02-01")),
           xml(res, us(f5 = "2025-01-20", f6 = "2024-12-01")))
  })
  app$get("/hits", function(req, res) res$send_json(as.list(res$app$locals$hits), auto_unbox = TRUE))
  app
}

test_that("a links run follows numbered pages and a retry pass goes on from a blocked page", {
  skip_if_no_test_db()
  skip_if_not_installed("webfakes")
  web <- webfakes::local_app_process(links_pages_app(), port = 47812)
  base <- sub("/$", "", web$url("/"))
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  config_sync(con)
  taz <- test_query(con, "SELECT outlet_id FROM config.outlets WHERE domain = 'taz.de'")$outlet_id
  sm_urls <- paste0(base, c("/paged.xml", "/short.xml", "/same.xml", "/flaky.xml"))
  for (u in sm_urls) {
    test_exec(con, "INSERT INTO config.sitemaps (outlet_id, url, status, source, pagination) VALUES ($1, $2, 'active', 'manual', 'page')",
              taz, u)
  }
  s <- config_read_settings()
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  vpn <- function(...) list(ok = TRUE, ip = "198.51.100.30", org = "AS64500 Test VPN", country = "NL", latency_ms = 1L, error = NA)
  args <- list(con = con, window_from = as.Date("2025-01-01"), window_to = as.Date("2025-02-23"), outlets = "taz.de",
               sitemaps = sm_urls, settings = s, lookup = vpn, wayback = FALSE, started_by = "test",
               spool_dir = file.path(tempdir(), "spool_pages"), raw_root_dir = file.path(tempdir(), "raw_pages"))

  # not enough free disk space: the run does not start (CORE-7)
  full <- s; full$raw_files$min_free_disk_gb <- 1e9
  res0 <- do.call(links_run, modifyList(args, list(settings = full)))
  expect_equal(res0$status, "failed")
  expect_equal(res0$summary$requests, 0L)
  expect_match(test_query(con, "SELECT error_message FROM ops.runs WHERE run_id = $1", res0$run_id)$error_message, "not enough disk space")

  res <- do.call(links_run, args)
  expect_equal(res$status, "done")
  expect_equal(res$summary$requests, 9L)            # paged 3, short 1 + the 404, same 2, flaky 1 + the 503
  hits <- unlist(jsonlite::fromJSON(paste0(base, "/hits")))
  expect_equal(hits, paste0("paged-", 1:3))         # page 4 lies before the window and was never asked for
  nd <- test_query(con, "SELECT regexp_replace(n.url, '^.*/', '') AS f, n.processing_status, n.range_check, n.pagination_group,
                                n.pagination_index, p.url AS parent, s.url AS sitemap
                         FROM links.sitemap_nodes n JOIN links.sitemap_crawls c USING (crawl_id)
                         JOIN config.sitemaps s USING (sitemap_id) LEFT JOIN links.sitemap_nodes p ON p.node_id = n.parent_node_id
                         WHERE c.run_id = $1 ORDER BY n.url", res$run_id)
  pg <- nd[nd$sitemap == sm_urls[1], ]
  expect_equal(pg$f, c("paged.xml", "paged.xml?page=2", "paged.xml?page=3"))
  expect_equal(pg$processing_status, c("excluded_by_date", "scraped", "scraped"))   # page 1 lies after the window
  expect_equal(pg$range_check, c("out_of_range", "in_range", "in_range"))           # page 1 goes to the Wayback re-check
  expect_equal(pg$pagination_index, 1:3)
  expect_equal(unique(pg$pagination_group), sm_urls[1])
  expect_equal(pg$parent, c(NA, sm_urls[1], sm_urls[1]))
  expect_equal(nd$f[nd$sitemap == sm_urls[2]], "short.xml")                         # the 404 past the end is no node ...
  q404 <- test_query(con, "SELECT node_id, outcome, route FROM ops.requests WHERE run_id = $1 AND url LIKE '%/short.xml?page=2'",
                     res$run_id)
  expect_equal(c(is.na(q404$node_id), q404$outcome, q404$route), c("TRUE", "http_error_404", "none"))   # ... only a request
  expect_equal(nd$f[nd$sitemap == sm_urls[3]], c("same.xml", "same.xml?page=2"))
  fl <- nd[nd$sitemap == sm_urls[4], ]
  expect_equal(fl$processing_status, c("scraped", "response_error"))
  ev <- test_query(con, "SELECT details->>'reason' AS reason FROM ops.run_events WHERE run_id = $1 AND kind = 'pages_end'
                         ORDER BY message", res$run_id)$reason
  expect_setequal(ev, c("past_window", "end", "repeated"))
  cr <- test_query(con, "SELECT s.url, c.status FROM links.sitemap_crawls c JOIN config.sitemaps s USING (sitemap_id)
                         WHERE c.run_id = $1 ORDER BY s.url", res$run_id)
  expect_equal(cr$status[match(sm_urls, cr$url)], c("fully_processed", "fully_processed", "fully_processed",
                                                    "partially_processed_and_moved_to_retry"))
  pop <- function() test_query(con, "SELECT count(*) AS n FROM links.population('2025-01-01', '2025-02-23', NULL)")$n
  expect_equal(pop(), 11)                          # p2a-c, p3a, s1-3, m1-2, f1-2
  ck <- test_query(con, "SELECT files_failed, sitemaps_retry FROM links.completeness_checks WHERE run_id = $1", res$run_id)
  expect_equal(c(ck$files_failed, ck$sitemaps_retry), c(1, 1))   # only flaky's page 2; the 404 past short's end is no failure

  # the retry pass fetches the blocked page 2 and goes on to page 3, which reaches back before the window
  res2 <- do.call(links_run, modifyList(args, list(retry_of = res$run_id)))
  expect_equal(res2$status, "done")
  expect_equal(res2$summary$requests, 2L)
  nd2 <- test_query(con, "SELECT regexp_replace(n.url, '^.*/', '') AS f, processing_status, pagination_index
                          FROM links.sitemap_nodes n JOIN links.sitemap_crawls c USING (crawl_id) WHERE c.run_id = $1 ORDER BY n.url",
                    res2$run_id)
  expect_equal(nd2$f, c("flaky.xml?page=2", "flaky.xml?page=3"))
  expect_equal(nd2$processing_status, c("scraped", "scraped"))
  expect_equal(nd2$pagination_index, 2:3)
  expect_equal(pop(), 14)                          # + f3, f4, f5
  ck2 <- test_query(con, "SELECT files_failed, sitemaps_retry FROM dashboard.links_completeness WHERE run_id = $1", res$run_id)
  expect_equal(c(ck2$files_failed, ck2$sitemaps_retry), c(0, 0))
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})
