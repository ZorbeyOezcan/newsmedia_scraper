# Tests for the links windows (LINKS-4): overlapping next window, re-check
# pass, late entries per crawl. TEST database only.

test_that("next window overlaps the last crawled one; re-check takes a window once; late links are counted", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base(con)   # one finished links run for 2025-01-01 .. 2025-02-23, started 2 hours ago

  nw <- links_next_window(con, today = as.Date("2025-03-10"), overlap_days = 7, end_lag_days = 1)
  expect_equal(nw$from, as.Date("2025-02-17"))   # 2025-02-23 - 7 + 1
  expect_equal(nw$to, as.Date("2025-03-09"))
  capped <- links_next_window(con, today = as.Date("2025-06-01"), overlap_days = 7, end_lag_days = 1, max_days = 31)
  expect_equal(capped$to, as.Date("2025-03-19"))
  expect_null(links_next_window(con, today = as.Date("2025-02-20"), overlap_days = 0, end_lag_days = 1))

  # a crawl that started 14+ days after its window ended saw the late entries already: no re-check
  expect_null(links_recheck_window(con, today = Sys.Date(), after_days = 14))
  # a March window crawled the day after it ended: due 14 days later, not before
  test_exec(con, "INSERT INTO ops.runs (kind, status, started_at, finished_at, window_from, window_to, started_by)
                  VALUES ('links', 'done', '2025-04-01 01:00+00', '2025-04-01 03:00+00', '2025-03-01', '2025-03-31', 'test')")
  expect_null(links_recheck_window(con, today = as.Date("2025-04-10"), after_days = 14))
  rw <- links_recheck_window(con, today = as.Date("2025-04-20"), after_days = 14)
  expect_equal(rw$from, as.Date("2025-03-01")); expect_equal(rw$to, as.Date("2025-03-31"))

  # the re-check run of March, started now: finds one link the March crawl missed (late) and one after the window
  recheck <- test_query(con, "
    INSERT INTO ops.runs (kind, status, started_at, finished_at, window_from, window_to, started_by)
    VALUES ('links', 'done', now(), now(), '2025-03-01', '2025-03-31', 'test') RETURNING run_id")$run_id
  crawl <- test_query(con, "INSERT INTO links.sitemap_crawls (run_id, sitemap_id, status, started_at, finished_at)
                            VALUES ($1, $2, 'fully_processed', now(), now()) RETURNING crawl_id", recheck, base$sitemap)$crawl_id
  node <- test_query(con, "INSERT INTO links.sitemap_nodes (crawl_id, url, root_tag, processing_status, range_check, first_seen_at)
                           VALUES ($1, 'https://www.spiegel.de/sitemap-late.xml', 'urlset', 'scraped', 'in_range', now())
                           RETURNING node_id", crawl)$node_id
  add <- function(url, lastmod) {
    l <- test_query(con, "INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at)
                          VALUES ($1, $2, $3, now(), $3, now()) RETURNING link_id", url, base$outlet, recheck)$link_id
    test_exec(con, "INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, lastmod_raw, lastmod_date, seen_at)
                    VALUES ($1, $2, $3, $4, $5::text, $5::text::date, now())", l, recheck, node, url, lastmod)
  }
  fixture_link(con, base, "https://www.spiegel.de/early", lastmod = "2025-01-20")
  add("https://www.spiegel.de/late", "2025-03-20")
  add("https://www.spiegel.de/after-window", "2025-04-15")
  lw <- test_query(con, "SELECT run_id, new_links, late_links FROM dashboard.links_windows ORDER BY run_id")
  expect_equal(lw$new_links, c(1, 0, 2))
  expect_equal(lw$late_links, c(0, 0, 1))
  # once re-checked, the window is not due again
  expect_null(links_recheck_window(con, today = Sys.Date() + 30, after_days = 14))
})
