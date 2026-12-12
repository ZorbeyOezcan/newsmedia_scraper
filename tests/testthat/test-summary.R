# Tests for the Overview's stored counts (APP-14): database/schema/017_dashboard_summary.sql,
# database/views/92_dashboard_summary.sql, core/summary.R, the refresh in run_finish().
# The stored read functions must return exactly what the live ones return, for any
# window. TEST database only.

#' One more outlet with a sitemap, a crawl in the given run and a sitemap file (node);
#' url_from/url_to give the file a URL date range (e.g. sitemap-2025-01.xml).
fixture_summary_node <- function(con, run_id, domain, outlet = NULL, file = "sitemap.xml",
                                 url_from = NA_character_, url_to = NA_character_) {
  if (is.null(outlet)) {
    outlet <- test_query(con, "
      INSERT INTO config.outlets (domain, homepage_url, paperboy_file, in_thesis, source,
                                  available_for_scraping, availability_source, parser_choice, paperboy_class)
      VALUES ($1, 'https://www.' || $1, 'deliver_x.R', true, 'test', true, 'test', 'paperboy',
              replace(replace($1, '.', '_'), '-', '_'))
      RETURNING outlet_id", domain)$outlet_id
  }
  sitemap <- test_query(con, "INSERT INTO config.sitemaps (outlet_id, url, source)
                              VALUES ($1, 'https://www.' || $2 || '/' || $3, 'manual') RETURNING sitemap_id",
                        outlet, domain, file)$sitemap_id
  crawl <- test_query(con, "INSERT INTO links.sitemap_crawls (run_id, sitemap_id, status, started_at, finished_at)
                            VALUES ($1, $2, 'fully_processed', now(), now()) RETURNING crawl_id", run_id, sitemap)$crawl_id
  node <- test_query(con, "
    INSERT INTO links.sitemap_nodes (crawl_id, url, root_tag, processing_status, range_check, first_seen_at,
                                     url_date_from, url_date_to)
    VALUES ($1, 'https://www.' || $2 || '/' || $3, 'urlset', 'scraped', 'in_range', now(), $4::date, $5::date)
    RETURNING node_id", crawl, domain, file, url_from, url_to)$node_id
  list(outlet = outlet, node = node)
}

#' A link of an outlet, seen in a sitemap file with this lastmod (NA = undated)
fixture_summary_link <- function(con, run_id, outlet, node, url, lastmod = NA_character_) {
  link <- test_query(con, "
    INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at,
                             lastmod_first, lastmod_latest)
    VALUES ($1, $2, $3, now(), $3, now(), $4::date, $4::date) RETURNING link_id",
    url, outlet, run_id, lastmod)$link_id
  fixture_summary_sighting(con, run_id, link, node, url, lastmod)
  link
}

#' Another sighting of a link (in another sitemap file)
fixture_summary_sighting <- function(con, run_id, link, node, url, lastmod = NA_character_) {
  test_exec(con, "
    INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, lastmod_raw, lastmod_date, seen_at)
    VALUES ($1, $2, $3, $4, $5::text, $5::date, now())", link, run_id, node, url, lastmod)
}

#' Every window [from, to] over a grid of edge days: windows that touch and miss
#' single days, islands, gaps and the URL date ranges of the fixture.
summary_test_windows <- function() {
  days <- c("2024-12-01", "2025-01-01", "2025-01-10", "2025-01-12", "2025-01-15", "2025-01-31", "2025-02-01",
            "2025-02-20", "2025-02-28", "2025-03-05", "2025-12-31")
  w <- list()
  for (i in seq_along(days)) for (j in i:length(days)) w[[length(w) + 1]] <- c(days[i], days[j])
  w
}

test_that("stored counts equal the live functions for every window, also after changes, and keep their rows", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base(con)                                     # spiegel.de, links run, sitemap file without URL dates
  run <- base$links_run
  s <- base$outlet
  january <- fixture_summary_node(con, run, "spiegel.de", outlet = s, file = "sitemap-2025-01.xml",
                                  url_from = "2025-01-01", url_to = "2025-01-31")
  other_file <- fixture_summary_node(con, run, "spiegel.de", outlet = s, file = "sitemap-news.xml")
  zeit <- fixture_summary_node(con, run, "zeit.de")

  one_day <- fixture_link(con, base, "https://www.spiegel.de/one-day", lastmod = "2025-01-15")
  undated <- fixture_summary_link(con, run, s, base$node, "https://www.spiegel.de/undated")
  # seen on two days with a gap: one island each
  two_days <- fixture_summary_link(con, run, s, base$node, "https://www.spiegel.de/two-days", "2025-01-10")
  fixture_summary_sighting(con, run, two_days, other_file$node, "https://www.spiegel.de/two-days", "2025-02-20")
  # edited later (LINKS-11): in the January file, dated in March: belongs to January and to 5 March
  edited <- fixture_summary_link(con, run, s, january$node, "https://www.spiegel.de/edited", "2025-03-05")
  excluded <- fixture_summary_link(con, run, s, base$node, "https://www.spiegel.de/sport/excluded", "2025-01-15")
  lifted <- fixture_summary_link(con, run, s, base$node, "https://www.spiegel.de/lifted", "2025-02-01")
  retry <- fixture_summary_link(con, run, s, base$node, "https://www.spiegel.de/retry", "2025-02-28")
  zeit_link <- fixture_summary_link(con, run, zeit$outlet, zeit$node, "https://www.zeit.de/a", "2025-01-31")
  zeit_undated <- fixture_summary_link(con, run, zeit$outlet, zeit$node, "https://www.zeit.de/b")
  test_exec(con, "INSERT INTO cleaning.exclusion_labels (link_id, rule_kind, rule_key, run_id, labeled_at, legacy_source_file)
                  VALUES ($1, 'path_rule', 'sport', $2, now(), 'input')", excluded, run)
  test_exec(con, "INSERT INTO cleaning.exclusion_labels (link_id, rule_kind, rule_key, run_id, labeled_at, legacy_source_file,
                                                         lifted_at, lifted_by_run_id, lift_reason)
                  VALUES ($1, 'path_rule', 'old', $2, now(), 'input', now(), $2, 'rule changed')", lifted, run)
  test_exec(con, "UPDATE links.links SET status = 'retry', status_reason = 'http_error_503', attempts = 1
                  WHERE link_id = $1", retry)
  fixture_scrape_article(con, base, one_day, 1)                 # done, published 2025-01-15
  fixture_scrape_article(con, base, excluded, 2)                # an article whose link is excluded: not clean

  windows <- summary_test_windows()
  expect_equal(length(windows), 66)
  id <- summary_refresh(con)
  expect_equal(nrow(summary_check(con, windows)), 0)
  # the all-links progress (no window) too
  expect_equal(test_query(con, "SELECT domain, links, done, retry, pending, excluded FROM dashboard.summary_queue_for_window() ORDER BY domain"),
               test_query(con, "SELECT domain, links, done, retry, pending, excluded FROM dashboard.queue_for_window() ORDER BY domain"))

  # spot checks of the interval rule
  q <- function(from, to) test_query(con, "SELECT domain, links FROM dashboard.summary_queue_for_window($1::date, $2::date)
                                           ORDER BY domain", from, to)
  expect_equal(q("2025-01-12", "2025-01-14")$links, c(2, 1))  # spiegel: undated + edited (January file); zeit: undated
  feb <- q("2025-02-02", "2025-02-27")                        # undated, two-days (20 Feb); edited is not in February
  expect_equal(feb$links[feb$domain == "spiegel.de"], 2)
  both <- q("2025-01-01", "2025-03-31")                         # every spiegel link once, two-days not twice
  expect_equal(both$links[both$domain == "spiegel.de"], 7)

  totals <- test_query(con, "SELECT * FROM dashboard.summary_totals")
  expect_equal(totals$links, test_query(con, "SELECT count(*) AS n FROM links.links")$n)
  expect_equal(totals$links_done, 2)
  expect_equal(totals$links_open, 7)                            # 6 pending + 1 retry
  expect_equal(totals$articles, 2)
  expect_equal(totals$articles_clean, 1)
  expect_equal(test_query(con, "SELECT clean, clean_paywalled FROM dashboard.summary_articles_daily('2025-01-15', '2025-01-15')
                                WHERE domain = 'spiegel.de'"),
               data.frame(clean = 1, clean_paywalled = 0))

  # nothing changed: a second refresh writes no row
  id2 <- summary_refresh(con)
  expect_equal(test_query(con, "SELECT rows_changed FROM dashboard.summary_refreshes WHERE refresh_id = $1", id2)$rows_changed, 0)

  # changes: a new article, a label lifted, a new sighting that joins two islands, an outlet's only dated link moves
  rows_before <- test_query(con, "SELECT (SELECT count(*) FROM dashboard.summary_link_days) +
                                         (SELECT count(*) FROM dashboard.summary_article_days) +
                                         (SELECT count(*) FROM dashboard.summary_link_windows) AS n")$n
  fixture_scrape_article(con, base, retry, 3)
  test_exec(con, "UPDATE cleaning.exclusion_labels SET lifted_at = now(), lifted_by_run_id = $2, lift_reason = 'test'
                  WHERE link_id = $1", excluded, run)
  bridge <- fixture_summary_node(con, run, "spiegel.de", outlet = s, file = "sitemap-bridge.xml",
                                 url_from = "2025-01-01", url_to = "2025-02-28")
  fixture_summary_sighting(con, run, two_days, bridge$node, "https://www.spiegel.de/two-days", "2025-03-01")
  expect_gt(nrow(summary_check(con, windows)), 0)               # stale until the refresh
  summary_refresh(con, outlets = "spiegel.de")
  expect_equal(nrow(summary_check(con, windows)), 0)
  rows_after <- test_query(con, "SELECT (SELECT count(*) FROM dashboard.summary_link_days) +
                                        (SELECT count(*) FROM dashboard.summary_article_days) +
                                        (SELECT count(*) FROM dashboard.summary_link_windows) AS n")$n
  expect_gte(rows_after, rows_before)                           # counts that vanish become 0, rows stay
  expect_gt(test_query(con, "SELECT count(*) AS n FROM dashboard.summary_link_windows WHERE links = 0")$n, 0)

  # a refresh of one outlet leaves the other one alone
  refreshed <- test_query(con, "SELECT DISTINCT refresh_id FROM dashboard.summary_link_days WHERE outlet_id = $1", zeit$outlet)
  expect_equal(refreshed$refresh_id, id)
  expect_error(summary_refresh(con, outlets = "unknown.de"), "Unknown outlet")

  # nothing is ever deleted from them
  expect_error(muffle_open_result(test_exec(con, "DELETE FROM dashboard.summary_link_days")), "never deleted")
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks
                                     WHERE check_name = 'table_without_delete_guard'")), 0)
})

test_that("a run's end recounts what it touched; the writer may refresh but never delete; failures leave the run finished", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base(con)
  link <- fixture_link(con, base, "https://www.spiegel.de/a", lastmod = "2025-01-15")
  zeit <- fixture_summary_node(con, base$links_run, "zeit.de")

  summary_refresh(con)                                          # the counts as of now
  uncounted <- test_query(con, "SELECT run_id, reason FROM dashboard.summary_uncounted_runs")
  expect_equal(uncounted$run_id, base$articles_run)             # still running
  expect_equal(uncounted$reason, "running")

  # the articles run (outlets: spiegel.de) scrapes the link and ends: its outlet is recounted
  test_exec(con, "UPDATE ops.runs SET outlets = '{spiegel.de}' WHERE run_id = $1", base$articles_run)
  fixture_scrape_article(con, base, link, 1)
  expect_equal(test_query(con, "SELECT links_done FROM dashboard.summary_totals")$links_done, 0)
  writer <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(writer), add = TRUE)
  run_finish(writer, base$articles_run, "done")
  expect_equal(test_query(con, "SELECT links_done, articles FROM dashboard.summary_totals"),
               data.frame(links_done = 1, articles = 1))
  last <- test_query(con, "SELECT run_id, outlet_ids::text AS outlet_ids, refreshed_by FROM dashboard.summary_refreshes
                           ORDER BY refresh_id DESC LIMIT 1")
  expect_equal(last$run_id, base$articles_run)
  expect_equal(last$outlet_ids, sprintf("{%s}", base$outlet))
  expect_equal(last$refreshed_by, Sys.getenv("NEWS_DB_WRITER_USER"))
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.summary_uncounted_runs")), 0)

  # kinds that change no count do not refresh
  disc <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, heartbeat_at, started_by)
                           VALUES ('discovery', 'running', now(), now(), 'test') RETURNING run_id")$run_id
  n_before <- test_query(con, "SELECT count(*) AS n FROM dashboard.summary_refreshes")$n
  run_finish(writer, disc, "done")
  expect_equal(test_query(con, "SELECT count(*) AS n FROM dashboard.summary_refreshes")$n, n_before)

  # a run of all outlets (outlets NULL) that ended without a refresh is listed until a full recount
  ended <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, finished_at, started_by)
                            VALUES ('cleaning', 'done', now(), now(), 'test') RETURNING run_id")$run_id
  expect_equal(test_query(con, "SELECT run_id, reason FROM dashboard.summary_uncounted_runs"),
               data.frame(run_id = ended, reason = "ended_after_refresh"))
  summary_refresh(writer, outlets = "zeit.de")                  # a partial recount does not cover it
  expect_equal(test_query(con, "SELECT run_id FROM dashboard.summary_uncounted_runs")$run_id, ended)
  summary_refresh(writer)
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.summary_uncounted_runs")), 0)

  # the writer cannot delete, the reader cannot refresh
  expect_error(muffle_open_result(test_exec(writer, "DELETE FROM dashboard.summary_article_days")), "permission denied")
  reader <- db_connect("reader", "test")
  on.exit(muffle_open_result(DBI::dbDisconnect(reader)), add = TRUE)
  expect_error(muffle_open_result(summary_refresh(reader)), "permission denied")

  # a refresh that fails is reported and leaves the run finished
  expect_message(res <- muffle_open_result(summary_refresh_after_run(reader, base$links_run)), "not refreshed after run")
  expect_null(res)
  expect_true(is.na(summary_refresh_after_run(writer, disc)))  # discovery: nothing to count
})
