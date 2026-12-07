# ==============================================================================
# tests/testthat/helper-db.R: test database setup and small fixtures
# ==============================================================================
#
# Purpose:   Helpers for the database tests. They only ever touch the
#            disposable test database (NEWS_DB_TEST_NAME), never the real one.
# Side effects: none when sourced. test_db_fresh() drops every project schema
#            in the TEST database and migrates it from zero.
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

#' Skip the calling test if the test database cannot be reached
skip_if_no_test_db <- function() {
  ok <- tryCatch({
    con <- db_connect("owner", "test")
    DBI::dbDisconnect(con)
    TRUE
  }, error = function(e) FALSE)
  testthat::skip_if_not(ok, "test database not reachable (run bash tools/db_bootstrap.sh)")
}

#' Drop every project object in the TEST database (never the real one)
test_db_drop_all <- function(con) {
  dbname <- DBI::dbGetQuery(con, "SELECT current_database() AS d")$d
  stopifnot(identical(dbname, Sys.getenv("NEWS_DB_TEST_NAME")))  # never the real database
  DBI::dbExecute(con, "SET client_min_messages = warning")
  DBI::dbExecute(con, "
    DROP SCHEMA IF EXISTS dashboard, cleaning, articles, links, ops, config CASCADE;
    DROP TABLE IF EXISTS public.schema_migrations, public.view_versions;
    DROP FUNCTION IF EXISTS public.set_updated_at(), public.sha256_hex(text),
                            public.is_sha256(text), public.is_http_url(text);",
    immediate = TRUE)
  invisible(TRUE)
}

#' Drop all project schemas in the TEST database and migrate from zero
test_db_fresh <- function() {
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  test_db_drop_all(con)
  db_migrate(con, verbose = FALSE)
  invisible(TRUE)
}

#' Mute RPostgres' housekeeping warning after a statement that failed on
#' purpose (it reports the failed result it cleans up); all other warnings pass.
muffle_open_result <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (grepl("Closing open result set|result object still in use", conditionMessage(w))) {
      invokeRestart("muffleWarning")
    }
  })
}

#' Run a query with scalar parameters and return the result
test_query <- function(con, sql, ...) {
  params <- list(...)
  muffle_open_result(
    if (length(params) == 0) DBI::dbGetQuery(con, sql) else DBI::dbGetQuery(con, sql, params = params))
}

#' Execute a statement with scalar parameters
test_exec <- function(con, sql, ...) {
  params <- list(...)
  muffle_open_result(
    if (length(params) == 0) DBI::dbExecute(con, sql) else DBI::dbExecute(con, sql, params = params))
}

#' Base rows every guard test needs: an outlet, a sitemap, a user agent,
#' a finished links run with one crawled urlset, a running articles run and a
#' VPN identity. Returns their ids.
fixture_base <- function(con, domain = "spiegel.de") {
  outlet <- test_query(con, "
    INSERT INTO config.outlets (domain, homepage_url, paperboy_file, in_thesis, source,
                                available_for_scraping, availability_source, parser_choice, paperboy_class)
    VALUES ($1, 'https://www.' || $1, 'deliver_spiegel_de.R', true, 'test',
            true, 'test', 'paperboy', replace(replace($1, '.', '_'), '-', '_'))
    RETURNING outlet_id", domain)$outlet_id
  sitemap <- test_query(con, "
    INSERT INTO config.sitemaps (outlet_id, url, source)
    VALUES ($1, 'https://www.' || $2 || '/sitemap.xml', 'robots') RETURNING sitemap_id",
    outlet, domain)$sitemap_id
  ua <- test_query(con, "
    INSERT INTO config.user_agents (pool, pool_index, user_agent, os, browser, is_mobile)
    VALUES ('articles', 1, 'Mozilla/5.0 (test) ' || $1, 'macos', 'chrome', false)
    RETURNING user_agent_id", domain)$user_agent_id
  links_run <- test_query(con, "
    INSERT INTO ops.runs (kind, status, started_at, finished_at, window_from, window_to, started_by)
    VALUES ('links', 'done', now() - interval '2 hours', now() - interval '1 hour',
            '2025-01-01', '2025-02-23', 'test')
    RETURNING run_id")$run_id
  articles_run <- test_query(con, "
    INSERT INTO ops.runs (kind, status, started_at, heartbeat_at, started_by)
    VALUES ('articles', 'running', now(), now(), 'test') RETURNING run_id")$run_id
  identity <- test_query(con, "
    INSERT INTO ops.identities (ip_address, kind, first_seen_at, last_seen_at)
    VALUES ('203.0.113.7', 'vpn', now(), now())
    ON CONFLICT (ip_address) DO UPDATE SET last_seen_at = EXCLUDED.last_seen_at
    RETURNING identity_id")$identity_id
  crawl <- test_query(con, "
    INSERT INTO links.sitemap_crawls (run_id, sitemap_id, status, started_at, finished_at)
    VALUES ($1, $2, 'fully_processed', now() - interval '2 hours', now() - interval '1 hour')
    RETURNING crawl_id", links_run, sitemap)$crawl_id
  node <- test_query(con, "
    INSERT INTO links.sitemap_nodes (crawl_id, url, root_tag, processing_status, range_check,
                                     first_seen_at, processed_at)
    VALUES ($1, 'https://www.' || $2 || '/sitemap-2025-01.xml', 'urlset', 'scraped', 'in_range',
            now(), now())
    RETURNING node_id", crawl, domain)$node_id
  list(outlet = outlet, sitemap = sitemap, ua = ua, links_run = links_run,
       articles_run = articles_run, identity = identity, crawl = crawl, node = node)
}

#' Like fixture_base, but on top of the real config (config_sync + user agents), for tests that
#' call run_start(): uses the outlet and the first articles user agent from config/.
fixture_base_synced <- function(con, domain = "spiegel.de") {
  config_sync(con)
  config_sync_user_agents(con)
  outlet <- test_query(con, "SELECT outlet_id FROM config.outlets WHERE domain = $1", domain)$outlet_id
  sitemap <- test_query(con, "
    INSERT INTO config.sitemaps (outlet_id, url, source)
    VALUES ($1, 'https://www.' || $2 || '/fixture-sitemap.xml', 'manual') RETURNING sitemap_id", outlet, domain)$sitemap_id
  ua <- test_query(con, "SELECT user_agent_id FROM config.user_agents WHERE pool = 'articles' ORDER BY pool_index LIMIT 1")$user_agent_id
  links_run <- test_query(con, "
    INSERT INTO ops.runs (kind, status, started_at, finished_at, window_from, window_to, started_by)
    VALUES ('links', 'done', now() - interval '2 hours', now() - interval '1 hour', '2025-01-01', '2025-02-23', 'test')
    RETURNING run_id")$run_id
  articles_run <- test_query(con, "
    INSERT INTO ops.runs (kind, status, started_at, heartbeat_at, started_by)
    VALUES ('articles', 'running', now(), now(), 'test') RETURNING run_id")$run_id
  identity <- test_query(con, "
    INSERT INTO ops.identities (ip_address, kind, first_seen_at, last_seen_at)
    VALUES ('203.0.113.7', 'vpn', now(), now())
    ON CONFLICT (ip_address) DO UPDATE SET last_seen_at = EXCLUDED.last_seen_at RETURNING identity_id")$identity_id
  crawl <- test_query(con, "
    INSERT INTO links.sitemap_crawls (run_id, sitemap_id, status, started_at, finished_at)
    VALUES ($1, $2, 'fully_processed', now() - interval '2 hours', now() - interval '1 hour') RETURNING crawl_id",
    links_run, sitemap)$crawl_id
  node <- test_query(con, "
    INSERT INTO links.sitemap_nodes (crawl_id, url, root_tag, processing_status, range_check, first_seen_at, processed_at)
    VALUES ($1, 'https://www.' || $2 || '/sitemap-2025-01.xml', 'urlset', 'scraped', 'in_range', now(), now())
    RETURNING node_id", crawl, domain)$node_id
  list(outlet = outlet, sitemap = sitemap, ua = ua, links_run = links_run,
       articles_run = articles_run, identity = identity, crawl = crawl, node = node)
}

#' A link found by the base links run, with one sighting
fixture_link <- function(con, base, url, lastmod = "2025-01-15") {
  link <- test_query(con, "
    INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at,
                             lastmod_first, lastmod_latest)
    VALUES ($1, $2, $3, now(), $3, now(), $4::date, $4::date) RETURNING link_id",
    url, base$outlet, base$links_run, lastmod)$link_id
  test_exec(con, "
    INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, lastmod_raw, lastmod_date, seen_at)
    VALUES ($1, $2, $3, $4, $5::text, $5::text::date, now())",
    link, base$links_run, base$node, url, lastmod)
  link
}

#' What the uploader will do for one successful article: request, article and
#' the link's status, in one transaction. Returns the ids.
fixture_scrape_article <- function(con, base, link, seq, text = "Ein Artikeltext.") {
  DBI::dbWithTransaction(con, {
    req <- test_query(con, "
      INSERT INTO ops.requests (run_id, local_seq, stage, url, outlet_id, link_id, identity_id,
                                user_agent_id, requested_at, status_code, outcome, route)
      SELECT $1, $2, 'articles', l.url, l.outlet_id, l.link_id, $3, $4, now(), 200, 'valid', 'article'
      FROM links.links l WHERE l.link_id = $5
      RETURNING request_id", base$articles_run, seq, base$identity, base$ua, link)$request_id
    art <- test_query(con, "
      INSERT INTO articles.articles (link_id, run_id, request_id, accessed_at, published_at,
                                     headline, text, paywall, paywall_source, source)
      VALUES ($1, $2, $3, now(), '2025-01-15 10:00:00+00', 'Titel', $4, false, 'rule', 'scraper')
      RETURNING article_id", link, base$articles_run, req, text)$article_id
    test_exec(con, "
      UPDATE links.links
      SET status = CASE WHEN links.status_rank('done') > links.status_rank(status) THEN 'done' ELSE status END,
          status_reason = 'valid', attempts = attempts + 1, last_attempt_at = now(), last_request_id = $2
      WHERE link_id = $1", link, req)
    list(request = req, article = art)
  })
}
