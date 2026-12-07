# Tests for sitemap discovery (pipeline/1_links/discovery.R, old Phase 1, LINKS-3):
# the old rules on fixed inputs, and one run against a local test server and the
# TEST database (no news site is contacted).

rules <- links_discovery_rules()

test_that("the rule file holds the thesis lists unchanged", {
  expect_length(rules$fallback_paths, 42)
  expect_length(rules$robots_variants, 3)
  dyn <- Filter(function(f) f$key == "dynamic_website", rules$filters)[[1]]
  expect_length(unlist(dyn$domains), 17)
  man <- Filter(function(f) f$key == "manual", rules$filters)[[1]]
  expect_length(man$urls, 8)
  expect_equal(vapply(rules$filters, `[[`, "", "key"), c("media", "irrelevant", "html_not_xml", "dynamic_website", "manual"))
})

test_that("declared sitemaps are read like the thesis (L-04), quirks included", {
  robots <- "User-agent: *\nDisallow: /x\nSitemap: https://www.a.de/news.xml\r\nsitemap:https://www.a.de/index.xml\nSITEMAP: https://www.a.de/news.xml\nSitemap: https://www.a.de/q.xml?page=2"
  expect_equal(links_discovery_extract(robots, rules$sitemap_directive),
               c("https://www.a.de/news.xml", "https://www.a.de/index.xml", "https://www.a.de/q.xml"))  # '?...' cut off, as in the thesis
  expect_equal(links_discovery_extract(NA, rules$sitemap_directive), character())
  expect_equal(links_discovery_extract("User-agent: *", rules$sitemap_directive), character())
})

test_that("the exclusion filters decide in the old order (L-07)", {
  rows <- data.frame(
    domain = c("a.de", "a.de", "a.de", "focus.de", "focus.de", "nw.de", "b.de", "c.de", "a.de"),
    candidate_url = c("https://a.de/news.xml", "https://a.de/video-sitemap.xml", "https://a.de/author.xml", "https://focus.de/s.xml",
                      NA, "https://www.nw.de/_retresco/sitemap/index.xml", NA, "https://c.de/sitemap.xml", "https://a.de/html.xml"),
    content = c("<urlset/>", NA, "<urlset/>", "<urlset/>", NA, "<urlset/>", NA, NA, "<!DOCTYPE html><html>"),
    http_status = c("200", "404", "200", "200", NA, "200", NA, "500", "200"), stringsAsFactors = FALSE)
  r <- links_discovery_classify(rows, rules)
  expect_equal(r$decision, c("accepted", "excluded", "excluded", "excluded", "no_sitemap", "excluded", "no_sitemap", "failed", "excluded"))
  expect_equal(r$category[2], "media")                 # a failed media sitemap counts as media (filters come first)
  expect_equal(r$category[3], "irrelevant")
  expect_equal(r$category[4], "dynamic_website"); expect_equal(r$category[5], "dynamic_website")
  expect_match(r$reason[6], "topics, not articles")
  expect_equal(r$category[9], "html_not_xml")
  expect_equal(r$reason[8], "download failed (status 500)")
  expect_true(r$is_only_sitemap[8])                     # c.de has no other sitemap: it would be lost (L-06)
  expect_true(all(is.na(r$is_only_sitemap[-8])))
})

discovery_test_app <- function() {
  app <- webfakes::new_app()
  base <- function(req) paste0("http://", req$get_header("Host"))
  xml <- function(res, body) res$set_type("application/xml")$send(body)
  us <- '<?xml version="1.0"?><urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9"><url><loc>https://x.de/a</loc></url></urlset>'
  # outlet A declares two sitemaps (one is a video sitemap)
  app$all("/a/robots.txt", function(req, res) res$set_type("text/plain")$send(
    paste0("User-agent: *\nSitemap: ", base(req), "/a/news.xml\nSitemap: ", base(req), "/a/video-sitemap.xml\n")))
  app$all("/a/news.xml", function(req, res) xml(res, us))
  app$all("/a/video-sitemap.xml", function(req, res) xml(res, us))
  # outlet B has no robots.txt; one typical path answers, gzipped
  app$all("/b/sitemap.xml.gz", function(req, res) {
    tmp <- tempfile(); g <- gzfile(tmp, "wb"); writeLines(us, g); close(g)
    res$set_type("application/gzip")$send(readBin(tmp, "raw", file.size(tmp)))
  })
  app$all(webfakes::new_regexp("^/"), function(req, res) res$set_status(404L)$send("not found"))
  app
}

test_that("a discovery run checks robots.txt and typical paths, stores every decision and only proposes", {
  skip_if_no_test_db()
  skip_if_not_installed("webfakes")
  web <- webfakes::local_app_process(discovery_test_app(), port = 47812)
  host <- sub("^http://", "", sub("/$", "", web$url()))
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  config_sync(con)
  ids <- test_query(con, "SELECT domain, outlet_id FROM config.outlets WHERE domain IN ('spiegel.de', 'taz.de') ORDER BY domain")
  targets <- data.frame(domain = ids$domain, outlet_id = ids$outlet_id, host = paste0(host, c("/a", "/b")))
  r <- rules
  r$robots_variants <- list("http://{domain}/robots.txt")
  r$fallback_base <- "http://{domain}"
  r$fallback_paths <- list("/sitemap.xml", "/sitemap.xml.gz")
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  vpn <- function(...) list(ok = TRUE, ip = "198.51.100.30", org = "AS64500 Test VPN", country = "NL", latency_ms = 1L, error = NA)
  n_sitemaps <- test_query(con, "SELECT count(*) AS n FROM config.sitemaps")$n
  out <- file.path(tempdir(), "discovery_proposals")
  res <- links_discovery_run(con, rules = r, targets = targets, lookup = vpn, started_by = "test",
                             spool_dir = file.path(tempdir(), "spool_disc"), raw_root_dir = file.path(tempdir(), "raw_disc"),
                             proposal_dir = out)
  expect_equal(res$status, "done")

  d <- test_query(con, "SELECT domain, regexp_replace(candidate_url, '^.*/', '') AS f, source, decision, reason, has_content
                        FROM links.sitemap_discovery WHERE run_id = $1 ORDER BY domain, f", res$run_id)
  expect_equal(d$f, c("news.xml", "video-sitemap.xml", "sitemap.xml.gz"))
  expect_equal(d$decision, c("accepted", "excluded", "accepted"))
  expect_equal(d$source, c("robots", "robots", "fallback_path"))
  expect_true(all(d$has_content))

  q <- test_query(con, "SELECT method, count(*) AS n FROM ops.requests WHERE run_id = $1 AND stage = 'discovery' GROUP BY 1 ORDER BY 1", res$run_id)
  expect_equal(q$n, c(4, 4))   # GET: robots + 2 sitemaps of A, 1 of B; HEAD: robots A, robots B, 2 paths of B
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1 AND identity_id IS NULL", res$run_id)$n, 0)
  f <- test_query(con, "SELECT kind, count(*) AS n FROM ops.raw_files WHERE run_id = $1 GROUP BY 1 ORDER BY 1", res$run_id)
  expect_equal(f$kind, c("robots_txt", "urlset_xml"))

  # only proposed: config is unchanged, the proposal names the two accepted sitemaps
  expect_equal(test_query(con, "SELECT count(*) AS n FROM config.sitemaps")$n, n_sitemaps)
  expect_equal(nrow(res$proposals$add), 2)
  expect_true(file.exists(res$proposal_file))
  expect_true(all(c("taz.de", "spiegel.de") %in% res$proposals$review_active$domain))   # configured sitemaps not found here

  # the VPN gate refuses the home network before any request
  home <- function(...) list(ok = TRUE, ip = "203.0.113.50", org = "AS3320 Deutsche Telekom AG", country = "DE", latency_ms = 1L, error = NA)
  res2 <- links_discovery_run(con, rules = r, targets = targets, lookup = home, started_by = "test",
                              spool_dir = file.path(tempdir(), "spool_disc"), raw_root_dir = file.path(tempdir(), "raw_disc"),
                              proposal_dir = out)
  expect_equal(res2$status, "failed")
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1", res2$run_id)$n, 0)
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})
