# Tests for the shape of an articles run (ART-11): how the size is split over the
# outlets (core/quotas.R), which links of an outlet come first (chunk.R), the run
# options (articles_run_shape), and a dry run and a refused run on the TEST database.

test_that("the split over outlets: proportional (thesis), equal with redistribution, custom capped", {
  open <- c(a.de = 5000, b.de = 300, c.de = 12000, d.de = 0)
  eq <- quota_allocate(open, 6000, "equal")
  expect_equal(unname(eq), c(2850L, 300L, 2850L, 0L))                     # b.de gives all; the rest is shared
  expect_equal(sum(quota_allocate(open, 6001, "equal")), 6001)            # the last link goes to the most spare
  expect_equal(quota_allocate(open, 6001, "equal")[["c.de"]], 2851L)
  expect_equal(unname(quota_allocate(open, 1e6, "equal")), c(5000L, 300L, 12000L, 0L))   # capped at the open links
  expect_equal(unname(quota_allocate(c(a = 1, b = 1, c = 1), 2, "equal")), c(1L, 1L, 0L))
  pr <- quota_allocate(open, 6000, "proportional", random = FALSE)
  expect_equal(unname(pr), c(1734L, 104L, 4162L, 0L))
  set.seed(1)
  expect_equal(quota_allocate(c(x = 50, y = 30, z = 20), 10), c(x = 5L, y = 3L, z = 2L))   # as the thesis chunk test
  cu <- quota_allocate(open, spread = "custom", custom = c(a.de = 100, b.de = 900))
  expect_equal(unname(cu), c(100L, 300L, 0L, 0L))
  expect_error(quota_allocate(open, spread = "custom", custom = c(x.de = 1)), "Not among the chosen domains")
  expect_error(quota_allocate(open, spread = "custom"), "A number per domain")
  expect_error(quota_allocate(open, 0, "equal"), "at least 1")
  expect_equal(quota_parse("taz.de=500, zeit.de=200"), c(taz.de = 500, zeit.de = 200))
  expect_equal(quota_parse(c("taz.de=5", "zeit.de=0")), c(taz.de = 5, zeit.de = 0))
  expect_error(quota_parse("taz.de=5x"), "domain=number")
  expect_error(quota_parse("taz.de=1,taz.de=2"), "named twice")
  expect_equal(quota_format(c(a.de = 0, b.de = 20, c.de = 3)), c("b.de=20", "c.de=3"))
})

test_that("a chunk takes an outlet's oldest or newest links first, undated last, still interleaved", {
  el <- data.frame(link_id = 1:9, outlet_id = rep(c(1, 2), c(6, 3)),
                   link_date = as.Date("2025-03-01") + c(5, 1, NA, 3, 0, 2, 9, 8, 7))
  old <- articles_build_chunk(el, 6, spread = "equal", link_order = "oldest")
  expect_equal(old$link_id[old$outlet_id == 1], c(5, 2, 6))
  expect_equal(old$link_id[old$outlet_id == 2], c(9, 8, 7))
  expect_false(any(old$outlet_id[-1] == old$outlet_id[-6]))                 # alternating outlets
  new <- articles_build_chunk(el, 5, spread = "proportional", link_order = "newest")
  expect_equal(new$link_id[new$outlet_id == 1][1:2], c(1, 4))
  all1 <- articles_build_chunk(el[el$outlet_id == 1, ], 6, link_order = "oldest")
  expect_equal(all1$link_id[6], 3)                                          # the undated link comes last
  cu <- articles_build_chunk(el, spread = "custom", custom = c("1" = 2, "3" = 5), link_order = "newest")
  expect_equal(cu$link_id, c(1, 4))                                         # outlet 3 has no open links: takes none
  expect_error(articles_build_chunk(el, spread = "custom", custom = c("3" = 5)), "has open links")
  expect_error(articles_build_chunk(el[, 1:2], 3, link_order = "oldest"), "link_date")
})

test_that("the run options: defaults keep the thesis rule, bad values stop before any work", {
  s <- config_read_settings()
  d <- articles_run_shape(s)
  expect_equal(d$spread, "proportional"); expect_equal(d$link_order, "random")
  expect_equal(d$statuses, c("pending", "retry")); expect_equal(d$size, as.integer(s$articles$chunk$default_size))
  cu <- articles_run_shape(s, per_outlet = "taz.de=5,zeit.de=7")
  expect_equal(cu$spread, "custom"); expect_null(cu$size); expect_equal(cu$per_outlet, c(taz.de = 5, zeit.de = 7))
  expect_equal(articles_run_shape(s, include_parse_failures = TRUE)$statuses, c("pending", "retry", "parse_failure"))
  expect_error(articles_run_shape(s, spread = "custom"), "needs a number per domain")
  expect_error(articles_run_shape(s, spread = "equal", per_outlet = c(a.de = 1)), "only work with the custom spread")
  expect_error(articles_run_shape(s, spread = "even"), "Unknown spread")
  expect_error(articles_run_shape(s, link_order = "alphabetical"), "Unknown order")
  expect_error(articles_run_shape(s, statuses = "done"), "Which open links")
})

test_that("dry runs plan the spread per domain; a run records its shape (test database)", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  sp <- fixture_base_synced(con, "spiegel.de")
  ze <- fixture_base_synced(con, "zeit.de")
  for (i in 1:10) fixture_link(con, sp, sprintf("https://www.spiegel.de/a%02d", i), sprintf("2025-01-%02d", i))
  for (i in 1:2) fixture_link(con, ze, sprintf("https://www.zeit.de/z%02d", i), sprintf("2025-01-%02d", 10 + i))
  run <- function(...) articles_run(con, as.Date("2025-01-01"), as.Date("2025-02-23"), dry_run = TRUE, ...)
  take <- function(res) stats::setNames(res$plan$take, res$plan$domain)
  both <- c("spiegel.de", "zeit.de")

  expect_equal(take(run(outlets = both, size = 6, spread = "equal"))[both], c(spiegel.de = 4L, zeit.de = 2L))
  pr <- run(outlets = both, size = 6)                                         # default: proportional
  expect_equal(take(pr)[both], c(spiegel.de = 5L, zeit.de = 1L))
  expect_equal(pr$plan$open[match(both, pr$plan$domain)], c(10L, 2L))
  cu <- run(per_outlet = c(spiegel.de = 3, zeit.de = 10))                     # custom: its domains are the outlets
  expect_equal(take(cu)[both], c(spiegel.de = 3L, zeit.de = 2L))
  expect_equal(cu$chunk, 5L)
  expect_error(run(outlets = "spiegel.de", per_outlet = c(spiegel.de = 3, zeit.de = 1)), "not among the outlets")

  # which open links: one spiegel link failed before (retry)
  first <- test_query(con, "SELECT link_id FROM links.links WHERE url = 'https://www.spiegel.de/a01'")$link_id
  test_exec(con, "UPDATE links.links SET status = 'retry', status_reason = 'network_error', attempts = 1, last_attempt_at = now()
                  WHERE link_id = $1", first)
  expect_equal(run(outlets = both, size = 50, statuses = "retry")$eligible, 1L)
  expect_equal(run(outlets = both, size = 50, statuses = "pending")$eligible, 11L)

  # a run records its shape (the gate refuses the home network, so no request is sent)
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  home <- function(...) list(ok = TRUE, ip = "203.0.113.50", org = "AS3320 Deutsche Telekom AG", country = "DE", latency_ms = 1L, error = NA)
  res <- articles_run(con, as.Date("2025-01-01"), as.Date("2025-02-23"), outlets = both, size = 6, spread = "equal",
                      link_order = "oldest", lookup = home, spool_dir = file.path(tempdir(), "spool_shape"),
                      raw_root_dir = file.path(tempdir(), "raw_shape"), started_by = "test")
  expect_equal(res$status, "failed")
  p <- jsonlite::fromJSON(test_query(con, "SELECT parameters::text AS p FROM ops.runs WHERE run_id = $1", res$run_id)$p)
  expect_equal(p$spread, "equal"); expect_equal(p$link_order, "oldest"); expect_equal(p$statuses, c("pending", "retry"))
  expect_equal(p$quota[both], list(spiegel.de = 4L, zeit.de = 2L))           # jsonb orders keys its own way
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1", res$run_id)$n, 0)
})
