# Tests for the dashboard's pure logic (no database, no browser): the checks that
# decide whether a start button is enabled, table rendering, the coverage heatmap.

app_env <- local({
  env <- new.env(parent = globalenv())
  suppressWarnings(suppressPackageStartupMessages(library(shiny)))  # "built under R 4.2.3" is harmless
  sys.source(here::here("assets", "r", "nm_style.R"), envir = env)
  for (f in c("components.R", "data_access.R", "job_watch.R", "run_progress.R", "tabs/scrape_links.R",
              "tabs/scrape_articles.R", "tabs/overview.R")) {
    sys.source(here::here("app", f), envir = env)
  }
  env
})

test_that("the links form blocks when everything is collected or the home network is missing", {
  chk <- app_env$scrape_links_checks
  cov <- data.frame(outlet = c("a.de", "b.de"), days_requested = 10, days_collected = c(10, 10))
  today <- as.Date("2026-12-09")
  ok <- chk(as.Date("2026-11-01"), as.Date("2026-11-10"), c("a.de", "b.de"), 2, cov, today)
  expect_false(ok$ok)                                    # all collected: blocked (Zorbey 2026-12-09)
  cov$days_collected <- c(10, 3)
  expect_true(chk(as.Date("2026-11-01"), as.Date("2026-11-10"), c("a.de", "b.de"), 2, cov, today)$ok)
  no_home <- chk(as.Date("2026-11-01"), as.Date("2026-11-10"), c("a.de", "b.de"), 2, cov, today, vpn_ready = FALSE)
  expect_false(no_home$ok)
  expect_match(no_home$hint, "home network")
  expect_false(chk(as.Date("2026-11-10"), as.Date("2026-11-01"), "a.de", 2, cov, today)$ok)   # reversed dates
})

test_that("the articles form needs dates, domains, a size and open links", {
  chk <- app_env$scrape_articles_checks
  plan <- data.frame(domain = c("a.de", "b.de"), pending = c(5, 0), retry = c(1, 0), parse_failure = 0, waiting_backoff = c(0, 2))
  d1 <- as.Date("2025-01-01"); d2 <- as.Date("2025-01-31")
  expect_true(chk(d1, d2, c("a.de", "b.de"), 2, 200L, plan)$ok)
  expect_false(chk(d1, d2, c("a.de", "b.de"), 2, NA_integer_, plan)$ok)
  expect_false(chk(d1, d2, character(), 2, 200L, plan)$ok)
  expect_false(chk(d1, d2, c("a.de", "b.de"), 2, 200L, plan, vpn_ready = FALSE)$ok)
  empty <- transform(plan, pending = 0, retry = 0)
  res <- chk(d1, d2, c("a.de", "b.de"), 2, 200L, empty)
  expect_false(res$ok)
  expect_true(any(vapply(res$items, function(i) grepl("back-off", i$detail), TRUE)))
})

test_that("the articles form counts only the chosen kinds, previews the spread and warns about a one-domain tail (ART-11)", {
  chk <- app_env$scrape_articles_checks
  plan <- data.frame(domain = c("a.de", "b.de"), pending = c(5, 0), retry = c(1, 0), parse_failure = c(0, 4), waiting_backoff = 0)
  d1 <- as.Date("2025-01-01"); d2 <- as.Date("2025-01-31")
  expect_equal(app_env$scrape_articles_open(plan, c("pending", "parse_failure")), c(a.de = 5, b.de = 4))
  expect_equal(app_env$scrape_articles_open(plan, character()), c(a.de = 0, b.de = 0))
  only_retry <- chk(d1, d2, c("a.de", "b.de"), 2, 1L, plan, statuses = "retry")
  expect_true(only_retry$ok)
  expect_true(any(vapply(only_retry$items, function(i) grepl("^1 links can be scraped \\(1 retry\\)", i$detail), TRUE)))
  none <- chk(d1, d2, c("a.de", "b.de"), 2, 5L, plan, statuses = character())
  expect_false(none$ok); expect_match(none$hint, "which open links")
  custom_zero <- chk(d1, d2, c("a.de", "b.de"), 2, 0L, plan, spread = "custom", alloc = c(a.de = 0L, b.de = 0L))
  expect_false(custom_zero$ok)
  expect_true(any(vapply(custom_zero$items, function(i) grepl("at least one domain", i$detail), TRUE)))
  # one domain far bigger: the end of the run hits it back to back
  tail <- app_env$scrape_articles_tail(c(big.de = 900, small.de = 100))
  expect_equal(tail, list(domain = "big.de", n = 800))
  expect_null(app_env$scrape_articles_tail(c(a.de = 500, b.de = 480)))
  big <- data.frame(domain = c("big.de", "small.de"), pending = c(5000, 100), retry = 0, parse_failure = 0, waiting_backoff = 0)
  warned <- chk(d1, d2, c("big.de", "small.de"), 2, 1000L, big, alloc = c(big.de = 900L, small.de = 100L))
  expect_true(warned$ok)
  expect_true(any(vapply(warned$items, function(i) i$state == "info" && grepl("last 800 requests all go to big.de", i$detail), TRUE)))
  expect_match(app_env$scrape_articles_alloc_text(c(a.de = 300, b.de = 300, c.de = 120), c(a.de = 900, b.de = 400, c.de = 120), "equal"),
               "takes 720 of 1,420 open links, from 3 of 3 domains. Up to 300 each; 1 domain with fewer open links gives all of them")
  expect_match(app_env$scrape_articles_alloc_text(c(a.de = 7, b.de = 3), c(a.de = 70, b.de = 30), "proportional"),
               "Between 3 and 7 per domain \\(the run may differ")
})

test_that("tables format numbers, percents and missing values; kinds and durations read well", {
  html <- as.character(app_env$app_table(data.frame(a = "x", n = 1234567, p = 0.5, m = NA),
                                         c(a = "A", n = "N", p = "P", m = "M"), numeric = c("n", "m"), percent = "p"))
  expect_match(html, "1,234,567"); expect_match(html, "50.0%"); expect_match(html, "–")
  expect_match(as.character(app_env$app_table(data.frame(), c(a = "A"))), "Nothing to show")
  expect_equal(app_env$app_fmt_kind("parser_check"), "Parser check")
  expect_equal(app_env$overview_fmt_duration(7300), "2 h 2 min")
  expect_equal(app_env$overview_fmt_duration(NA), "–")
})

test_that("the coverage heatmap marks days without links as missing and keeps zero white", {
  d <- data.frame(domain = c("a.de", "a.de", "b.de"), day = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01")),
                  links = c(5, 4, 3), articles = c(5, 0, 3), paywalled = 0)
  p <- app_env$overview_heatmap(d, as.Date("2025-01-01"), as.Date("2025-01-03"))
  expect_s3_class(p, "ggplot")
  g <- p$data
  expect_equal(nrow(g), 6)                                           # 2 outlets x 3 days
  expect_equal(g$value[g$domain == "a.de" & g$day == as.Date("2025-01-02")], 0)    # links, no article: zero
  expect_true(is.na(g$value[g$domain == "b.de" & g$day == as.Date("2025-01-03")])) # no link: missing
  expect_silent(ggplot2::ggplot_build(p))
})

test_that("the coverage chart's links view, short outlet names and the colour cap (APP-10)", {
  d <- data.frame(domain = c("a.de", "a.de", "faz.net", "faz.net"),
                  day = as.Date(c("2025-01-01", "2025-01-02", "2025-01-01", "2025-01-03")),
                  links = c(5, 0, 30, 2), articles = c(5, 0, 1, 0), paywalled = 0)
  p <- app_env$overview_heatmap(d, as.Date("2025-01-01"), as.Date("2025-01-03"), show = "links")
  g <- p$data
  expect_equal(levels(g$outlet), c("a", "faz"))                              # sorted by links, no top-level domain
  expect_equal(g$value[g$domain == "faz.net" & g$day == as.Date("2025-01-01")], 30)   # every link, scraped or not
  expect_true(is.na(g$value[g$domain == "a.de" & g$day == as.Date("2025-01-02")]))   # no link that day: missing
  expect_match(p$labels$caption, "n = 37 links")
  expect_equal(levels(app_env$overview_heatmap(d, as.Date("2025-01-01"), as.Date("2025-01-03"))$data$outlet), c("faz", "a"))
  expect_silent(ggplot2::ggplot_build(p))
  expect_equal(app_env$overview_outlet_label(c("spiegel.de", "faz.net", "n-tv.de", "swr.de", "swr.at")),
               c("spiegel", "faz", "n-tv", "swr.de", "swr.at"))
  expect_true(is.na(app_env$overview_colour_cap(c(1:100, 150))))              # no extreme day: no cap
  cap <- app_env$overview_colour_cap(c(1:100, 20641))
  expect_true(cap > 90 && cap < 110)                                        # one extreme day: capped near the 99th percentile
})

test_that("live run progress: bars, states, the newspaper table and the status-strip chip (APP-8)", {
  bar <- as.character(app_env$app_progress_bar(8, 10, failed = 2))
  expect_match(bar, "width: 60.0%")                                  # 6 fetched fine
  expect_match(bar, "width: 20.0%")                                  # 2 failed, own segment
  expect_match(bar, "8 of 10 · 2 failed")
  expect_match(as.character(app_env$app_progress_bar(0, 0)), "0 of 0")   # no division by zero

  st <- app_env$app_links_state_from_db
  expect_equal(st("in_progress,fully_processed", 3, 0, 5, running = TRUE, wayback = TRUE), "crawling")
  expect_equal(st("fully_processed", 3, 0, 5, running = TRUE, wayback = TRUE), "wayback")   # no phase known: no check mark yet
  expect_equal(st("fully_processed", 3, 0, 5, running = FALSE, wayback = TRUE), "done")
  expect_equal(st("partially_processed_and_moved_to_retry", 1, 1, 1, running = FALSE, wayback = TRUE), "done_errors")
  expect_equal(st("excluded_at_input", 0, 0, 0, running = TRUE, wayback = TRUE), "skipped")

  progress <- '{"phase": "second_crawl", "wayback": true, "crawls_done": 3, "crawls": 4, "requests": 120,
    "outlets": [{"domain": "bild.de", "state": "done", "sitemaps": 3, "sitemaps_done": 3, "files": 13, "files_done": 13,
                 "files_failed": 0, "links_window": 10727, "links_clean": 10500},
                {"domain": "zeit.de", "state": "crawling", "sitemaps": 1, "sitemaps_done": 0, "files": 40, "files_done": 12,
                 "files_failed": 1, "links_window": 900, "links_clean": 880}]}'
  run <- list(run_id = 1, kind = "links", status = "running", window_from = as.Date("2025-03-01"),
              window_to = as.Date("2025-03-31"), heartbeat_at = Sys.time(), parameters = list(pass = "main", wayback = TRUE),
              progress = app_env$app_parse_json(progress))
  rows <- app_env$app_links_progress_rows(run)
  expect_equal(attr(rows, "source"), "run")
  html <- as.character(app_env$app_run_progress_body(run))
  expect_match(html, "Second crawl")                                 # the phase while it runs
  expect_match(html, "1 of 2")                                       # newspapers done
  expect_match(html, "11,380")                                       # clean links over all newspapers
  expect_match(html, "circle-check")                                 # the check mark of bild.de
  expect_match(html, "12 of 40 · 1 failed")

  runs <- data.frame(run_id = 157, kind = "links", label = "x", started_at = Sys.time(), heartbeat_at = Sys.time(),
                     progress = progress)
  chip <- as.character(app_env$app_running_jobs_ui(runs))
  expect_match(chip, 'data-run-id="157"')
  expect_match(chip, "1 of 2 newspapers done")
  old <- transform(runs, progress = '{"crawls": 136, "requests": 585, "crawls_done": 95}')
  expect_match(as.character(app_env$app_running_jobs_ui(old)), "95 of 136 sitemaps")   # runs from before APP-8
})
