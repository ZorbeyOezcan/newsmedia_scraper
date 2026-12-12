# Tests for the dashboard's pure logic (no database, no browser): the checks that
# decide whether a start button is enabled, table rendering, the coverage heatmap.

app_env <- local({
  env <- new.env(parent = globalenv())
  suppressWarnings(suppressPackageStartupMessages(library(shiny)))  # "built under R 4.2.3" is harmless
  sys.source(here::here("assets", "r", "nm_style.R"), envir = env)
  for (f in c("components.R", "data_access.R", "job_watch.R", "run_progress.R", "tabs/scrape_links.R",
              "tabs/scrape_wayback.R", "tabs/scrape_articles.R", "tabs/overview.R", "tabs/analytics_completeness.R")) {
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
  expect_equal(levels(g$outlet), c("faz", "a"))                   # alphabetical from the top (first level = bottom row), no top-level domain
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

test_that("domains are listed alphabetically everywhere (Zorbey 2026-12-12)", {
  expect_equal(app_env$app_sort_domains(c("zeit.de", "news.de", "n-tv.de", "Bild.de", "a.de")),
               c("a.de", "Bild.de", "n-tv.de", "news.de", "zeit.de"))      # byte order like ORDER BY domain, case ignored
  # the newspaper table of a run, whatever order the run wrote its progress in
  progress <- '{"phase": "crawl", "outlets": [
    {"domain": "zeit.de", "state": "crawling", "sitemaps": 1, "sitemaps_done": 0, "files": 4, "files_done": 1, "files_failed": 0, "links_window": 9, "links_clean": 9},
    {"domain": "bild.de", "state": "done", "sitemaps": 1, "sitemaps_done": 1, "files": 2, "files_done": 2, "files_failed": 0, "links_window": 5, "links_clean": 5}]}'
  run <- list(run_id = 2, kind = "links", status = "running", window_from = as.Date("2025-03-01"), window_to = as.Date("2025-03-31"),
              heartbeat_at = Sys.time(), parameters = list(pass = "main"), progress = app_env$app_parse_json(progress))
  html <- as.character(app_env$app_links_progress_ui(run))
  expect_lt(regexpr("bild.de", html, fixed = TRUE), regexpr("zeit.de", html, fixed = TRUE))
})

test_that("the database box: activity messages, run summaries and runs that look dead (APP-13)", {
  expect_equal(app_env$app_fmt_days(as.Date("2025-01-01"), as.Date("2025-03-03")), "62 days")
  expect_equal(app_env$app_fmt_days(as.Date("2025-01-01"), as.Date("2025-01-01")), "1 day")
  expect_equal(app_env$app_fmt_id(176), "176")

  # what app_query() tells the browser: a start and an end with the time it took and whether it worked
  box <- new.env()
  box$sent <- list()
  fake_session <- list(sendCustomMessage = function(type, message) box$sent <- c(box$sent, list(c(type = type, message))))
  expect_false(app_env$app_activity_send("start", "Loading 3 days"))            # no session (page being built): nothing sent
  shiny::withReactiveDomain(fake_session, {
    app_env$app_activity_send("start", "Loading 3 days of links per outlet and day")
    app_env$app_activity_send("end", "Loading 3 days of links per outlet and day", ok = TRUE, started = Sys.time() - 0.25)
  })
  expect_equal(vapply(box$sent, function(m) m$type, ""), c("nm-db-activity", "nm-db-activity"))
  expect_equal(box$sent[[1]]$state, "start")
  expect_equal(box$sent[[1]]$text, "Loading 3 days of links per outlet and day")
  expect_true(box$sent[[2]]$ok)
  expect_true(box$sent[[2]]$ms >= 250 && box$sent[[2]]$ms < 5000)

  # a query that fails still ends its activity (ok = FALSE); a quiet one sends nothing
  box$sent <- list()
  assign("db_connect", function(...) stop("no database here"), envir = app_env)
  withr::defer(rm("db_connect", envir = app_env))
  shiny::withReactiveDomain(fake_session, {
    expect_null(app_env$app_try_query("SELECT 1", what = "Checking the alerts"))
    expect_null(app_env$app_try_query("SELECT 1", quiet = TRUE))
  })
  expect_equal(length(box$sent), 2)
  expect_equal(box$sent[[2]]$state, "end")
  expect_false(box$sent[[2]]$ok)

  # what a run has done so far
  s <- app_env$app_run_summary('{"done": 120, "total": 500, "requests": 130}')
  expect_equal(c(s$done, s$total), c(120, 500)); expect_equal(s$text, "120 of 500 links")
  s <- app_env$app_run_summary('{"phase": "wayback_recheck", "outlets": [{"domain": "ndr.de", "state": "wayback"},
                                                                         {"domain": "tagesspiegel.de", "state": "done"}]}')
  expect_equal(c(s$done, s$total), c(1, 2)); expect_equal(s$phase, "wayback_recheck")
  expect_true(is.na(app_env$app_run_summary('{"requests": 7}')$total))
  expect_equal(app_env$app_run_summary(NA_character_)$text, "starting")

  # the runs part of the box: none, a healthy run with a bar, a run whose process is gone
  expect_match(as.character(app_env$app_db_box_runs_ui(data.frame())), "No scrape run active")
  runs <- data.frame(run_id = 176, kind = "links", label = "Links 2025-03-01 to 2025-12-31 (Wayback recovery)",
                     parameters = '{"pass": "wayback"}', started_at = Sys.time() - 3600, heartbeat_at = Sys.time() - 60,
                     progress = '{"phase": "wayback_recheck", "outlets": [{"domain": "ndr.de", "state": "wayback"},
                                                                         {"domain": "tagesspiegel.de", "state": "done"}]}',
                     stalled = FALSE, alive = TRUE)
  html <- as.character(app_env$app_db_box_runs_ui(runs))
  expect_match(html, 'data-run-id="176"')
  expect_match(html, "Links run 176 \\(Wayback pass\\)")
  expect_match(html, "re-checking urlsets")                          # the phase
  expect_match(html, "1 of 2 newspapers")                            # the bar's label
  expect_match(html, "width: 50.0%")
  dead <- transform(runs, alive = FALSE, stalled = TRUE)
  expect_match(as.character(app_env$app_db_box_runs_ui(dead)), "process gone")
  expect_match(as.character(app_env$app_running_jobs_ui(dead)), "process gone")   # the status strip says it too
  stalled <- transform(runs, alive = NA, stalled = TRUE, heartbeat_at = Sys.time() - 3 * 3600)
  expect_match(as.character(app_env$app_db_box_runs_ui(stalled)), "no heartbeat since 3 h ago")
  expect_match(as.character(app_env$app_db_box(shiny::tags$span("runs"))), 'id="nm-dbbox"')
})

test_that("the Wayback form: checks, why a run is required, the marks and the run report column (WB-4, WB-5)", {
  settings <- list(links = list(wayback = list(estimate_versions_per_lookup = 8, min_interval_seconds = 3)))
  plan <- data.frame(domain = c("bild.de", "swr.de", "zeit.de"), lookups = c(4, 10, 2), open = c(0, 10, 2),
                     open_backfill = c(0, 1, 2), open_recheck = c(0, 9, 0), open_recovery = 0, verdict = "incomplete",
                     due = c(FALSE, TRUE, FALSE), required_by = c(NA, '["listed","late_crawl"]', NA), last_pass = NA)
  chosen <- cbind(plan, wayback_estimate(plan$open, settings))
  expect_equal(chosen$requests, c(0, 90, 18))                                   # one CDX call + about 8 versions per lookup

  ok <- app_env$scrape_wayback_checks(166, chosen, busy = data.frame(), vpn_ready = TRUE, settings = settings)
  expect_true(ok$ok)
  expect_true(any(vapply(ok$items, function(i) i$state == "info" && grepl("does not require a Wayback run for zeit.de", i$detail), TRUE)))
  busy <- app_env$scrape_wayback_checks(166, chosen, busy = data.frame(run_id = 177, kind = "links", label = "Wayback pass"),
                                        settings = settings)
  expect_false(busy$ok)
  expect_match(busy$hint, "other archive.org run")
  none <- app_env$scrape_wayback_checks(166, chosen[1, ], busy = NULL, settings = settings)        # bild.de: every lookup done
  expect_false(none$ok)
  expect_true(any(vapply(none$items, function(i) i$label == "Nothing to look up", TRUE)))
  expect_false(app_env$scrape_wayback_checks(NA_real_, NULL, NULL)$ok)
  unread <- app_env$scrape_wayback_checks(166, NULL, NULL)
  expect_true(any(vapply(unread$items, function(i) grepl("db_migrate.R", i$detail), TRUE)))     # views of WB-7 not applied yet
  expect_match(app_env$scrape_wayback_summary(chosen, settings), "12 open lookups for 2 domains: about 108 requests")

  expect_equal(app_env$scrape_wayback_why('["listed","late_crawl"]'), "sitemap does not reach back, crawled late")
  expect_null(app_env$scrape_wayback_why(NA))
  expect_match(as.character(app_env$scrape_wayback_required_badge(TRUE, 10, 10, '["volume"]')), "required")
  expect_match(as.character(app_env$scrape_wayback_required_badge(TRUE, 10, 10, '["volume"]')), "low volume")
  expect_match(as.character(app_env$scrape_wayback_required_badge(FALSE, 0, 4)), "done")
  expect_match(as.character(app_env$scrape_wayback_required_badge(FALSE, 2, 2)), "not required")
  ch <- app_env$scrape_wayback_run_choices(data.frame(run_id = 166, window_from = as.Date("2025-03-01"), window_to = as.Date("2025-12-31"),
                                                      outlets = 48, with_wayback = TRUE))
  expect_equal(unname(ch), "166")
  expect_equal(names(ch), "Run 166 · 2025-03-01 to 2025-12-31 · 48 outlets · with Wayback steps")
  expect_match(as.character(app_env$scrape_links_outlet_label("swr.de")), 'class="nm-wbmark" data-outlet="swr.de"')
  expect_match(as.character(app_env$scrape_wayback_outlet_label("zeit.de", "done")), 'data-outlet="zeit.de" data-state="done"')
  expect_equal(app_env$scrape_wayback_states(plan), c("done", "due", "none"))     # built into the labels (no race with the message)

  # the links form marks the domains whose Wayback check is open for the chosen days
  open <- data.frame(domain = c("swr.de", "swr.de", "zeit.de"), run_id = c(166, 172, 166),
                     window_from = as.Date(c("2025-03-01", "2025-01-01", "2025-03-01")),
                     window_to = as.Date(c("2025-12-31", "2025-02-23", "2025-12-31")), open = 1, due = c(FALSE, TRUE, FALSE))
  expect_equal(app_env$scrape_links_wayback_marks(open, as.Date("2025-02-01"), as.Date("2025-03-15")), list(swr.de = "due", zeit.de = "open"))
  expect_equal(app_env$scrape_links_wayback_marks(open, as.Date("2026-01-01"), as.Date("2026-01-31")), list())
  expect_equal(app_env$scrape_links_wayback_marks(NULL, as.Date("2025-01-01"), as.Date("2025-01-31")), list())

  # the run report's Wayback column
  expect_match(as.character(app_env$app_links_wayback_badge("{wayback_required,too_few_links}", NA, 26, 27)), "due")
  expect_match(as.character(app_env$app_links_wayback_badge("{wayback_failed}", NA, 3, 4)), "due")          # checks before WB-7
  expect_match(as.character(app_env$app_links_wayback_badge(NA, "{wayback_not_checked}", 1, 1)), "not checked")
  expect_match(as.character(app_env$app_links_wayback_badge(NA, NA, 0, 5)), "checked")
  expect_equal(app_env$app_links_wayback_badge(NA, NA, 0, 0), "–")
})

test_that("Domain Completeness counts per day, week and month and finds the holes (APP-15)", {
  e <- app_env
  from <- as.Date("2025-01-06")                          # a Monday
  to <- as.Date("2025-02-16")                            # a Sunday: six complete weeks
  days <- seq(from, to, by = "day")
  weekend <- format(days, "%u") %in% c("6", "7")
  daily <- data.frame(domain = "a.de", day = days, links = ifelse(weekend, 30, 100),
                      raw_articles = ifelse(weekend, 30, 100), clean_articles = 2)
  daily$links[days == as.Date("2025-01-15")] <- 20       # a Wednesday under half the usual Wednesday
  daily$links[days == as.Date("2025-01-22")] <- 0        # an empty Wednesday
  daily <- daily[daily$day != as.Date("2025-01-22"), ]   # the database returns no row for an empty day
  grid <- e$analytics_completeness_grid(daily, from, to, c("b.de", "a.de"))
  expect_equal(nrow(grid), 2 * 3 * length(days))         # every domain x measure x day
  expect_equal(sum(grid$n[grid$domain == "b.de"]), 0)    # a domain without data is all zeros
  expect_equal(grid$n[grid$domain == "a.de" & grid$measure == "links" & grid$day == as.Date("2025-01-22")], 0)

  # days: compared with the same weekday, so quiet weekends are no holes
  pd <- e$analytics_completeness_periods(grid, "day")
  a <- pd[pd$domain == "a.de" & pd$measure == "links", ]
  expect_equal(a$state[a$start == as.Date("2025-01-15")], "thin")
  expect_equal(a$state[a$start == as.Date("2025-01-22")], "none")
  expect_true(all(a$state[format(a$start, "%u") %in% c("6", "7")] == "ok"))
  expect_true(all(pd$state[pd$measure == "clean_articles"] == "few"))   # 2 a day: too few to judge
  expect_true(all(pd$state[pd$domain == "b.de"] == "few"))
  expect_equal(nrow(e$analytics_completeness_periods(grid[0, ], "day")), 0)

  # weeks: six complete weeks; the week with the empty Wednesday (no row at all) is not thin (still over half)
  pw <- e$analytics_completeness_periods(grid, "week")
  w <- pw[pw$domain == "a.de" & pw$measure == "raw_articles", ]
  expect_equal(nrow(w), 6)
  expect_equal(w$n, c(560, 560, 460, 560, 560, 560))
  expect_equal(w$average[1], mean(w$n))
  expect_true(all(w$state == "ok"))
  # a range cut mid-week: the edge weeks are partial and not judged; weeks of 4+ days are not special
  cut <- e$analytics_completeness_grid(daily, as.Date("2025-01-08"), as.Date("2025-02-11"), "a.de")
  pw2 <- e$analytics_completeness_periods(cut, "week")
  pw2 <- pw2[pw2$measure == "links", ]
  expect_equal(pw2$state[c(1, nrow(pw2))], c("partial", "partial"))
  expect_equal(pw2$start[1], as.Date("2025-01-08"))     # clipped to the range
  expect_equal(pw2$days_in[c(1, nrow(pw2))], c(5L, 2L))

  # months: an empty month is a hole, judged per day of the month
  mdays <- seq(as.Date("2025-01-01"), as.Date("2025-04-30"), by = "day")
  md <- data.frame(domain = "a.de", day = mdays, links = ifelse(format(mdays, "%m") == "03", 0, 50),
                   raw_articles = 50, clean_articles = 50)
  pm <- e$analytics_completeness_periods(e$analytics_completeness_grid(md, min(mdays), max(mdays), "a.de"), "month")
  lm <- pm[pm$measure == "links", ]
  expect_equal(lm$days_in, c(31L, 28L, 31L, 30L))
  expect_equal(lm$state, c("ok", "ok", "none", "ok"))
  expect_equal(lm$average[1], mean(c(31, 28, 0, 30) * 50))
  expect_equal(e$analytics_completeness_where(lm, "month"), "2025-03 nothing")
  expect_equal(e$analytics_completeness_where(pm[pm$measure == "raw_articles", ], "month"), "no holes")

  # statistics per domain and measure
  st <- e$analytics_completeness_stats(grid)
  sa <- st[st$domain == "a.de" & st$measure == "links", ]
  expect_equal(sa$total, sum(daily$links))
  expect_equal(sa$per_day, sum(daily$links) / length(days))
  expect_equal(sa$empty_days, 1L)
  expect_equal(sa$thin_days, 1L)
  expect_equal(sa$per_month, NA_real_)                   # no complete month in the range
  expect_true(is.na(st$thin_days[st$domain == "b.de" & st$measure == "links"]))   # nothing judged

  # small helpers
  expect_equal(e$analytics_completeness_check(as.Date(NA), to, "a.de"), "Choose a start and an end date.")
  expect_match(e$analytics_completeness_check(to, from, "a.de"), "after the end")
  expect_match(e$analytics_completeness_check(from, to, character()), "at least one domain")
  expect_null(e$analytics_completeness_check(from, to, "a.de"))
  expect_equal(e$analytics_completeness_unit_default(from, from + 60), "day")
  expect_equal(e$analytics_completeness_unit_default(from, from + 400), "week")
  expect_equal(e$analytics_completeness_unit_default(from, from + 1000), "month")
  expect_equal(e$analytics_completeness_fmt(4.25), "4.2")
  expect_equal(e$analytics_completeness_fmt(1234.4), "1,234")
  expect_equal(e$analytics_completeness_fmt(NA), "\u2013")

  # chart and table build; domains alphabetical
  g <- e$analytics_completeness_chart(pd, from, to, "day", c("links", "clean_articles"))
  expect_s3_class(g, "ggplot")
  expect_silent(ggplot2::ggplot_build(g))
  expect_equal(levels(g$data$row), c("a.de", "b.de"))
  expect_equal(levels(g$data$col), c("Links", "Clean articles"))
  html <- as.character(e$analytics_completeness_table(st, pd, "day"))
  expect_lt(regexpr("a.de", html, fixed = TRUE), regexpr("b.de", html, fixed = TRUE))
  expect_match(html, "2025-01-15 29 %, 2025-01-22 nothing", fixed = TRUE)   # 20 of the usual Wednesday's 70
  expect_match(as.character(e$analytics_completeness_dialog(shiny::NS("x"), list(domains = c("a.de", "b.de"), from = from, to = to), "week")),
               "modal-fullscreen")
})
