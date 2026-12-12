# Completeness check of links runs (LINKS-8): the verdict per newspaper, what counts as
# collected, the lost-connection guard, the Wayback give-up and the Q-08 status fix.

#' A links run of one outlet with `per_day` links on every day of the window (except skip),
#' a crawl of the outlet's sitemap and one urlset (or an index with one urlset) holding them.
#' @param started when the run started (default: the day after the window, a crawl right after it;
#'   later than 90 days makes open Wayback lookups required, WB-7)
#' @param pass main, retry or wayback (a pass needs `parent`)
#' @return list(run, crawl, root, leaf)
cmp_run <- function(con, base, from, to, per_day, legacy = FALSE, wayback = FALSE, skip = character(),
                    crawl_status = "fully_processed", root_ok = TRUE, index = FALSE, prefix = "p", parent = NA,
                    started = NULL, pass = if (is.na(parent)) "main" else "retry") {
  params <- as.character(jsonlite::toJSON(c(list(pass = pass, wayback = wayback),
                                            if (legacy) list(legacy = TRUE)), auto_unbox = TRUE))
  run <- test_query(con, "
    INSERT INTO ops.runs (kind, status, started_at, finished_at, window_from, window_to, started_by, parameters, parent_run_id)
    VALUES ('links', 'done', coalesce($5::timestamptz, ($2::date + 1)::timestamptz), now(), $1::date, $2::date, 'test',
            $3::jsonb, $4::bigint) RETURNING run_id",
    as.character(from), as.character(to), params, as.numeric(parent),
    if (is.null(started)) NA_character_ else as.character(started))$run_id
  crawl <- test_query(con, "
    INSERT INTO links.sitemap_crawls (run_id, sitemap_id, pass, status, started_at, finished_at)
    VALUES ($1, $2, $3, $4, now(), now()) RETURNING crawl_id",
    run, base$sitemap, pass, crawl_status)$crawl_id
  surl <- test_query(con, "SELECT url FROM config.sitemaps WHERE sitemap_id = $1", base$sitemap)$url
  root <- if (root_ok) {
    test_query(con, "
      INSERT INTO links.sitemap_nodes (crawl_id, url, root_tag, processing_status, range_check, first_seen_at, source)
      VALUES ($1, $2, $3, $4, $5, now(), $6) RETURNING node_id",
      crawl, surl, if (index) "sitemapindex" else "urlset", if (index) "all_child_links_processed" else "scraped",
      if (index) "unknown" else "in_range", if (is.na(parent)) "live" else "retry")$node_id
  } else {
    test_query(con, "
      INSERT INTO links.sitemap_nodes (crawl_id, url, root_tag, processing_status, error_category, first_seen_at, source)
      VALUES ($1, $2, 'unknown', 'response_error', 'response_error', now(), 'live') RETURNING node_id", crawl, surl)$node_id
  }
  leaf <- root
  if (index) {
    leaf <- test_query(con, "
      INSERT INTO links.sitemap_nodes (crawl_id, parent_node_id, url, root_tag, processing_status, range_check, first_seen_at)
      VALUES ($1, $2, $3, 'urlset', 'scraped', 'in_range', now()) RETURNING node_id",
      crawl, root, paste0(surl, "-", prefix, "-child.xml"))$node_id
  }
  if (root_ok && per_day > 0) {
    dom <- test_query(con, "SELECT domain FROM config.outlets WHERE outlet_id = $1", base$outlet)$domain
    test_exec(con, "
      WITH d AS (
        SELECT g::date AS day FROM generate_series($1::date, $2::date, interval '1 day') g
        WHERE NOT (to_char(g, 'YYYY-MM-DD') = ANY ($3::text[]))),
      n AS (SELECT day, i FROM d CROSS JOIN generate_series(1, $4::int) i),
      l AS (
        INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at, lastmod_first, lastmod_latest)
        SELECT format('https://www.%s/%s/%s-%s', $5::text, $6::text, to_char(day, 'YYYYMMDD'), i), $7::bigint, $8::bigint, now(),
               $8::bigint, now(), day, day FROM n
        RETURNING link_id, url, lastmod_first)
      INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, lastmod_raw, lastmod_date, seen_at)
      SELECT link_id, $8::bigint, $9::bigint, url, lastmod_first::text, lastmod_first, now() FROM l",
      as.character(from), as.character(to), paste0("{", paste(skip, collapse = ","), "}"), as.integer(per_day),
      dom, prefix, base$outlet, run, leaf)
  }
  list(run = run, crawl = crawl, root = root, leaf = leaf)
}

#' One Wayback CDX request of a node (valid or a network error)
cmp_cdx <- function(con, run, node, outlet, seq, ok = TRUE) {
  test_exec(con, "
    INSERT INTO ops.requests (run_id, local_seq, stage, url, outlet_id, node_id, requested_at, status_code, outcome, route)
    VALUES ($1, $2, 'links', 'https://web.archive.org/cdx/search/cdx?url=x&output=json', $3, $4, now(), $5::smallint, $6, 'none')",
    run, seq, outlet, node, if (ok) 200L else NA_integer_, if (ok) "valid" else "network_error")
}

cmp_verdict <- function(con, run, settings = config_read_settings()) {
  links_completeness_check(con, run, settings)
  test_query(con, "SELECT verdict, reasons::text AS reasons, warnings::text AS warnings, per_day, expected_per_day, share,
                          zero_days, links_window, explanation, collected, wayback_due, wayback_failed,
                          details->'wayback_required_by' AS required_by
                   FROM dashboard.links_completeness WHERE run_id = $1", run)
}

test_that("a newspaper is complete only with every file read, Wayback done and its usual number of links", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base(con, "spiegel.de")
  ref <- cmp_run(con, base, "2025-01-01", "2025-02-23", 30, legacy = TRUE, prefix = "ref")   # thesis-like reference: 30 a day

  ok <- cmp_run(con, base, "2025-03-01", "2025-03-31", 28, wayback = TRUE, index = TRUE, prefix = "ok")
  cmp_cdx(con, ok$run, ok$root, base$outlet, 1)
  v <- cmp_verdict(con, ok$run)
  expect_equal(v$verdict, "complete")
  expect_equal(v$expected_per_day, 30)
  expect_equal(v$links_window, 28 * 31)
  expect_true(v$collected)
  expect_true(is.na(v$explanation))

  # another window like it, but the Wayback lookup failed (lost connection): crawled right after the
  # window with its usual volume, so no reason to require it (WB-1): complete, with a warning
  wb <- cmp_run(con, base, "2025-11-01", "2025-11-30", 28, wayback = TRUE, index = TRUE, prefix = "wb")
  cmp_cdx(con, wb$run, wb$root, base$outlet, 1, ok = FALSE)
  v <- cmp_verdict(con, wb$run)
  expect_equal(v$verdict, "complete")
  expect_equal(v$warnings, "{wayback_not_checked}")
  expect_match(v$explanation, "Wayback Machine not checked \\(1 of 1 lookups open\\); not required")
  expect_true(v$collected)
  expect_false(v$wayback_due)

  # Zorbey's example: a month with a few links where hundreds are usual
  few <- cmp_run(con, base, "2025-04-01", "2025-04-30", 5, prefix = "few")
  v <- cmp_verdict(con, few$run)
  expect_equal(v$verdict, "incomplete")
  expect_match(v$reasons, "too_few_links")
  expect_false(grepl("wayback", v$reasons))                  # no Wayback lookup to do (no index, nothing out of range)
  expect_true(is.na(v$warnings) || !grepl("wayback", v$warnings))
  expect_match(v$explanation, "5 links a day, usually 28 \\(18 %\\)")   # reference: March (28) and the thesis (30)

  # days without any link for a newspaper with 30 a day (the red heatmap tiles)
  gap <- cmp_run(con, base, "2025-05-01", "2025-05-31", 30, wayback = TRUE, skip = c("2025-05-10", "2025-05-11"), prefix = "gap")
  v <- cmp_verdict(con, gap$run)
  expect_equal(v$reasons, "{days_without_links}")
  expect_equal(v$zero_days, 2)
  expect_match(v$explanation, "2 day\\(s\\) without any link \\(2025-05-10, 2025-05-11\\)")

  # a month far below the usual volume and below the run's other months
  low <- cmp_run(con, base, "2025-06-01", "2025-08-31", 30, wayback = TRUE, prefix = "low",
                 skip = format(seq(as.Date("2025-07-01"), as.Date("2025-07-25"), by = "day")))
  v <- cmp_verdict(con, low$run)
  expect_match(v$reasons, "low_months")
  expect_match(v$explanation, "2025-07 \\(21 % of usual\\)")

  # the sitemap answered 404: failed, nothing usable
  gone <- cmp_run(con, base, "2025-09-01", "2025-09-30", 0, root_ok = FALSE, crawl_status = "total_error", wayback = TRUE)
  test_exec(con, "
    WITH q AS (INSERT INTO ops.requests (run_id, local_seq, stage, url, outlet_id, node_id, requested_at, status_code, outcome, route)
               VALUES ($1, 1, 'links', 'https://www.spiegel.de/sitemap.xml', $2, $3, now(), 404, 'http_error_404', 'none')
               RETURNING request_id)
    UPDATE links.sitemap_nodes SET last_request_id = (SELECT request_id FROM q) WHERE node_id = $3", gone$run, base$outlet, gone$root)
  v <- cmp_verdict(con, gone$run)
  expect_equal(v$verdict, "failed")
  expect_match(v$reasons, "sitemap_unreachable")
  expect_match(v$reasons, "no_links")
  expect_match(v$explanation, "https://www.spiegel.de/sitemap.xml: http_error_404")

  # only complete (or accepted) runs count as collected; the legacy thesis run counts without a check
  collected <- test_query(con, "SELECT run_id FROM dashboard.links_crawled_outlets WHERE outlet_id = $1", base$outlet)$run_id
  expect_setequal(collected, c(ref$run, ok$run, wb$run))    # wb: its open lookup alone no longer blocks (WB-1)
  # the base fixture's run (not legacy, never checked) does not count
  expect_false(base$links_run %in% collected)

  # Zorbey accepts the gap month: it counts, the reasons stay visible
  links_completeness_accept(con, gap$run, "spiegel.de", "Server outage at the outlet, checked by hand")
  v <- test_query(con, "SELECT verdict, collected, reasons::text AS reasons, explanation FROM dashboard.links_completeness WHERE run_id = $1", gap$run)
  expect_equal(v$verdict, "accepted")
  expect_true(v$collected)
  expect_equal(v$reasons, "{days_without_links}")
  expect_match(v$explanation, "^accepted by hand: Server outage")
  expect_true(gap$run %in% test_query(con, "SELECT run_id FROM dashboard.links_crawled_outlets WHERE outlet_id = $1", base$outlet)$run_id)
  expect_error(links_completeness_accept(con, gap$run, "spiegel.de", " "), "note is required")

  # a complete or accepted window becomes a reference for later ones; an incomplete one does not
  later <- cmp_run(con, base, "2025-10-01", "2025-10-31", 30, wayback = TRUE, index = TRUE, prefix = "later")
  cmp_cdx(con, later$run, later$root, base$outlet, 1)
  chk <- links_completeness_check(con, later$run, config_read_settings())
  ref_to <- test_query(con, "SELECT reference_from, reference_to, reference_days FROM links.completeness_checks WHERE check_id = $1",
                       chk$check_id)
  expect_equal(ref_to$reference_to, as.Date("2025-05-31"))     # the accepted May run, nearest before the window
  expect_equal(ref_to$reference_days, 60)
  # nothing in the checks table is ever changed or deleted
  expect_error(test_exec(con, "DELETE FROM links.completeness_checks"), "guard|not allowed|refuse", ignore.case = TRUE)
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})

test_that("a Wayback run is required only with a reason: listed outlet, low volume, late crawl (WB-1, WB-7)", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base(con, "spiegel.de")
  cmp_run(con, base, "2025-01-01", "2025-02-23", 30, legacy = TRUE, prefix = "ref")          # usual volume: 30 a day
  s <- config_read_settings()
  s$links$completeness$wayback_required_outlets <- list()
  s$links$completeness$wayback_required_after_days <- 90L

  # a sitemap-only run (no Wayback steps), crawled right after the window, usual volume: complete
  quick <- cmp_run(con, base, "2025-03-01", "2025-03-31", 30, index = TRUE, prefix = "quick")
  v <- cmp_verdict(con, quick$run, s)
  expect_equal(v$verdict, "complete")
  expect_equal(v$warnings, "{wayback_not_checked}")
  expect_equal(v$wayback_failed, 1)                          # counted also without the Wayback steps
  expect_false(v$wayback_due)

  # the same outlet on the list of outlets whose sitemaps cannot reach back: required
  s_listed <- s
  s_listed$links$completeness$wayback_required_outlets <- list("spiegel.de")
  v <- cmp_verdict(con, quick$run, s_listed)
  expect_equal(v$verdict, "incomplete")
  expect_equal(v$reasons, "{wayback_required}")
  expect_true(v$wayback_due)
  expect_equal(as.character(v$required_by), '["listed"]')
  expect_match(v$explanation, "a Wayback run is required \\(its live sitemaps do not reach back over a past window\\) and 1 of 1 lookups are open")
  expect_match(v$explanation, sprintf("jobs/run_links.R --wayback-of %s --outlets spiegel.de", quick$run), fixed = TRUE)

  # crawled 200 days after the window ended: required (outlets remove items from their sitemaps)
  late <- cmp_run(con, base, "2025-04-01", "2025-04-30", 30, index = TRUE, prefix = "late", started = "2025-11-16 12:00:00+01")
  v <- cmp_verdict(con, late$run, s)
  expect_equal(v$reasons, "{wayback_required}")
  expect_match(v$explanation, "crawled 200 days after the window ended")

  # a required Wayback run left open for more than 7 days raises the alert wayback_due (WB-5)
  expect_equal(nrow(test_query(con, "SELECT 1 FROM dashboard.alerts_current WHERE rule = 'wayback_due'")), 0)
  test_exec(con, "
    INSERT INTO links.completeness_checks (run_id, outlet_id, checked_at, verdict, reasons, warnings, window_from, window_to,
                                           wayback_lookups, wayback_failed, details)
    SELECT run_id, outlet_id, now() - interval '8 days', verdict, reasons, warnings, window_from, window_to,
           wayback_lookups, wayback_failed, details
    FROM links.completeness_checks WHERE run_id = $1 ORDER BY check_id DESC LIMIT 1", late$run)
  al <- test_query(con, "SELECT run_id, message FROM dashboard.alerts_current WHERE rule = 'wayback_due'")
  expect_equal(al$run_id, late$run)
  expect_match(al$message, sprintf("--wayback-of %s --outlets spiegel.de", late$run), fixed = TRUE)

  # too few links and lookups open: both reasons; the Wayback run is part of the advice
  low <- cmp_run(con, base, "2025-05-01", "2025-05-31", 5, index = TRUE, prefix = "lowwb")
  v <- cmp_verdict(con, low$run, s)
  expect_match(v$reasons, "^\\{wayback_required,too_few_links")
  expect_equal(as.character(v$required_by), '["volume"]')

  # a Wayback pass of the late run does the lookup: the requirement is gone, judged as before
  wp <- cmp_run(con, base, "2025-04-01", "2025-04-30", 0, index = TRUE, prefix = "wp", parent = late$run, pass = "wayback",
                wayback = TRUE)
  cmp_cdx(con, wp$run, late$root, base$outlet, 1)
  v <- cmp_verdict(con, late$run, s)
  expect_equal(v$verdict, "complete")
  expect_true(is.na(v$reasons) || v$reasons == "{}")
  expect_false(v$wayback_due)
})

test_that("weeks and months are judged at half the usual volume; links edited later count for their file (LINKS-11)", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base(con, "spiegel.de")
  cmp_run(con, base, "2025-01-01", "2025-02-23", 30, legacy = TRUE, prefix = "ref")          # usual: 30 a day
  s <- config_read_settings()
  s$links$completeness$zero_day_min_expected <- 1e6                                         # judge only the volume here

  # one weekday-week almost empty (2 of 7 days), the month still at 84 %: the week is low, the month is not
  wk <- cmp_run(con, base, "2025-03-01", "2025-04-30", 30, wayback = TRUE, index = TRUE, prefix = "wk",
                skip = format(seq(as.Date("2025-03-17"), as.Date("2025-03-21"), by = "day")))
  cmp_cdx(con, wk$run, wk$root, base$outlet, 1)
  links_completeness_check(con, wk$run, s)
  v <- test_query(con, "SELECT verdict, reasons::text AS reasons, low_weeks::text AS low_weeks, low_months::text AS low_months,
                                explanation FROM dashboard.links_completeness WHERE run_id = $1", wk$run)
  expect_equal(v$verdict, "incomplete")
  expect_equal(v$reasons, "{low_weeks}")
  expect_equal(v$low_weeks, "{2025-03-17}")
  expect_equal(v$low_months, "{}")
  expect_match(v$explanation, "1 week\\(s\\) with too few links: week of 2025-03-17 \\(29 % of usual\\)")
  expect_equal(test_query(con, "SELECT settings->>'week_min_share' AS w FROM links.completeness_checks WHERE run_id = $1", wk$run)$w, "0.5")

  # May: 10 links a day dated in May, 20 a day listed in May's own sitemap file but dated 2026 (edited later)
  ed <- cmp_run(con, base, "2025-05-01", "2025-05-31", 10, wayback = TRUE, index = TRUE, prefix = "ed")
  cmp_cdx(con, ed$run, ed$root, base$outlet, 1)
  may <- test_query(con, "
    INSERT INTO links.sitemap_nodes (crawl_id, parent_node_id, url, root_tag, processing_status, range_check,
                                     url_date_from, url_date_to, first_seen_at)
    VALUES ($1, $2, 'https://www.spiegel.de/sitemap-2025-05.xml', 'urlset', 'scraped', 'out_of_range',
            '2025-05-01', '2025-05-31', now()) RETURNING node_id", ed$crawl, ed$root)$node_id
  cmp_cdx(con, ed$run, may, base$outlet, 2)                                                 # its Wayback re-check (L-30)
  test_exec(con, "
    WITH l AS (
      INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at, lastmod_first, lastmod_latest)
      SELECT format('https://www.spiegel.de/edited/%s', i), $1::bigint, $2::bigint, now(), $2::bigint, now(), '2026-02-01', '2026-02-01'
      FROM generate_series(1, 620) i RETURNING link_id, url)
    INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, lastmod_raw, lastmod_date, seen_at)
    SELECT link_id, $2::bigint, $3::bigint, url, '2026-02-01', '2026-02-01', now() FROM l", base$outlet, ed$run, may)
  links_completeness_check(con, ed$run, s)
  v <- test_query(con, "SELECT verdict, reasons::text AS reasons, links_window, links_edited, per_day, explanation
                        FROM dashboard.links_completeness WHERE run_id = $1", ed$run)
  expect_equal(v$verdict, "complete")                                                       # 10 + 20 a day = the usual 30
  expect_equal(c(v$links_window, v$links_edited), c(930L, 620L))
  expect_equal(v$per_day, 30)
  expect_match(v$explanation, "620 links were edited after the window and count for it")

  # the population rule: the edited links belong to May (their file) and to February 2026 (their lastmod) ...
  pop <- function(from, to) test_query(con, "SELECT count(*) AS n FROM links.population($1::date, $2::date, ARRAY[$3::bigint])",
                                       from, to, base$outlet)$n
  expect_equal(pop("2025-05-01", "2025-05-31"), 930)
  expect_equal(pop("2026-02-01", "2026-02-28"), 620)
  expect_equal(pop("2025-06-01", "2025-06-30"), 0)                                          # not to a window their file does not touch
  # ... but an article scraped cleanly is never handed out again, in either window
  test_exec(con, "UPDATE links.links SET status = 'done', status_reason = 'scraped', attempts = 1, last_attempt_at = now()
                  WHERE url LIKE 'https://www.spiegel.de/edited/%'")
  elig <- function(from, to) test_query(con, "SELECT count(*) AS n FROM links.eligible_links($1::date, $2::date, ARRAY[$3::bigint])
                                              e JOIN links.links l USING (link_id) WHERE l.url LIKE 'https://www.spiegel.de/edited/%'",
                                         from, to, base$outlet)$n
  expect_equal(elig("2025-05-01", "2025-05-31"), 0)
  expect_equal(elig("2026-02-01", "2026-02-28"), 0)
  expect_equal(test_query(con, "SELECT count(*) AS n FROM links.links WHERE url LIKE 'https://www.spiegel.de/edited/%'")$n, 620)
})

test_that("a retry pass re-judges its main run; without a reference a newspaper is only unverified", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base(con, "zeit.de")
  main <- cmp_run(con, base, "2025-03-01", "2025-03-31", 20, wayback = TRUE, crawl_status = "partially_processed_and_moved_to_retry",
                  prefix = "m")
  v <- cmp_verdict(con, main$run)
  expect_equal(v$verdict, "incomplete")
  expect_equal(v$reasons, "{retry_open}")
  expect_match(v$warnings, "no_reference")
  retry <- cmp_run(con, base, "2025-03-01", "2025-03-31", 0, parent = main$run, prefix = "r")
  v <- cmp_verdict(con, main$run)
  expect_equal(v$verdict, "unverified")                       # retry done; no earlier window to compare the volume with
  expect_false(v$collected)
  expect_match(v$explanation, "no earlier complete window")
  expect_equal(nrow(links_completeness_report(con, main$run)), 1)
})

test_that("a lost connection makes the run wait, then stop; a working one lets it go on (LINKS-8)", {
  s <- list(links = list(network = list(check_after_failures = 3L, wait_minutes = 0.05, wait_poll_seconds = 0)))
  calls <- 0L
  answers <- list()
  ctx <- new.env()
  ctx$settings <- s; ctx$identity_ip <- "198.51.100.30"
  ctx$vpn_recheck <- function(ip) { calls <<- calls + 1L; a <- answers[[1]]; answers <<- answers[-1]; a }
  no_answer <- list(status_code = NA_integer_, success = FALSE)
  ok <- list(ok = TRUE, result = "ok"); down <- list(ok = FALSE, result = "refused_lookup_failed")
  links_network_guard(ctx, no_answer); links_network_guard(ctx, no_answer)
  expect_equal(calls, 0L)                                        # two in a row: nothing yet
  links_network_guard(ctx, list(status_code = 200L, success = TRUE))
  expect_equal(ctx$net_fails, 0L)                                # any HTTP answer resets the count
  answers <- list(ok)                                            # one host down, the connection works: go on
  for (i in 1:3) links_network_guard(ctx, no_answer)
  expect_equal(calls, 1L)
  answers <- list(down, down, ok)                                # gone for a moment, back with the same IP: go on
  for (i in 1:3) links_network_guard(ctx, no_answer)
  expect_equal(calls, 4L)
  answers <- rep(list(down), 50)                                 # gone for good: the run stops
  for (i in 1:2) links_network_guard(ctx, no_answer)
  err <- tryCatch(links_network_guard(ctx, no_answer), links_stop = function(e) e)
  expect_s3_class(err, "links_stop")
  expect_match(conditionMessage(err), "connection lost \\(refused_lookup_failed\\)")
  # a per-sitemap handler (Wayback steps) passes it on instead of swallowing it
  passed <- tryCatch(tryCatch(stop(err), error = function(e) { if (inherits(e, "links_stop")) stop(e); "swallowed" }),
                     links_stop = function(e) "stopped")
  expect_equal(passed, "stopped")
  expect_equal(links_stop_reason(err), conditionMessage(err))
  expect_equal(links_stop_reason(simpleError("boom")), "error: boom")
  answers <- list(list(ok = FALSE, result = "refused_changed"))  # another IP: stop at once, no waiting
  for (i in 1:2) links_network_guard(ctx, no_answer)
  expect_s3_class(tryCatch(links_network_guard(ctx, no_answer), links_stop = function(e) e), "links_stop")
  # a VPN reconnect of the same provider (CORE-7): after the outage the run goes on under the new IP
  answers <- list(down, list(ok = TRUE, result = "ok_changed", changed = TRUE, ip = "198.51.100.31", org = "AS64500 Test VPN"))
  for (i in 1:3) links_network_guard(ctx, no_answer)
  expect_equal(ctx$identity_ip, "198.51.100.31")
  expect_equal(ctx$identity_org, "AS64500 Test VPN")
})

test_that("the Wayback steps give up after repeated failures and send no more requests", {
  ctx <- new.env()
  ctx$settings <- list(links = list(wayback = list(give_up_after_failures = 3L, base_url = "http://127.0.0.1:9")))
  for (i in 1:2) links_wayback_health(ctx, list(status_code = 503L))
  links_wayback_health(ctx, list(status_code = 200L))
  expect_equal(ctx$wb_fails, 0L)
  for (i in 1:3) links_wayback_health(ctx, list(status_code = NA_integer_))
  expect_true(ctx$wayback_off)
  expect_equal(nrow(links_cdx_snapshots(NULL, ctx, "https://www.example.de/sitemap.xml")), 0L)   # no request at all
  expect_null(links_wayback_fetch(NULL, ctx, "https://www.example.de/sitemap.xml", "20250101000000"))
})

test_that("CDX answers are parsed with their digests, and identical snapshots are read once (LINKS-18)", {
  cdx <- links_cdx_parse('[["timestamp","digest"],["20250103000000","BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB"],
                           ["20250101000000","AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"],["20250102000000","AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"],
                           ["20241231000000","CCCCCCCCCCCCCCCCCCCCCCCCCCCCCCCC"],["20250104000000","-"],["20250105000000","-"]]')
  expect_equal(nrow(cdx), 6L)
  expect_equal(links_cdx_parse('[["timestamp"],["20250101000000"]]')$digest, NA_character_)   # the thesis query (no digest)
  expect_equal(nrow(links_cdx_parse("[]")), 0L)
  expect_equal(nrow(links_cdx_parse(NA_character_)), 0L)
  ctx <- new.env()
  ctx$wayback_from <- as.Date("2025-01-01"); ctx$wayback_to <- as.Date("2025-01-31")
  ctx$settings <- list(links = list(wayback = list(skip_identical_snapshots = TRUE)))
  sel <- links_wayback_select(cdx, ctx)
  # oldest first; 20250102 has the content of 20250101; "-" is no known digest, so both are read; 2024 is outside
  expect_equal(as.vector(sel), c("20250101000000", "20250103000000", "20250104000000", "20250105000000"))
  expect_equal(attr(sel, "skipped"), 1L)
  ctx$settings$links$wayback$skip_identical_snapshots <- FALSE                                 # the thesis: every one
  expect_equal(length(links_wayback_select(cdx, ctx)), 5L)
})

test_that("Wayback requests are paced, a 429 is waited out, and repeated 429s end the Wayback steps (LINKS-18)", {
  ctx <- new.env()
  ctx$seq <- new.env(); ctx$seq$n <- 0L
  ctx$settings <- list(links = list(wayback = list(min_interval_seconds = 0.2, rate_limit_wait_seconds = 0.01,
                                                   rate_limit_waits = 2L, timeout_seconds = 5)))
  st <- links_crawl_state(data.frame(sitemap_id = 1, outlet_id = 1, domain = "zeit.de", url = "https://www.zeit.de/s.xml"))
  answers <- c(429L, 200L, 200L, 429L, 429L, 429L)
  sent <- list()
  fake <- function(url, ...) {                              # stands in for http_perform
    sent[[length(sent) + 1L]] <<- Sys.time()
    list(success = TRUE, status_code = answers[length(sent)], requested_at = Sys.time(), body_raw = raw(),
         headers = list(), total_ms = 1L, error_message = NA_character_)
  }
  r1 <- links_wayback_request(st, ctx, "https://www.zeit.de/s.xml", "http://wb/cdx?1", perform = fake)
  expect_equal(r1$status_code, 200L)                       # 429, waited, then 200
  expect_equal(length(st$pending$requests), 1L)            # the 429 is recorded here; the caller records the 200
  r2 <- links_wayback_request(st, ctx, "https://www.zeit.de/s.xml", "http://wb/cdx?2", perform = fake)
  expect_gte(as.numeric(difftime(sent[[3]], sent[[2]], units = "secs")), 0.19)   # paced
  expect_false(isTRUE(ctx$wayback_off))
  r3 <- links_wayback_request(st, ctx, "https://www.zeit.de/s.xml", "http://wb/cdx?3", perform = fake)
  expect_equal(r3$status_code, 429L)                       # still 429 after two waits
  expect_true(ctx$wayback_off)
  expect_equal(length(sent), 6L)
})

test_that("a crawl that could not read its sitemap ends as total_error, an RSS feed stays as before (Q-08)", {
  sm <- data.frame(sitemap_id = 1, outlet_id = 1, domain = "mopo.de", url = "https://www.mopo.de/sitemap_index.xml")
  st <- links_crawl_state(sm)
  links_node_update(st, sm$url, processed = TRUE, processing_status = "response_error")
  expect_equal(links_crawl_status(st), "total_error")
  st2 <- links_crawl_state(sm)
  links_node_update(st2, sm$url, processed = TRUE, processing_status = "unsupported_root_tag", root_tag = "other")
  expect_equal(links_crawl_status(st2), "fully_processed")
  st3 <- links_crawl_state(sm)                                   # a blocked sitemap still goes to the retry pass
  st3$retry_any <- TRUE
  links_node_update(st3, sm$url, processed = TRUE, processing_status = "response_error")
  expect_equal(links_crawl_status(st3), "partially_processed_and_moved_to_retry")
})

test_that("holiday weeks pass: not judged for volume or days without links, only a warning (LINKS-12)", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base(con, "spiegel.de")
  cmp_run(con, base, "2025-01-01", "2025-02-23", 30, legacy = TRUE, prefix = "ref")           # usual: 30 a day
  dec <- cmp_run(con, base, "2025-12-01", "2025-12-31", 30, wayback = TRUE, index = TRUE, prefix = "xmas",
                 skip = format(seq(as.Date("2025-12-23"), as.Date("2025-12-27"), by = "day")))
  cmp_cdx(con, dec$run, dec$root, base$outlet, 1)
  v <- cmp_verdict(con, dec$run)
  expect_equal(v$verdict, "complete")                       # the week of 22 Dec (29 %, five days without links) passes
  expect_equal(v$warnings, "{holiday_weeks}")
  expect_equal(v$zero_days, 0)
  expect_match(v$explanation, "holiday weeks, not judged: week of 2025-12-22 \\(29 % of usual\\); no link on 2025-12-23, 2025-12-24")
  d <- jsonlite::fromJSON(test_query(con, "SELECT details::text AS d FROM dashboard.links_completeness WHERE run_id = $1", dec$run)$d)
  expect_true(d$weeks$`2025-12-22`$holiday)
  expect_null(d$weeks$`2025-12-15`$holiday)
  expect_equal(d$holiday_weeks, "2025-12-22")

  # without holiday weeks (the rule before 2026-12-11) the same window is incomplete
  s <- config_read_settings(); s$links$completeness$holiday_weeks <- NULL
  links_completeness_check(con, dec$run, s)
  v <- test_query(con, "SELECT verdict, reasons::text AS reasons, zero_days FROM dashboard.links_completeness WHERE run_id = $1", dec$run)
  expect_equal(v$verdict, "incomplete")
  expect_equal(v$reasons, "{low_weeks,days_without_links}")
  expect_equal(v$zero_days, 5)
})
