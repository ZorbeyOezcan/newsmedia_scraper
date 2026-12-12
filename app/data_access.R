# Everything the dashboard reads or starts goes through the functions in this file.
#
# The tabs never query the database or call job scripts themselves (CLAUDE.md §5.1,
# rule 4). Reads use the read-only login (db_connect("reader")); every start goes
# through core/launch.R launch_job(), which starts the job in jobs/ as its own
# background process (wrapped in caffeinate) that records its own run. Closing the
# dashboard never stops a job.
#
# Which database: NEWS_DASHBOARD_DB ("main" by default, "test" to try the dashboard
# on the disposable test database). Jobs started from here get the same --db.
#
# Side effects: database reads; app_start_*() start background processes and write
# a log file in data/logs/jobs/. Every read tells the browser what it is loading (the
# database box in the bottom-left corner, APP-13): give app_query() a `what`.

# ---- plumbing --------------------------------------------------------------------

#' The database the dashboard reads and its jobs write: "main" or "test".
app_db <- function() {
  db <- Sys.getenv("NEWS_DASHBOARD_DB", "main")
  if (!db %in% c("main", "test")) stop("NEWS_DASHBOARD_DB must be main or test, not ", db)
  db
}

#' Run one read query with the read-only login; returns a data.frame.
#' Opens and closes its own connection (local database: a few milliseconds).
#' @param what what the query reads, in words ("Loading 62 days of links per outlet and day"):
#'   the database box in the bottom-left corner shows it while the query runs (APP-13)
#' @param quiet TRUE for the background polls (status strip, running runs), which would
#'   otherwise show up in the box every few seconds
app_query <- function(sql, params = NULL, what = "Reading the database", quiet = FALSE) {
  app_with_db(function(con) if (is.null(params)) DBI::dbGetQuery(con, sql) else DBI::dbGetQuery(con, sql, params = params),
              what = what, quiet = quiet)
}

#' Run fun(con) with a read-only connection, told to the database box like app_query(): for core
#' functions that take a connection (e.g. wayback_busy(), core/wayback.R).
app_with_db <- function(fun, what = "Reading the database", quiet = FALSE) {
  started <- Sys.time()
  ok <- FALSE
  if (!quiet) {
    app_activity_send("start", what)
    on.exit(app_activity_send("end", what, ok = ok, started = started), add = TRUE)
  }
  con <- db_connect("reader", app_db())
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  res <- fun(con)
  ok <- TRUE
  res
}

#' Like app_query(), but returns NULL when the database fails, so a page can show "not
#' reachable" instead of crashing (the database box names the query that failed). Plain
#' NULL: structure(NULL, error = ...) is an empty list, which every is.null() check missed.
app_try_query <- function(sql, params = NULL, what = "Reading the database", quiet = FALSE) {
  tryCatch(app_query(sql, params, what = what, quiet = quiet), error = function(e) NULL)
}

#' Tell the database box of this browser session what a query is doing (APP-13; shown by
#' app/www/dashboard.js). Shiny writes the message to the websocket at once (httpuv sends
#' from its own thread), so the box shows it while R still waits for the database. Outside
#' a session (while the page itself is built) there is nobody to tell.
#' @param state "start" or "end"; an end message carries whether the query worked and how
#'   long it took
app_activity_send <- function(state, what, ok = TRUE, started = NULL) {
  session <- shiny::getDefaultReactiveDomain()
  if (is.null(session)) return(invisible(FALSE))
  msg <- list(state = state, text = what)
  if (identical(state, "end")) {
    msg$ok <- isTRUE(ok)
    msg$ms <- round(1000 * as.numeric(difftime(Sys.time(), started, units = "secs")))
  }
  session$sendCustomMessage("nm-db-activity", msg)
  invisible(TRUE)
}

#' A Postgres array literal of ids, e.g. "{1,2,3}" (NULL stays NULL = no filter).
app_pg_ids <- function(ids) if (is.null(ids)) NA_character_ else paste0("{", paste(as.numeric(ids), collapse = ","), "}")

# ---- outlets and collected links (links form) ---------------------------------------

#' Outlets a job can work on, sorted by domain.
#'
#' Active outlets whose links (stage "links") or articles (stage "articles") are
#' collected, from the database's copy of config/outlets.yaml. If the database
#' cannot be reached, read config/outlets.yaml directly.
#' @return character vector of full domains ("spiegel.de").
app_outlets <- function(stage = c("links", "articles")) {
  stage <- match.arg(stage)
  col <- if (stage == "links") "scrape_links" else "scrape_articles"
  res <- app_try_query(sprintf("SELECT domain FROM config.outlets WHERE status = 'active' AND %s ORDER BY domain", col),
                       what = "Reading the outlet list")
  if (!is.null(res)) return(res$domain)
  cfg <- config_read_outlets()
  app_sort_domains(cfg$domain[cfg$status == "active" & cfg[[col]]])
}

#' Finished link-collection runs: which outlet was collected for which days.
#' @return data.frame(outlet, from, to) with Date columns.
app_link_runs <- function() {
  res <- app_try_query("SELECT domain AS outlet, window_from AS from, window_to AS to FROM dashboard.links_crawled_outlets",
                       what = "Reading which days have collected links")
  if (is.null(res)) return(data.frame(outlet = character(), from = as.Date(character()), to = as.Date(character())))
  res$from <- as.Date(res$from); res$to <- as.Date(res$to)
  res
}

#' For each outlet, how many days of [from, to] already have collected links.
#' @param from,to Date, inclusive calendar days (Europe/Berlin).
#' @param outlets character vector of domains.
#' @return data.frame(outlet, days_requested, days_collected).
app_link_coverage <- function(from, to, outlets, runs = app_link_runs()) {
  wanted <- seq(from, to, by = "day")
  collected <- vapply(outlets, function(o) {
    r <- runs[runs$outlet == o, , drop = FALSE]
    if (nrow(r) == 0) return(0L)
    days <- unique(do.call(c, Map(function(a, b) seq(a, b, by = "day"), r$from, r$to)))
    sum(wanted %in% days)
  }, integer(1))
  data.frame(outlet = outlets, days_requested = length(wanted), days_collected = unname(collected))
}

#' First and last day that has collected links, over all outlets.
#' @return list(first = Date or NA, last = Date or NA, outlets = integer).
app_link_collection_summary <- function(runs = app_link_runs()) {
  if (nrow(runs) == 0) return(list(first = as.Date(NA), last = as.Date(NA), outlets = 0L))
  list(first = min(runs$from), last = max(runs$to), outlets = length(unique(runs$outlet)))
}

# ---- system state (status strip) -----------------------------------------------------

#' Connection state shown in the status strip.
#'
#' database: reachable or not. vpn: whether the VPN gate can work at all (home
#' network registered, CORE-4) and the result of the latest identity check.
#' @return list(database = list(state, label), vpn = list(state, label)); states
#'   are the status names in app/components.R.
app_system_status <- function() {
  db <- app_try_query("SELECT 1 AS ok", quiet = TRUE)                  # polled every minute: not shown in the box
  database <- if (is.null(db)) list(state = "error", label = "Database not reachable")
              else list(state = "success", label = if (app_db() == "main") "Database connected" else "Test database")
  home <- tryCatch(vpn_home(), error = function(e) NULL)
  vpn <- if (is.null(home)) {
    list(state = "warning_strong", label = "Home network not registered: no scraping possible")
  } else {
    last <- if (is.null(db)) NULL else app_try_query("
      SELECT result, checked_at FROM ops.identity_checks ORDER BY checked_at DESC LIMIT 1", quiet = TRUE)
    if (is.null(last) || !nrow(last)) list(state = "neutral", label = "VPN checked when a run starts")
    else if (last$result %in% c("ok", "warn_recent_blocks", "ok_changed"))     # ok_changed: a followed VPN reconnect (CORE-7)
      list(state = "success", label = paste("Last VPN check passed", app_fmt_ago(last$checked_at)))
    else list(state = "warning", label = paste("Last VPN check refused", app_fmt_ago(last$checked_at)))
  }
  list(database = database, vpn = vpn)
}

#' Runs that are running now, with their progress (for the status strip and the database box).
#'
#' Polled every 10 seconds, so not shown in the database box itself. `stalled`: no heartbeat
#' for 30 minutes (the same limit as the alert heartbeat_stopped, database/views/95);
#' `alive`: whether the run's process still exists, for runs of this Mac (NA for runs of
#' another host). A run whose process is gone stays "running" in the database until the next
#' job start marks it crashed (run_recover() in core/runs.R).
#' @return data.frame(run_id, kind, label, parameters, started_at, heartbeat_at, progress, stalled, alive)
#'   (parameters and progress = JSON text)
app_running_runs <- function() {
  res <- app_try_query("
    SELECT run_id, kind, label, parameters::text AS parameters, started_at, heartbeat_at, progress::text AS progress,
           coalesce(heartbeat_at, started_at) < now() - interval '30 minutes' AS stalled, pid, host
    FROM ops.runs WHERE status = 'running' ORDER BY run_id DESC", quiet = TRUE)
  if (is.null(res)) return(data.frame())
  here <- Sys.info()[["nodename"]]
  res$alive <- vapply(seq_len(nrow(res)), function(i) {
    if (is.na(res$host[i]) || res$host[i] != here) NA else app_job_running(res$pid[i])
  }, NA)
  res
}

# ---- overview -----------------------------------------------------------------------

#' Key figures of the Overview tiles, from the stored counts (APP-14: refreshed when a run
#' ends; refreshed_at says when).
#' @return list(outlets, links, links_done, links_open, articles, teasers, refreshed_at,
#'   last_run (data.frame row or NULL))
app_overview_figures <- function() {
  f <- app_try_query("
    SELECT (SELECT count(*) FROM config.outlets WHERE status = 'active') AS outlets,
           t.links, t.links_done, t.links_open, t.articles, t.teasers, t.refreshed_at
    FROM dashboard.summary_totals t",
    what = "Reading the stored key figures")
  last <- app_try_query("
    SELECT run_id, kind, status, label, coalesce(finished_at, started_at) AS at
    FROM ops.runs WHERE kind IN ('links', 'articles', 'cleaning', 'discovery', 'parser_check')
    ORDER BY coalesce(finished_at, started_at) DESC LIMIT 1", what = "Looking up the last run")
  if (is.null(f)) return(NULL)
  c(as.list(f), list(last_run = if (is.null(last) || !nrow(last)) NULL else last))
}

#' The default date window of the coverage views: the span of collected links, at most 62 days
#' ending at the last collected day.
app_default_window <- function() {
  s <- app_link_collection_summary()
  if (is.na(s$last)) return(list(from = app_today() - 61, to = app_today()))
  list(from = max(s$first, s$last - 61), to = s$last)
}

#' Articles per outlet and day, with links per outlet and day (to tell "0 articles" from "no links").
#' From the stored counts (APP-14), which equal dashboard.link_status_daily() and
#' dashboard.articles_daily() as of the last refresh.
#' @return data.frame(domain, day, links, articles, paywalled)
app_coverage_daily <- function(from, to) {
  links <- app_try_query("SELECT domain, day, links - excluded AS links FROM dashboard.summary_link_status_daily($1::date, $2::date)",
                         list(as.character(from), as.character(to)),
                         what = sprintf("Loading %s of stored links per outlet and day", app_fmt_days(from, to)))
  arts <- app_try_query("SELECT domain, day, articles, paywalled FROM dashboard.summary_articles_daily($1::date, $2::date)",
                        list(as.character(from), as.character(to)),
                        what = sprintf("Loading %s of stored articles per outlet and day", app_fmt_days(from, to)))
  if (is.null(links) || is.null(arts)) return(NULL)
  out <- merge(links, arts, by = c("domain", "day"), all = TRUE)
  out$links[is.na(out$links)] <- 0
  out$articles[is.na(out$articles)] <- 0
  out$paywalled[is.na(out$paywalled)] <- 0
  out$day <- as.Date(out$day)
  out
}

#' Progress per outlet for a window (links of the window by status), from the stored counts
#' (APP-14; about 20 s for a year when counted live, now well under a second).
#' @return data.frame with the columns of dashboard.queue_for_window()
app_queue <- function(from, to) {
  app_try_query("SELECT * FROM dashboard.summary_queue_for_window($1::date, $2::date) ORDER BY domain",
                list(as.character(from), as.character(to)),
                what = sprintf("Loading the stored links of %s per outlet and state", app_fmt_days(from, to)))
}

#' Runs whose links or articles the stored counts do not include yet (APP-14): running runs,
#' and finished ones whose refresh failed (dashboard.summary_uncounted_runs), newest first.
#' @return data.frame(run_id, kind, reason) or NULL
app_summary_uncounted <- function() {
  app_try_query("SELECT run_id, kind, reason FROM dashboard.summary_uncounted_runs ORDER BY run_id DESC",
                what = "Checking which runs the stored counts include")
}

#' Latest runs (dashboard.run_history), optionally only some kinds.
app_runs <- function(limit = 50, kinds = NULL) {
  app_try_query("
    SELECT run_id, kind, status, label, window_from, window_to, started_by, started_at, finished_at,
           extract(epoch FROM duration)::bigint AS seconds, requests, articles, parse_failures, blocks, error_message
    FROM dashboard.run_history
    WHERE $2::text[] IS NULL OR kind = ANY($2::text[])
    ORDER BY run_id DESC LIMIT $1::int",
    list(as.integer(limit), if (is.null(kinds)) NA_character_ else paste0("{", paste(kinds, collapse = ","), "}")),
    what = sprintf("Loading the latest %s runs", app_fmt_int(limit)))
}

#' One run's report per outlet (dashboard.run_report).
app_run_report <- function(run_id) {
  app_try_query("SELECT * FROM dashboard.run_report($1::bigint) ORDER BY domain", list(as.numeric(run_id)),
                what = sprintf("Loading the report of run %s", app_fmt_id(run_id)))
}

# ---- analytics ---------------------------------------------------------------------

#' Alerts that hold now (dashboard.alerts_current): most severe first, then by outlet
#' (alphabetical, Zorbey 2026-12-12; alerts about no outlet first), then newest first.
app_alerts <- function() {
  app_try_query("
    SELECT rule, severity, domain, run_id, ip_address, detected_at, message
    FROM dashboard.alerts_current
    ORDER BY CASE severity WHEN 'error' THEN 1 WHEN 'warning' THEN 2 ELSE 3 END, domain NULLS FIRST, detected_at DESC",
    what = "Checking the alerts")
}

#' Integrity problems (dashboard.integrity_checks): slow on the full database, so on demand only.
app_integrity <- function() {
  app_try_query("SELECT check_name, severity, table_name, row_id, details FROM dashboard.integrity_checks LIMIT 500",
                what = "Running the database integrity check")
}

#' Why links of a window failed, per outlet (alphabetical), status and reason (largest first).
app_failure_reasons <- function(from, to) {
  app_try_query("SELECT domain, status, reason, links FROM dashboard.failure_reasons($1::date, $2::date)
                 ORDER BY domain, links DESC",
                list(as.character(from), as.character(to)),
                what = sprintf("Loading why links of %s failed", app_fmt_days(from, to)))
}

#' Every open link of a window (for the CSV export of the missing view).
app_missing_links <- function(from, to, outlets = NULL) {
  ids <- if (is.null(outlets)) NULL else
    app_query("SELECT outlet_id FROM config.outlets WHERE domain = ANY($1::text[])",
              list(paste0("{", paste(outlets, collapse = ","), "}")), what = "Looking up the outlets")$outlet_id
  app_query("SELECT * FROM dashboard.missing_links($1::date, $2::date, $3::bigint[]) ORDER BY domain, day, url",
            list(as.character(from), as.character(to), app_pg_ids(ids)),
            what = sprintf("Exporting every open link of %s", app_fmt_days(from, to)))
}

#' The latest parser check per outlet: offline and live results.
app_parser_checks <- function() {
  app_try_query("
    SELECT DISTINCT ON (p.outlet_id) o.domain, o.status AS outlet_status, o.parser_choice, p.run_id, p.checked_at,
           p.status AS upstream, p.thesis_rule_status, p.sample_pages, p.sample_ok_paperboy, p.sample_ok_thesis,
           p.live_pages, p.live_fetched, p.live_ok_chosen, p.live_ok_paperboy, p.live_ok_thesis,
           p.details->'live'->>'verdict' AS live_verdict
    FROM ops.parser_checks p
    JOIN ops.runs r ON r.run_id = p.run_id AND r.status = 'done'
    JOIN config.outlets o ON o.outlet_id = p.outlet_id
    WHERE o.status = 'active'
    ORDER BY p.outlet_id, p.run_id DESC", what = "Loading the latest parser checks")
}

# ---- domain completeness (APP-15) -----------------------------------------------------

#' What the Domain Completeness page (Analytics, APP-15) shows for some domains and days.
#'
#' daily: per domain and day, the links without an active exclusion label (by dashboard.link_day:
#' publication date, else first lastmod), the current articles ("raw", by publication day in German
#' time) and the corpus (cleaning.corpus, "clean", with its paywalled teasers); only days that have
#' something. undated: the links of those domains without any date (not excluded), which have no
#' day. checks: the links completeness verdicts (LINKS-8) whose window overlaps the days, of the
#' newest run per domain and window.
#' Counted from the raw tables (measured 5.4 s for every outlet over three years); APP-14's summary
#' tables (dashboard.summary_link_status_daily / summary_articles_daily) can replace the daily part.
#' @param from,to Date, inclusive; domains character vector of full domains
#' @return list(daily = data.frame(domain, day, links, raw_articles, clean_articles, clean_paywalled),
#'   undated = data.frame(domain, links), checks = data.frame(domain, run_id, window_from, window_to,
#'   verdict, collected)), or NULL when the database is not reachable
app_domain_daily <- function(from, to, domains) {
  doms <- paste0("{", paste(domains, collapse = ","), "}")
  what <- sprintf("for %s %s", length(domains), if (length(domains) == 1) "domain" else "domains")
  daily <- app_try_query("
    WITH o AS (SELECT outlet_id, domain FROM config.outlets WHERE domain = ANY($3::text[])),
    lk AS (SELECT l.outlet_id, dashboard.link_day(l.publication_date, l.lastmod_first) AS day, count(*) AS links
           FROM links.links l JOIN o USING (outlet_id)
           WHERE dashboard.link_day(l.publication_date, l.lastmod_first) BETWEEN $1::date AND $2::date
             AND NOT EXISTS (SELECT 1 FROM cleaning.exclusion_labels e WHERE e.link_id = l.link_id AND e.lifted_at IS NULL)
           GROUP BY 1, 2),
    ra AS (SELECT l.outlet_id, a.published_date_berlin AS day, count(*) AS raw_articles
           FROM articles.articles a JOIN links.links l ON l.link_id = a.link_id JOIN o USING (outlet_id)
           WHERE a.is_current AND a.published_date_berlin BETWEEN $1::date AND $2::date
           GROUP BY 1, 2),
    ca AS (SELECT c.outlet_id, c.published_date_berlin AS day, count(*) AS clean_articles,
                  count(*) FILTER (WHERE c.paywall) AS clean_paywalled
           FROM cleaning.corpus c JOIN o USING (outlet_id)
           WHERE c.published_date_berlin BETWEEN $1::date AND $2::date
           GROUP BY 1, 2),
    k AS (SELECT outlet_id, day FROM lk UNION SELECT outlet_id, day FROM ra UNION SELECT outlet_id, day FROM ca)
    SELECT o.domain, k.day, coalesce(lk.links, 0) AS links, coalesce(ra.raw_articles, 0) AS raw_articles,
           coalesce(ca.clean_articles, 0) AS clean_articles, coalesce(ca.clean_paywalled, 0) AS clean_paywalled
    FROM k JOIN o USING (outlet_id)
    LEFT JOIN lk USING (outlet_id, day) LEFT JOIN ra USING (outlet_id, day) LEFT JOIN ca USING (outlet_id, day)
    ORDER BY o.domain, k.day",
    list(as.character(from), as.character(to), doms),
    what = sprintf("Loading %s of links and articles per day %s", app_fmt_days(from, to), what))
  undated <- app_try_query("
    SELECT o.domain, count(*) AS links
    FROM links.links l JOIN config.outlets o USING (outlet_id)
    WHERE o.domain = ANY($1::text[]) AND dashboard.link_day(l.publication_date, l.lastmod_first) IS NULL
      AND NOT EXISTS (SELECT 1 FROM cleaning.exclusion_labels e WHERE e.link_id = l.link_id AND e.lifted_at IS NULL)
    GROUP BY o.domain ORDER BY o.domain",
    list(doms), what = sprintf("Counting the undated links %s", what))
  checks <- app_try_query("
    SELECT DISTINCT ON (domain, window_from, window_to) domain, run_id, window_from, window_to, verdict, collected
    FROM dashboard.links_completeness
    WHERE domain = ANY($3::text[]) AND window_from <= $2::date AND window_to >= $1::date
    ORDER BY domain, window_from, window_to, run_id DESC",
    list(as.character(from), as.character(to), doms),
    what = sprintf("Reading the links completeness checks %s", what))
  if (is.null(daily) || is.null(undated) || is.null(checks)) return(NULL)
  daily$day <- as.Date(daily$day)
  checks$window_from <- as.Date(checks$window_from)
  checks$window_to <- as.Date(checks$window_to)
  list(daily = daily, undated = undated, checks = checks)
}

# ---- articles form ------------------------------------------------------------------

#' What an articles run over this window would find: eligible links per outlet and
#' kind (parse failures always counted; the form decides which kinds a run takes,
#' ART-11), and the retry links waiting in the back-off (G-10).
#' @return data.frame(domain, pending, retry, parse_failure, waiting_backoff) or NULL
app_articles_plan <- function(from, to, outlets) {
  if (!length(outlets)) return(data.frame(domain = character(), pending = numeric(), retry = numeric(),
                                          parse_failure = numeric(), waiting_backoff = numeric()))
  b <- config_read_settings()$articles$retry_backoff
  num <- function(x) if (is.null(x)) NA_integer_ else as.integer(x)
  # grouped once (a correlated count per outlet recomputed the window 48 times: 40 s)
  app_try_query("
    WITH o AS (SELECT outlet_id, domain FROM config.outlets WHERE domain = ANY($3::text[])),
    e AS (SELECT e.outlet_id,
                 count(*) FILTER (WHERE e.status = 'pending') AS pending,
                 count(*) FILTER (WHERE e.status = 'retry') AS retry,
                 count(*) FILTER (WHERE e.status = 'parse_failure') AS parse_failure
          FROM links.eligible_links($1::date, $2::date, (SELECT array_agg(outlet_id) FROM o), $4::boolean, $5::int, $6::int) e
          GROUP BY e.outlet_id),
    w AS (SELECT l.outlet_id, count(*) AS waiting_backoff
          FROM links.population($1::date, $2::date, (SELECT array_agg(outlet_id) FROM o)) p
          JOIN links.links l ON l.link_id = p.link_id
          WHERE l.status = 'retry' AND links.in_backoff(l.status, l.attempts, l.last_attempt_at, $5::int, $6::int)
          GROUP BY l.outlet_id)
    SELECT o.domain, coalesce(e.pending, 0) AS pending, coalesce(e.retry, 0) AS retry,
           coalesce(e.parse_failure, 0) AS parse_failure, coalesce(w.waiting_backoff, 0) AS waiting_backoff
    FROM o LEFT JOIN e ON e.outlet_id = o.outlet_id LEFT JOIN w ON w.outlet_id = o.outlet_id
    ORDER BY o.domain",
    list(as.character(from), as.character(to), paste0("{", paste(outlets, collapse = ","), "}"),
         TRUE, num(b$after_attempts), num(b$wait_days)),
    what = sprintf("Counting the open links of %s for %s %s", app_fmt_days(from, to), length(outlets),
                   if (length(outlets) == 1) "domain" else "domains"))
}

#' Run defaults from config/settings.yaml for the articles form.
app_articles_defaults <- function() {
  s <- config_read_settings()$articles
  ch <- s$chunk
  list(size = ch$default_size, aggressiveness = as.integer(s$aggressiveness_default),
       spread = ch$spread_default %||% "proportional", order = ch$order_default %||% "random",
       statuses = c("pending", if (isTRUE(ch$include_retry %||% TRUE)) "retry",
                    if (isTRUE(ch$include_parse_failures)) "parse_failure"),
       levels = s$aggressiveness_levels, sleep = s$sleep_seconds, sessions = as.integer(s$sessions_per_outlet))
}

# ---- Wayback runs (WB-4, WB-5) --------------------------------------------------------

#' Finished sitemap runs a Wayback run can start from (main links runs, newest first; not the
#' legacy thesis import, which has no sitemap tree).
#' @return data.frame(run_id, window_from, window_to, outlets, finished_at, with_wayback)
app_wayback_runs <- function() {
  app_try_query("
    SELECT run_id, window_from, window_to, cardinality(outlets) AS outlets, finished_at,
           coalesce((parameters->>'wayback')::boolean, false) AS with_wayback
    FROM ops.runs
    WHERE kind = 'links' AND status = 'done' AND coalesce(parameters->>'pass', 'main') = 'main'
      AND window_from IS NOT NULL AND NOT coalesce((parameters->>'legacy')::boolean, false)
    ORDER BY run_id DESC LIMIT 100", what = "Reading the finished sitemap runs")
}

#' Per domain of a sitemap run: its Wayback lookups (open, by kind), whether the completeness rule
#' requires them (WB-1/WB-7: reason wayback_required, or wayback_failed of checks before it) and why,
#' and the last Wayback pass for it; with all_files also the urlsets inside the window (recovery).
#' @return data.frame(domain, lookups, open, open_backfill, open_recheck, open_recovery, verdict, due,
#'   required_by (JSON text), last_pass) by domain, or NULL
app_wayback_plan <- function(run_id, all_files = FALSE) {
  app_try_query("
    WITH o AS (SELECT c.outlet_id, c.domain
               FROM ops.runs r CROSS JOIN LATERAL unnest(r.outlets) d(domain)
               JOIN config.outlets c ON c.domain = d.domain WHERE r.run_id = $1::bigint),
    lk AS (SELECT outlet_id, done, kind FROM links.wayback_lookups($1::bigint, $2::boolean)),
    ck AS (SELECT outlet_id, verdict, reasons, details->'wayback_required_by' AS required_by
           FROM dashboard.links_completeness WHERE run_id = $1::bigint),
    lp AS (SELECT c.outlet_id, max(coalesce(r.finished_at, r.started_at)) AS last_pass
           FROM ops.runs r CROSS JOIN LATERAL unnest(r.outlets) d(domain) JOIN config.outlets c ON c.domain = d.domain
           WHERE r.parent_run_id = $1::bigint AND r.parameters->>'pass' = 'wayback' GROUP BY c.outlet_id)
    SELECT o.domain,
           count(lk.outlet_id) AS lookups,
           count(lk.outlet_id) FILTER (WHERE NOT lk.done) AS open,
           count(lk.outlet_id) FILTER (WHERE NOT lk.done AND lk.kind = 'backfill') AS open_backfill,
           count(lk.outlet_id) FILTER (WHERE NOT lk.done AND lk.kind = 'recheck') AS open_recheck,
           count(lk.outlet_id) FILTER (WHERE NOT lk.done AND lk.kind = 'recovery') AS open_recovery,
           max(ck.verdict) AS verdict,
           coalesce(bool_or('wayback_required' = ANY (ck.reasons) OR 'wayback_failed' = ANY (ck.reasons)), false) AS due,
           max(ck.required_by::text) AS required_by, max(lp.last_pass) AS last_pass
    FROM o
    LEFT JOIN lk ON lk.outlet_id = o.outlet_id
    LEFT JOIN ck ON ck.outlet_id = o.outlet_id
    LEFT JOIN lp ON lp.outlet_id = o.outlet_id
    GROUP BY o.domain ORDER BY o.domain",
    list(as.numeric(run_id), isTRUE(all_files)),
    what = sprintf("Counting the open Wayback lookups of run %s", app_fmt_id(run_id)))
}

#' Runs that read from archive.org now (core/wayback.R): one archive.org job at a time (WB-3).
#' @return data.frame(run_id, kind, label), or NULL when the database is not reachable
app_wayback_busy <- function() {
  tryCatch(app_with_db(wayback_busy, what = "Checking whether a run reads from archive.org"), error = function(e) NULL)
}

#' Outlet-windows whose Wayback check is open (WB-5): the newest check per finished sitemap run and
#' outlet with open lookups; due = the rule requires them (wayback_required, or wayback_failed of
#' older checks), else they were left unchecked on purpose (wayback_not_checked).
#' @return data.frame(domain, run_id, window_from, window_to, open, due), or NULL
app_wayback_open_windows <- function() {
  res <- app_try_query("
    SELECT k.domain, k.run_id, k.window_from, k.window_to, k.wayback_failed AS open,
           ('wayback_required' = ANY (k.reasons) OR 'wayback_failed' = ANY (k.reasons)) AS due
    FROM dashboard.links_completeness k JOIN ops.runs r ON r.run_id = k.run_id
    WHERE coalesce(k.wayback_failed, 0) > 0 AND r.status = 'done'
    ORDER BY k.domain, k.window_from", what = "Reading where a Wayback check is open")
  if (!is.null(res)) { res$window_from <- as.Date(res$window_from); res$window_to <- as.Date(res$window_to) }
  res
}

# ---- job starts ---------------------------------------------------------------------

#' Start a job in the background through core/launch.R.
#' @return list(started, pid, log, command, error)
app_launch <- function(job, options) {
  options$db <- app_db()
  res <- tryCatch(launch_job(job, options, started_by = "dashboard"), error = function(e) e)
  if (inherits(res, "error")) return(list(started = FALSE, error = conditionMessage(res), command = NA_character_))
  c(list(started = TRUE, error = NULL), res)
}

#' Start a links job (jobs/run_links.R). All active outlets = no --outlets option.
app_start_links_job <- function(from, to, outlets, dry_run = FALSE) {
  all <- setequal(outlets, app_outlets("links"))
  app_launch("links", list(from = app_fmt_date(from), to = app_fmt_date(to),
                           outlets = if (all) NULL else outlets, `dry-run` = isTRUE(dry_run)))
}

#' Start an articles job (jobs/run_articles.R).
#' @param size links in the run (NULL with per_outlet)
#' @param sleep NULL, one number, or c(min, max) seconds after every request
#' @param statuses which open links: any of pending, retry, parse_failure
#' @param spread proportional, equal or custom (ART-11)
#' @param per_outlet custom spread: c("a.de=500", "b.de=200") (quota_format()); its domains are the run's outlets
#' @param order which open links of a domain first: random, oldest, newest
app_start_articles_job <- function(from, to, outlets, size, aggressiveness, sleep = NULL,
                                   statuses = c("pending", "retry"), spread = "proportional", per_outlet = NULL,
                                   order = "random", dry_run = FALSE) {
  all <- setequal(outlets, app_outlets("articles"))
  app_launch("articles", list(from = app_fmt_date(from), to = app_fmt_date(to),
                              outlets = if (all || length(per_outlet)) NULL else outlets,
                              size = if (length(per_outlet)) NULL else as.integer(size),
                              aggressiveness = as.integer(aggressiveness), sleep = sleep,
                              statuses = statuses, spread = spread, `per-outlet` = per_outlet, order = order,
                              `dry-run` = isTRUE(dry_run)))
}

#' Start a Wayback run for a finished sitemap run (jobs/run_links.R --wayback-of, WB-4): its open
#' lookups for the chosen domains; all_files = also the urlsets inside the window (recovery, LINKS-19).
app_start_wayback_job <- function(run_id, outlets, all_files = FALSE, dry_run = FALSE) {
  app_launch("links", list(`wayback-of` = app_fmt_id(run_id), outlets = outlets, `all-files` = isTRUE(all_files),
                           `dry-run` = isTRUE(dry_run)))
}

#' Start the parser check (jobs/run_parser_check.R); live = fetch current pages (needs the VPN).
app_start_parser_check <- function(live = FALSE, outlets = NULL) {
  app_launch("parser_check", if (live) list(live = TRUE, `no-upstream` = TRUE, `no-samples` = TRUE, outlets = outlets) else list())
}

#' Is a started job process still running?
app_job_running <- function(pid) isTRUE(tryCatch(launch_running(pid), error = function(e) FALSE))

#' The last lines of a job's log file.
app_job_log <- function(path, n = 40) {
  if (is.null(path) || !file.exists(path)) return(character())
  utils::tail(readLines(path, warn = FALSE, encoding = "UTF-8"), n)
}

#' One run with its progress, for the live progress dialog (APP-8).
#' @return list(run_id, kind, status, label, window_from, window_to, started_at, heartbeat_at, finished_at,
#'   error_message, parameters (list), progress (list or NULL)), or NULL if unknown or unreachable
app_run_progress <- function(run_id) {
  res <- app_try_query("
    SELECT run_id, kind, status, label, window_from, window_to, started_at, heartbeat_at, finished_at, error_message,
           parameters::text AS parameters, progress::text AS progress
    FROM ops.runs WHERE run_id = $1::bigint", list(as.numeric(run_id)),
    what = sprintf("Reading the progress of run %s", app_fmt_id(run_id)))
  if (is.null(res) || !nrow(res)) return(NULL)
  r <- as.list(res[1, ])
  r$parameters <- app_parse_json(r$parameters) %||% list()
  r$progress <- app_parse_json(r$progress)
  r
}

#' Completeness verdicts of a main links run (LINKS-8): the newest check per outlet, with the
#' explanation, by outlet (alphabetical); zero rows when the run has no check, NULL when the
#' database is not reachable. reasons and warnings as text ("{a,b}"): the Wayback mark (WB-5)
#' reads wayback_required / wayback_not_checked there (and wayback_failed of older checks).
app_links_completeness <- function(run_id) {
  app_try_query("
    SELECT domain, verdict, collected, reasons::text AS reasons, warnings::text AS warnings,
           links_window, links_dated, links_undated, links_edited, per_day, expected_per_day, share,
           zero_days, low_weeks::text AS low_weeks, low_months::text AS low_months, wayback_lookups, wayback_failed,
           explanation, checked_at
    FROM dashboard.links_completeness WHERE run_id = $1::bigint ORDER BY domain", list(as.numeric(run_id)),
    what = sprintf("Reading the completeness verdicts of run %s", app_fmt_id(run_id)))
}

#' JSON text from the database as a list; NULL when empty or unreadable.
app_parse_json <- function(txt) {
  if (is.null(txt) || length(txt) != 1 || is.na(txt) || !nzchar(txt)) return(NULL)
  tryCatch(jsonlite::fromJSON(txt), error = function(e) NULL)
}

#' Per-outlet progress of a links run read from its crawl tables, for runs that do not
#' store it themselves (started before APP-8). Same file definitions as
#' pipeline/1_links/progress.R; clean links are not known here, links in the window are.
#' @return data.frame(domain, sitemaps, sitemaps_done, statuses, requests, files, files_done,
#'   files_failed, links_window) or NULL
app_links_progress_db <- function(run_id, from, to) {
  app_try_query("
    WITH c AS (SELECT c.crawl_id, c.status, c.request_count, o.domain
               FROM links.sitemap_crawls c JOIN config.sitemaps s USING (sitemap_id) JOIN config.outlets o USING (outlet_id)
               WHERE c.run_id = $1::bigint),
    n AS (SELECT c.domain, n.root_tag,
                 coalesce(n.processing_status = 'excluded_by_string'
                          OR (n.processing_status = 'excluded_by_date'
                              AND n.excluded_by IN ('url_date', 'input_url_date', 'pagination_abort')), false) AS skip,
                 n.processing_status IN ('response_error', 'xml_error', 'unsupported_root_tag') AS failed
          FROM links.sitemap_nodes n JOIN c USING (crawl_id)),
    f AS (SELECT domain, count(*) FILTER (WHERE NOT skip) AS files,
                 count(*) FILTER (WHERE NOT skip AND (root_tag IN ('urlset', 'sitemapindex', 'other') OR failed)) AS files_done,
                 count(*) FILTER (WHERE NOT skip AND failed) AS files_failed
          FROM n GROUP BY domain),
    k AS (SELECT domain, count(*) AS sitemaps, count(*) FILTER (WHERE status <> 'in_progress') AS sitemaps_done,
                 string_agg(status, ',') AS statuses, sum(request_count) AS requests
          FROM c GROUP BY domain),
    w AS (SELECT l.outlet_id, count(DISTINCT s.link_id) AS links_window
          FROM links.link_sightings s JOIN links.links l ON l.link_id = s.link_id
          WHERE s.run_id = $1::bigint AND (s.sitemap_date IS NULL OR s.sitemap_date BETWEEN $2::date AND $3::date)
          GROUP BY l.outlet_id)
    SELECT k.domain, k.sitemaps, k.sitemaps_done, k.statuses, k.requests,
           coalesce(f.files, 0) AS files, coalesce(f.files_done, 0) AS files_done, coalesce(f.files_failed, 0) AS files_failed,
           coalesce(w.links_window, 0) AS links_window
    FROM k LEFT JOIN f USING (domain)
    LEFT JOIN config.outlets o ON o.domain = k.domain
    LEFT JOIN w ON w.outlet_id = o.outlet_id
    ORDER BY k.domain",
    list(as.numeric(run_id), as.character(from), as.character(to)),
    what = sprintf("Counting the sitemap files of run %s", app_fmt_id(run_id)))
}

#' The run a started job recorded (the newest run started from the dashboard after `since`).
app_run_started_since <- function(kind, since) {
  res <- app_try_query("
    SELECT run_id, status, error_message FROM ops.runs
    WHERE kind = $1 AND started_by = 'dashboard' AND created_at >= $2::timestamptz
    ORDER BY run_id DESC LIMIT 1", list(kind, format(since, "%Y-%m-%d %H:%M:%OS3%z")),
    what = "Looking up the run of the started job")
  if (is.null(res) || !nrow(res)) NULL else res
}

# ---- small helpers ------------------------------------------------------------------

#' Today in German time, so "today" matches the outlets' publication dates.
app_today <- function() as.Date(format(Sys.time(), tz = "Europe/Berlin"))

#' "5 min ago", "3 h ago", "2 days ago" for a time in the past.
app_fmt_ago <- function(t) {
  if (is.null(t) || length(t) == 0 || is.na(t)) return("")
  s <- as.numeric(difftime(Sys.time(), as.POSIXct(t), units = "secs"))
  if (s < 90) "just now" else if (s < 5400) sprintf("%d min ago", round(s / 60))
  else if (s < 172800) sprintf("%d h ago", round(s / 3600)) else sprintf("%d days ago", round(s / 86400))
}

#' Time in Berlin as "YYYY-MM-DD HH:MM".
app_fmt_time <- function(t) ifelse(is.na(t), "–", format(as.POSIXct(t), "%Y-%m-%d %H:%M", tz = "Europe/Berlin"))

#' A window's length in words for the database box: "62 days", "1 day".
app_fmt_days <- function(from, to) {
  n <- as.integer(as.Date(to) - as.Date(from)) + 1L
  if (length(n) != 1 || is.na(n)) return("the chosen days")
  sprintf("%s %s", app_fmt_int(n), if (n == 1) "day" else "days")
}

#' A run id as text without scientific notation (bigint ids arrive as doubles).
app_fmt_id <- function(id) format(as.numeric(id), scientific = FALSE)
