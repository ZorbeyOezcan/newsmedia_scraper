# ==============================================================================
# pipeline/2_articles/parser_check_live.R: live parser test (TODO ART-9)
# ==============================================================================
#
# Purpose:   The offline check (parser_check.R) runs the parsers on stored
#            2025 pages, so it cannot tell whether a parser still works on
#            today's HTML. This test fetches a few article pages per active
#            outlet, the way the articles stage does (VPN gate, session
#            headers, timeout, every page stored), and runs on each page:
#            - the outlet's chosen parser with the full routing of the
#              articles stage (would this page become an article?);
#            - today's vendored paperboy parser;
#            - the thesis parser, where one exists.
#            Old links work for this: a 2025 article fetched today comes in
#            today's page template.
#            Polite by design: a few pages per outlet (settings
#            parser_check.live_per_outlet), outlets interleaved, a pause after
#            every request. The requests are recorded (ops.requests, stage
#            parser_check) without a link_id, so the link queue (status,
#            attempts, back-off) stays untouched.
# Inputs:    a writer connection, the run's buffer, the outlets, settings.
# Outputs:   one row per outlet with the live counts (ops.parser_checks
#            live_* columns) and the per-page results for `details`.
# Side effects: none when sourced. articles_live_check() sends HTTP requests,
#            writes the buffer and data/raw/.
# ==============================================================================

#' Candidate links for the live test: per outlet the most recently listed links
#'
#' Links with the newest sitemap date (then the newest sighting) per outlet,
#' skipping links in error (404/410: the page is gone) and links with an
#' active exclusion label (not articles). Returns up to `candidates` links per
#' outlet; articles_live_pick() draws the sample from them.
#' @return data.frame(link_id, outlet_id, url, sitemap_date)
articles_live_candidates <- function(con, outlet_ids, candidates = 30L) {
  if (!length(outlet_ids)) return(data.frame(link_id = numeric(), outlet_id = numeric(), url = character(), sitemap_date = as.Date(character())))
  DBI::dbGetQuery(con, "
    WITH ranked AS (
      SELECT l.link_id, l.outlet_id, l.url, max(s.sitemap_date) AS sitemap_date,
             row_number() OVER (PARTITION BY l.outlet_id
                                ORDER BY max(s.sitemap_date) DESC NULLS LAST, l.last_seen_at DESC, l.link_id DESC) AS rk
      FROM links.links l
      JOIN links.link_sightings s ON s.link_id = l.link_id
      WHERE l.outlet_id = ANY($1::bigint[])
        AND l.status <> 'error'
        AND NOT EXISTS (SELECT 1 FROM cleaning.exclusion_labels e WHERE e.link_id = l.link_id AND e.lifted_at IS NULL)
      GROUP BY l.link_id, l.outlet_id, l.url, l.last_seen_at)
    SELECT link_id, outlet_id, url, sitemap_date FROM ranked WHERE rk <= $2 ORDER BY outlet_id, rk",
    params = list(paste0("{", paste(outlet_ids, collapse = ","), "}"), as.integer(candidates)))
}

#' Draw `per_outlet` links per outlet from the candidates, in request order
#'
#' Random within each outlet's candidates, then interleaved round-robin across
#' outlets in a shuffled order (as an articles chunk, A-13), so no outlet gets
#' two requests in a row while others are waiting.
articles_live_pick <- function(candidates, per_outlet = 3L) {
  if (!nrow(candidates)) return(candidates)
  parts <- lapply(split(candidates, candidates$outlet_id), function(d) d[sample.int(nrow(d), min(per_outlet, nrow(d))), , drop = FALSE])
  picked <- do.call(rbind, parts)
  articles_build_chunk(picked, size = nrow(picked))
}

#' The parser results of one fetched page: chosen (with routing), paperboy, thesis
#'
#' @param outlet one row of config.outlets (domain, parser_choice, paperboy_file)
#' @param thesis_fn the thesis parser function or NULL
#' @return list(ok_paperboy, ok_thesis, same_text, error_paperboy, error_thesis)
articles_live_parse <- function(html, url, outlet, sandbox, thesis_fn) {
  p <- if (is.na(outlet$paperboy_file)) NULL else articles_parse_paperboy(sandbox, outlet$domain, html, url)
  t <- if (is.null(thesis_fn)) NULL else articles_parse_thesis(thesis_fn, html)
  list(
    ok_paperboy = if (is.null(p)) NA else articles_result_has_date_and_text(p),
    ok_thesis   = if (is.null(t)) NA else articles_result_has_date_and_text(t),
    same_text   = if (is.null(p) || is.null(t)) NA else
      isTRUE(!is.na(p$text) && !is.na(t$text) && identical(trimws(p$text), trimws(t$text))),
    error_paperboy = if (is.null(p) || is.na(p$error)) NA_character_ else gsub("\\s+", " ", p$error),
    error_thesis   = if (is.null(t) || is.na(t$error)) NA_character_ else gsub("\\s+", " ", t$error))
}

#' Run the live test over the picked links
#'
#' @param links data.frame(link_id, outlet_id, url) in request order (articles_live_pick())
#' @param outlets data.frame of config.outlets rows (outlet_id, domain, homepage_url, parser_choice, paperboy_file)
#' @param ctx list(buf, settings, identity_ip, user_agents, headers_cfg, raw_root, rules, sleep,
#'   vpn_recheck = function(expected_ip) -> list(ok, result))
#' @return list(outlets = data.frame per outlet, pages = data.frame per page, vpn_stop)
articles_live_check <- function(links, outlets, ctx) {
  s <- ctx$settings
  outlets <- outlets[outlets$outlet_id %in% links$outlet_id, , drop = FALSE]
  pool <- http_session_pool(outlets, ctx$user_agents, ctx$headers_cfg, s)
  for (p in pool) {
    ses <- p$sessions[[1]]
    buffer_write(ctx$buf, "sessions", data.frame(
      outlet_id = ses$outlet_id, slot = ses$slot, user_agent_id = ses$user_agent_id, browser_type = ses$browser,
      is_mobile = ses$is_mobile, accept = ses$accept, accept_language = ses$accept_language,
      accept_encoding = ses$accept_encoding, upgrade_insecure_requests = ses$upgrade_insecure_requests,
      homepage_referer = ses$homepage, created_at = buffer_time(ses$created_at)))
  }
  parsers <- articles_load_parsers(outlets)
  # today's paperboy runs on every outlet that has a file, whatever its chosen parser
  if (is.null(parsers$sandbox) && any(!is.na(outlets$paperboy_file))) parsers$sandbox <- articles_paperboy_sandbox()
  sandbox <- parsers$sandbox
  thesis <- lapply(setNames(outlets$domain, outlets$domain), function(d) {
    tryCatch(articles_load_thesis_parser(sub("[.].*$", "", d)), error = function(e) NULL)
  })
  urls_by_outlet <- split(links$url, links$outlet_id)
  recheck <- s$identity$recheck_every_requests %||% 500L
  pause <- function() {
    sl <- ctx$sleep %||% s$parser_check$live_sleep_seconds
    if (length(sl) == 1 && !is.na(sl) && sl > 0) Sys.sleep(sl) else if (length(sl) == 2) Sys.sleep(stats::runif(1, sl[1], sl[2]))
  }
  fetched_outcomes <- c("valid", "paywalled_content_or_missing_fields", "parsing_failed_no_paywall")
  pages <- vector("list", nrow(links))
  vpn_stop <- NA_character_
  for (i in seq_len(nrow(links))) {
    row <- links[i, ]
    key <- as.character(row$outlet_id)
    o <- outlets[outlets$outlet_id == row$outlet_id, , drop = FALSE][1, ]
    ses <- pool[[key]]$sessions[[1]]
    nh <- http_next_headers(ses, setdiff(urls_by_outlet[[key]], row$url), s)
    pool[[key]]$sessions[[1]] <- nh$session
    resp <- http_perform(row$url, nh$headers, nh$session$cookie_jar, s$articles$http_timeout_seconds)
    r <- articles_route_response(resp, row$url, o, parsers, ctx$rules)
    raw <- if (isTRUE(resp$success) && identical(resp$status_code, 200L)) raw_store(resp$body, "article_html", ctx$raw_root) else NULL
    non200 <- !identical(resp$status_code, 200L)
    req_seq <- buffer_write(ctx$buf, "requests", data.frame(
      stage = "parser_check", url = row$url, outlet_id = row$outlet_id, link_id = NA_real_, session_slot = ses$slot,
      ip_address = ctx$identity_ip, user_agent_id = ses$user_agent_id, referer = unname(nh$headers["Referer"]),
      connection = unname(nh$headers["Connection"]), sec_fetch_site = "same-site", is_first_request = nh$is_first_request,
      session_request_count = nh$session$request_count, requested_at = buffer_time(resp$requested_at),
      status_code = resp$status_code, outcome = r$outcome, route = "none", error_message = resp$error_message,
      total_ms = resp$total_ms, response_bytes = if (is.na(resp$body)) NA_real_ else nchar(resp$body, type = "bytes"),
      content_type = resp$content_type, server = resp$server, server_date = buffer_time(resp$server_date),
      retry_after = resp$retry_after, final_url = resp$final_url,
      response_headers = if (non200 && length(resp$headers)) as.character(jsonlite::toJSON(resp$headers, auto_unbox = TRUE)) else NA_character_,
      response_snippet = if (non200 && !is.na(resp$body)) substr(resp$body, 1, 2000) else NA_character_,
      html_sha256 = if (is.null(raw)) NA_character_ else raw$sha256))
    if (!is.null(raw)) {
      buffer_write(ctx$buf, "raw_files", data.frame(kind = raw$kind, rel_path = raw$rel_path, sha256 = raw$sha256,
                                                    bytes = raw$bytes, stored_bytes = raw$stored_bytes, request_seq = req_seq))
    }
    fetched <- r$outcome %in% fetched_outcomes
    lp <- if (fetched) articles_live_parse(resp$body, row$url, o, sandbox, thesis[[o$domain]]) else
      list(ok_paperboy = NA, ok_thesis = NA, same_text = NA, error_paperboy = NA_character_, error_thesis = NA_character_)
    pages[[i]] <- data.frame(
      outlet_id = row$outlet_id, link_id = row$link_id, url = row$url, status_code = resp$status_code,
      outcome = r$outcome, fetched = fetched, ok_chosen = r$outcome == "valid",
      ok_paperboy = lp$ok_paperboy, ok_thesis = lp$ok_thesis, same_text = lp$same_text,
      has_thesis = !is.null(thesis[[o$domain]]), has_paperboy = !is.na(o$paperboy_file),
      headline = if (is.na(r$fields$headline)) NA_character_ else substr(r$fields$headline, 1, 160),
      text_chars = if (is.na(r$fields$text)) NA_integer_ else nchar(r$fields$text),
      paywall = r$paywall, error_paperboy = lp$error_paperboy, error_thesis = lp$error_thesis,
      stringsAsFactors = FALSE)
    if (i %% recheck == 0) {
      v <- ctx$vpn_recheck(ctx$identity_ip)
      if (!isTRUE(v$ok)) { vpn_stop <- v$result; break }
    }
    if (i < nrow(links)) pause()
  }
  for (p in pool) {
    ses <- p$sessions[[1]]
    buffer_update_session(ctx$buf, ses$outlet_id, ses$slot, requests_made = ses$request_count)
  }
  pages <- do.call(rbind, pages[!vapply(pages, is.null, TRUE)])
  list(outlets = articles_live_summary(pages), pages = pages, vpn_stop = vpn_stop)
}

#' Per-outlet counts of the live pages (the ops.parser_checks live_* columns)
articles_live_summary <- function(pages) {
  if (is.null(pages) || !nrow(pages)) {
    return(data.frame(outlet_id = numeric(), live_pages = integer(), live_fetched = integer(), live_ok_chosen = integer(),
                      live_ok_paperboy = integer(), live_ok_thesis = integer(), live_same_text = integer()))
  }
  rows <- lapply(split(pages, pages$outlet_id), function(p) {
    f <- p[p$fetched, , drop = FALSE]
    count_or_na <- function(has, x) if (!any(has)) NA_integer_ else sum(x, na.rm = TRUE)
    data.frame(
      outlet_id        = p$outlet_id[1],
      live_pages       = nrow(p),
      live_fetched     = nrow(f),
      live_ok_chosen   = sum(f$ok_chosen),
      live_ok_paperboy = count_or_na(p$has_paperboy, f$ok_paperboy),
      live_ok_thesis   = count_or_na(p$has_thesis, f$ok_thesis),
      live_same_text   = count_or_na(p$has_thesis & p$has_paperboy, f$same_text))
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

#' One verdict per outlet for reports and the dashboard
#'
#' ok: every fetched page would become an article; partial: some would;
#' broken: pages came back but none would; not_fetched: no page came back
#' (blocked, bot pages, errors), so the parser could not be judged.
articles_live_verdict <- function(live_fetched, live_ok_chosen) {
  ifelse(is.na(live_fetched), NA_character_,
  ifelse(live_fetched == 0, "not_fetched",
  ifelse(live_ok_chosen == live_fetched, "ok",
  ifelse(live_ok_chosen == 0, "broken", "partial"))))
}

#' Add the live results to the rows of the offline check
#'
#' Fills the live_* columns of every outlet with live pages (adding a row for
#' an outlet the offline part did not cover) and puts the per-page results
#' into `details$live`.
#' @param rows data.frame from articles_run_parser_check()$rows (or NULL)
#' @param live result of articles_live_check()
#' @param outlets data.frame(outlet_id, domain) for outlets without an offline row
articles_parser_check_merge_live <- function(rows, live, outlets) {
  live_cols <- c("live_pages", "live_fetched", "live_ok_chosen", "live_ok_paperboy", "live_ok_thesis", "live_same_text")
  if (is.null(rows)) rows <- data.frame(outlet_id = numeric(), domain = character(), details = character())
  for (k in live_cols) rows[[k]] <- rep(NA_integer_, nrow(rows))
  if (is.null(live) || !nrow(live$outlets)) return(rows)
  for (i in seq_len(nrow(live$outlets))) {
    lo <- live$outlets[i, ]
    j <- match(lo$outlet_id, rows$outlet_id)
    if (is.na(j)) {
      new <- rows[0, , drop = FALSE][1, , drop = FALSE]
      new$outlet_id <- lo$outlet_id
      new$domain <- outlets$domain[match(lo$outlet_id, outlets$outlet_id)]
      if ("static_issues" %in% names(new)) new$static_issues <- "{}"
      new$details <- "{}"
      rows <- rbind(rows, new)
      j <- nrow(rows)
    }
    for (k in live_cols) rows[[k]][j] <- as.integer(lo[[k]])
    det <- if (is.na(rows$details[j]) || !nzchar(rows$details[j])) list() else jsonlite::fromJSON(rows$details[j], simplifyVector = FALSE)
    pg <- live$pages[live$pages$outlet_id == lo$outlet_id,
                     c("link_id", "url", "status_code", "outcome", "ok_chosen", "ok_paperboy", "ok_thesis", "same_text",
                       "text_chars", "headline", "paywall", "error_paperboy", "error_thesis"), drop = FALSE]
    det$live <- list(verdict = articles_live_verdict(lo$live_fetched, lo$live_ok_chosen), pages = pg)
    rows$details[j] <- as.character(jsonlite::toJSON(det, auto_unbox = TRUE, null = "null", na = "null", dataframe = "rows"))
  }
  rownames(rows) <- NULL
  rows
}

#' One parser-check run, start to finish (what jobs/run_parser_check.R calls)
#'
#' Offline part (ART-6): upstream comparison, static check, thesis comparison,
#' stored samples. Live part (ART-9, live = TRUE): VPN gate first (no
#' request without it), then a few pages per outlet. Records the run
#' (ops.runs, kind parser_check), the requests (with live) and one row per
#' outlet in ops.parser_checks.
#' @param outlets domains for the live part (NULL: every active outlet with scrape_articles)
#' @param upstream,samples run those offline parts
#' @param fetch_upstream,load_samples replaceable in tests
#' @return list(run_id, status, result = list(rows, summary), live, error)
articles_parser_check_run <- function(con, live = FALSE, outlets = NULL, per_outlet = NULL, upstream = TRUE, samples = TRUE,
                                      baseline_dir = NULL, started_by = Sys.getenv("NEWS_STARTED_BY", "terminal"),
                                      lookup = vpn_lookup, spool_dir = NULL, raw_root_dir = NULL, sleep = NULL,
                                      fetch_upstream = articles_fetch_paperboy, load_samples = articles_load_sample_pages) {
  s <- config_read_settings()
  per_outlet <- as.integer(per_outlet %||% s$parser_check$live_per_outlet %||% 3L)
  spool_dir <- spool_dir %||% here::here(s$buffer$spool_dir)
  raw_root_dir <- raw_root_dir %||% raw_root(s)
  if (live) buffer_recover(con, spool_dir, s$buffer$keep_days)
  config_sync(con)
  all_outlets <- DBI::dbGetQuery(con, "
    SELECT outlet_id, domain, status, scrape_articles, homepage_url, parser_choice, paperboy_file
    FROM config.outlets ORDER BY domain")
  live_outlets <- all_outlets[all_outlets$status == "active" & all_outlets$scrape_articles, ]
  if (!is.null(outlets)) {
    unknown <- setdiff(outlets, live_outlets$domain)
    if (length(unknown)) stop("Not active or not scraped: ", paste(unknown, collapse = ", "))
    live_outlets <- live_outlets[live_outlets$domain %in% outlets, ]
  }
  r <- run_start(con, "parser_check", label = if (live) "Parser check (live)" else "Parser robustness check",
                 parameters = list(upstream = upstream, samples = samples, baseline = !is.null(baseline_dir), live = live,
                                   live_per_outlet = if (live) per_outlet else NULL),
                 outlets = if (live) live_outlets$domain else NULL, started_by = started_by)
  run_id <- r$run_id
  fail <- function(msg, counts = NULL) {
    run_finish(con, run_id, "failed", counts = counts, error_message = msg)
    list(run_id = run_id, status = "failed", result = NULL, live = NULL, error = msg)
  }

  live_res <- NULL; buf_counts <- NULL
  if (live) {
    buf <- buffer_open(run_id, spool_dir)
    on.exit(buffer_close(buf), add = TRUE)
    upload <- function() {
      rec <- tryCatch(buffer_reconcile(buf, con), error = function(e) list(ok = FALSE, error = conditionMessage(e)))
      buf_counts <<- list(buffer = rec$buffer, database = rec$database)
      rec
    }
    gate <- vpn_check(buf, s, con = con, outlet_ids = live_outlets$outlet_id, lookup = lookup)
    if (!gate$ok) {
      upload()
      return(fail(sprintf("VPN gate refused (%s): no request was sent", gate$result), buf_counts))
    }
    cand <- articles_live_candidates(con, live_outlets$outlet_id, s$parser_check$live_candidates %||% 30L)
    picked <- articles_live_pick(cand, per_outlet)
    if (!nrow(picked)) {
      upload()
      return(fail("No links to test: the chosen outlets have no listed links yet (run the links job first)", buf_counts))
    }
    ua <- DBI::dbGetQuery(con, "SELECT user_agent_id, user_agent, browser, is_mobile FROM config.user_agents
                                WHERE pool = 'articles' AND active ORDER BY pool_index")
    ctx <- list(buf = buf, settings = s, identity_ip = gate$ip, user_agents = ua, headers_cfg = config_read_headers(),
                raw_root = raw_root_dir, rules = articles_load_rules(), sleep = sleep,
                vpn_recheck = function(expected) vpn_check(buf, s, expected_ip = expected, lookup = lookup))
    live_res <- tryCatch(articles_live_check(picked, live_outlets, ctx), error = function(e) e)
    rec <- upload()
    if (inherits(live_res, "error")) return(fail(paste("live test failed:", conditionMessage(live_res)), buf_counts))
    if (!isTRUE(rec$ok)) return(fail(rec$error %||% "buffer and database counts differ after the final upload", buf_counts))
    if (!is.na(live_res$vpn_stop)) return(fail(sprintf("identity check refused during the test (%s)", live_res$vpn_stop), buf_counts))
  }

  result <- tryCatch({
    tm <- config_read_yaml(here::here("config", "parsers", "thesis_2025", "MANIFEST.yaml"))$parsers
    thesis_manifest <- data.frame(
      clean_name = vapply(tm, `[[`, "", "clean_name"),
      domain     = vapply(tm, `[[`, "", "domain"),
      path       = here::here("config", "parsers", "thesis_2025", vapply(tm, `[[`, "", "file")),
      stringsAsFactors = FALSE)
    up <- if (upstream) fetch_upstream() else NULL
    sm <- if (samples) load_samples(all_outlets$domain[all_outlets$status %in% c("active", "paused", "removed")]) else NULL
    articles_run_parser_check(all_outlets[, c("outlet_id", "domain", "status", "paperboy_file")], thesis_manifest, up, baseline_dir, sm)
  }, error = function(e) e)
  if (inherits(result, "error")) return(fail(conditionMessage(result), buf_counts))

  rows <- articles_parser_check_merge_live(result$rows, live_res, all_outlets)
  rows$run_id <- run_id
  DBI::dbWithTransaction(con, {
    DBI::dbWriteTable(con, "check_rows", rows, temporary = TRUE, overwrite = TRUE)
    DBI::dbExecute(con, "
      INSERT INTO ops.parser_checks (run_id, outlet_id, checked_at, our_sha256, upstream_repo, upstream_commit,
        upstream_file, upstream_sha256, status, thesis_rule_status, vendored_parses, static_issues,
        sample_pages, sample_ok_paperboy, sample_ok_thesis, sample_same_text, details,
        live_pages, live_fetched, live_ok_chosen, live_ok_paperboy, live_ok_thesis, live_same_text)
      SELECT run_id, outlet_id, now(), our_sha256, upstream_repo, upstream_commit, upstream_file, upstream_sha256,
             status, thesis_rule_status, vendored_parses, coalesce(static_issues, '{}')::text[], sample_pages, sample_ok_paperboy,
             sample_ok_thesis, sample_same_text, details::jsonb,
             live_pages, live_fetched, live_ok_chosen, live_ok_paperboy, live_ok_thesis, live_same_text
      FROM check_rows")
    DBI::dbExecute(con, "DROP TABLE check_rows")
  })
  result$rows <- rows
  counts <- c(list(ops.parser_checks = nrow(rows)), result$summary,
              if (!is.null(live_res)) list(live_pages = nrow(live_res$pages), live_outlets = nrow(live_res$outlets)),
              if (!is.null(buf_counts)) list(buffer = buf_counts$buffer))
  run_finish(con, run_id, "done", counts = counts)
  list(run_id = run_id, status = "done", result = result, live = live_res, error = NULL)
}
