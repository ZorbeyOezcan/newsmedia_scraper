# ==============================================================================
# pipeline/2_articles/scrape.R: the request loop of an articles run (ART-3)
# ==============================================================================
#
# Purpose:   Translates run_scraper.Rmd's loop with old 04 (orchestrator),
#            05 (executor), 07 (analyzer) and 08 (domain tracker):
#            per link, in chunk order:
#            1. outlet stopped (kills >= kill_limit) -> skip, link untouched (A-19, A-20);
#            2. consecutive identical retry errors >= error_limit -> kill the
#               session, next one, kills + 1 (A-18; a block record, CORE-6);
#            3. all sessions used up -> skip (A-19);
#            4. headers of the session (A-10), request with timeout (CORE-5),
#               route (parse_page.R), every 200 page stored (ARCH-3);
#            5. tracker: a retry outcome with the same reason as before counts
#               up, a different one starts at 1, anything else resets (A-16, Q-23 kept);
#            6. after every URL, skipped ones included (as run_scraper.Rmd):
#               early stop when every outlet of the chunk is stopped (kill_limit
#               reached) or has used up its sessions (A-21; Q-20 fixed, Zorbey
#               2026-12-11: the thesis stopped at a hardcoded 5 kills, so the
#               levels did not do what their labels said), then the optional
#               sleep (A-15);
#            7. upload + heartbeat every batch of requests; VPN re-check every
#               N requests (CORE-4).
#            8. new (CORE-7, 2026-12-11): after articles.network.check_after_failures
#               requests in a row without any answer (at most the level's
#               error_limit, so it comes before a session is killed) the
#               connection is checked: gone -> wait up to wait_minutes for it,
#               then the error counts of the outage are cleared (they were the
#               connection, not the outlets); a VPN reconnect to another IP of
#               the same provider is followed at every check; anything else
#               stops the run as before.
#            Every result goes to the buffer at once (CORE-2).
# Inputs:    ctx (see articles_scrape()), the chunk, the outlets.
# Outputs:   buffer rows; a summary list.
# Side effects: sends HTTP requests; writes the buffer and raw files.
# ==============================================================================

#' A fresh per-outlet tracker (old func_08_initialize_tracker)
articles_tracker <- function(outlet_ids) {
  setNames(lapply(outlet_ids, function(o) list(errors = 0L, last_reason = NA_character_, kills = 0L,
                                               stopped = FALSE, exhausted = FALSE)), as.character(outlet_ids))
}

#' Identity check of an articles run: periodic, or after requests without any answer (CORE-4, CORE-7)
#'
#' @param after_failures NULL for the periodic re-check (a failed lookup stops the run), or the
#'   number of answerless requests in a row (a failed lookup means: wait for the connection)
#' @param event,beat the run's event writer and heartbeat
#' @return list(ok, result, outage, changed, ip, org)
articles_identity_check <- function(ctx, event, beat, after_failures = NULL) {
  net <- ctx$settings$articles$network %||% list()
  recheck <- function() ctx$vpn_recheck(ctx$identity_ip, ctx$identity_org)
  v <- recheck()
  outage <- !is.null(after_failures) && identical(v$result, "refused_lookup_failed")
  if (outage) {
    event("network_lost", sprintf("no answer to %d requests in a row and the connection check failed: waiting up to %s minutes",
                                  after_failures, net$wait_minutes %||% 30), "warning")
    v <- vpn_await_connection(recheck, net, on_wait = beat, first = v)
    if (isTRUE(v$ok)) event("network_back", sprintf("connection back after %s: the run goes on", vpn_outage_text(v)))
  }
  if (isTRUE(v$changed)) {
    event("identity_changed", "the VPN came back with another address of the same provider (reconnect): the run goes on under the new address",
          "warning")
  }
  list(ok = isTRUE(v$ok), result = v$result, outage = outage, changed = isTRUE(v$changed), ip = v$ip, org = v$org)
}

#' Update the tracker after a request (old func_08_update_domain_state)
articles_tracker_update <- function(t, route, reason) {
  if (route == "retry") {
    if (identical(reason, t$last_reason)) t$errors <- t$errors + 1L else { t$errors <- 1L; t$last_reason <- reason }
  } else { t$errors <- 0L; t$last_reason <- NA_character_ }
  t
}

#' Run the request loop over a chunk
#'
#' @param chunk data.frame(link_id, url, outlet_id) in request order
#' @param outlets data.frame of config.outlets rows for the chunk (outlet_id, domain,
#'   homepage_url, parser_choice, paperboy_file)
#' @param ctx list(con, buf, run_id, settings, level, sleep, raw_root, identity_ip,
#'   user_agents, headers_cfg, parsers, rules, vpn_recheck = function(expected_ip) -> list(ok, result, ip),
#'   beat = optional time-based heartbeat, run_beat())
#' @return summary list(requests, by_route, skipped, stopped_outlets, early_stop, vpn_stop)
articles_scrape <- function(chunk, outlets, ctx) {
  s <- ctx$settings
  lim <- config_aggressiveness(s, ctx$level)
  pool <- http_session_pool(outlets, ctx$user_agents, ctx$headers_cfg, s)
  for (p in pool) for (ses in p$sessions) {
    buffer_write(ctx$buf, "sessions", data.frame(
      outlet_id = ses$outlet_id, slot = ses$slot, user_agent_id = ses$user_agent_id, browser_type = ses$browser,
      is_mobile = ses$is_mobile, accept = ses$accept, accept_language = ses$accept_language,
      accept_encoding = ses$accept_encoding, upgrade_insecure_requests = ses$upgrade_insecure_requests,
      homepage_referer = ses$homepage, created_at = buffer_time(ses$created_at)))
  }
  tracker <- articles_tracker(outlets$outlet_id)
  outlet_of <- function(id) outlets[outlets$outlet_id == id, , drop = FALSE][1, ]
  urls_by_outlet <- split(chunk$url, chunk$outlet_id)
  event <- function(kind, message, level = "info", outlet_id = NA, details = list()) {
    buffer_write(ctx$buf, "run_events", data.frame(at = buffer_time(Sys.time()), level = level, kind = kind,
      outlet_id = outlet_id, message = message, details = as.character(jsonlite::toJSON(details, auto_unbox = TRUE, null = "null"))))
  }
  summary <- list(requests = 0L, skipped = 0L, by_route = c(article = 0L, error = 0L, parse_failure = 0L, retry = 0L),
                  stopped_outlets = character(), early_stop = FALSE, vpn_stop = NA_character_)
  batch <- s$buffer$upload_batch_size
  recheck <- s$identity$recheck_every_requests %||% 500L
  check_after <- min(s$articles$network$check_after_failures %||% 5L, lim$error_limit)   # before a session would be killed
  net_fails <- 0L
  event("chunk_start", sprintf("%d links of %d outlets, aggressiveness %d", nrow(chunk), nrow(outlets), ctx$level),
        details = list(error_limit = lim$error_limit, kill_limit = if (is.finite(lim$kill_limit)) lim$kill_limit else NULL))
  bs <- ctx$rules$broken_selectors
  bs <- bs[bs$domain %in% c("bot", outlets$domain), , drop = FALSE]
  for (k in seq_len(nrow(bs))) {
    event("rule_selector_broken", sprintf("%s rule for %s cannot be parsed and is skipped: %s", bs$kind[k], bs$domain[k], bs$selector[k]),
          "warning", details = as.list(bs[k, ]))
  }
  beat <- ctx$beat %||% function(progress = NULL) invisible(FALSE)
  sleep_after <- function() {
    beat(list(done = i, total = nrow(chunk), requests = summary$requests))   # at most once a minute (run_beat)
    sl <- if (!is.null(ctx$sleep)) ctx$sleep else s$articles$sleep_seconds
    if (length(sl) == 1 && !is.na(sl)) Sys.sleep(sl) else if (length(sl) == 2) Sys.sleep(stats::runif(1, sl[1], sl[2]))
  }
  early_stop_reached <- function() {                                # Q-20 fixed: every outlet stopped or out of sessions
    all(vapply(names(tracker), function(k) tracker[[k]]$kills >= lim$kill_limit || pool[[k]]$index > length(pool[[k]]$sessions), TRUE))
  }

  for (i in seq_len(nrow(chunk))) {
    row <- chunk[i, ]
    key <- as.character(row$outlet_id)
    t <- tracker[[key]]; p <- pool[[key]]; o <- outlet_of(row$outlet_id)
    skip <- FALSE
    if (t$kills >= lim$kill_limit) {                                       # outlet stopped for this run
      if (!t$stopped) {
        t$stopped <- TRUE
        block_record(ctx$buf, row$outlet_id, ctx$identity_ip, "outlet_stopped",
                     list(kills = t$kills, kill_limit = lim$kill_limit, level = ctx$level))
        event("outlet_stopped", sprintf("%s stopped for this run after %d killed sessions", o$domain, t$kills), "warning", row$outlet_id)
      }
      skip <- TRUE
    }
    if (!skip && t$errors >= lim$error_limit) {                                     # rotate the session
      old <- p$sessions[[p$index]]
      buffer_update_session(ctx$buf, row$outlet_id, old$slot, killed_at = Sys.time(),
                            kill_reason = sprintf("%s x%d", t$last_reason, t$errors), requests_made = old$request_count)
      block_record(ctx$buf, row$outlet_id, ctx$identity_ip, "session_killed",
                   list(consecutive_errors = t$errors, reason = t$last_reason, level = ctx$level), session_slot = old$slot)
      p$index <- p$index + 1L; t$kills <- t$kills + 1L; t$errors <- 0L; t$last_reason <- NA_character_
    }
    if (!skip && p$index > length(p$sessions)) {                           # every session used up
      if (!t$exhausted) {
        t$exhausted <- TRUE
        block_record(ctx$buf, row$outlet_id, ctx$identity_ip, "sessions_exhausted", list(kills = t$kills, level = ctx$level))
        event("sessions_exhausted", sprintf("all sessions of %s used up", o$domain), "warning", row$outlet_id)
      }
      skip <- TRUE
    }
    if (skip) {                                                            # A-20: nothing written, the link stays eligible
      tracker[[key]] <- t; pool[[key]] <- p; summary$skipped <- summary$skipped + 1L
      if (early_stop_reached()) {
        summary$early_stop <- TRUE
        event("early_stop", "every outlet of the chunk is blocked: run stopped early", "warning")
        break
      }
      sleep_after()
      next
    }
    ses <- p$sessions[[p$index]]
    nh <- http_next_headers(ses, setdiff(urls_by_outlet[[key]], row$url), s)
    p$sessions[[p$index]] <- nh$session
    resp <- http_perform(row$url, nh$headers, nh$session$cookie_jar, s$articles$http_timeout_seconds)
    r <- articles_route_response(resp, row$url, o, ctx$parsers, ctx$rules)

    raw <- if (isTRUE(resp$success) && identical(resp$status_code, 200L)) raw_store(resp$body, "article_html", ctx$raw_root) else NULL
    non200 <- !identical(resp$status_code, 200L)
    req_seq <- buffer_write(ctx$buf, "requests", data.frame(
      stage = "articles", url = row$url, outlet_id = row$outlet_id, link_id = row$link_id, session_slot = ses$slot,
      ip_address = ctx$identity_ip, user_agent_id = ses$user_agent_id, referer = unname(nh$headers["Referer"]),
      connection = unname(nh$headers["Connection"]), sec_fetch_site = "same-site", is_first_request = nh$is_first_request,
      session_request_count = nh$session$request_count, aggressiveness_level = ctx$level,
      requested_at = buffer_time(resp$requested_at), status_code = resp$status_code, outcome = r$outcome, route = r$route,
      error_message = resp$error_message, total_ms = resp$total_ms,
      response_bytes = if (is.na(resp$body)) NA_real_ else nchar(resp$body, type = "bytes"),
      content_type = resp$content_type, server = resp$server, server_date = buffer_time(resp$server_date),
      retry_after = resp$retry_after, final_url = resp$final_url,
      response_headers = if (non200 && length(resp$headers)) as.character(jsonlite::toJSON(resp$headers, auto_unbox = TRUE)) else NA_character_,
      response_snippet = if (non200 && !is.na(resp$body)) substr(resp$body, 1, 2000) else NA_character_,
      html_sha256 = if (is.null(raw)) NA_character_ else raw$sha256))
    if (!is.null(raw)) {
      buffer_write(ctx$buf, "raw_files", data.frame(kind = raw$kind, rel_path = raw$rel_path, sha256 = raw$sha256,
                                                    bytes = raw$bytes, stored_bytes = raw$stored_bytes, request_seq = req_seq))
    }
    f <- r$fields
    if (r$route == "article") {
      buffer_write(ctx$buf, "articles", data.frame(
        link_id = row$link_id, request_seq = req_seq, accessed_at = buffer_time(resp$requested_at),
        published_at = buffer_time(f$published_at), headline = f$headline, author = f$author, text = f$text,
        paywall = r$paywall, paywall_source = "rule", parser_path = r$parser_path,
        paywall_rule_path = ctx$rules$paths$paywall, source = "scraper"))
    } else if (r$route == "parse_failure") {
      buffer_write(ctx$buf, "parse_failures", data.frame(
        link_id = row$link_id, request_seq = req_seq, reason = "parsing_failed_no_paywall",
        published_at = buffer_time(f$published_at), headline = f$headline, author = f$author, text = f$text,
        paywall = FALSE, html_sha256 = raw$sha256, parser_path = r$parser_path))
    }
    tracker[[key]] <- articles_tracker_update(t, r$route, r$outcome)
    pool[[key]] <- p
    summary$requests <- summary$requests + 1L
    summary$by_route[r$route] <- summary$by_route[r$route] + 1L

    # early stop: every outlet of the chunk stopped or out of sessions (Q-20 fixed)
    if (early_stop_reached()) {
      summary$early_stop <- TRUE
      event("early_stop", "every outlet of the chunk is blocked: run stopped early", "warning")
      break
    }
    if (summary$requests %% batch == 0) {
      ok <- buffer_upload(ctx$buf, ctx$con)
      if (!isTRUE(ok)) event("upload_failed", paste("upload postponed:", attr(ok, "error") %||% "database unreachable"), "warning")
      else tryCatch(run_heartbeat(ctx$con, ctx$run_id, list(done = i, total = nrow(chunk), requests = summary$requests)),
                    error = function(e) NULL)
    }
    net_fails <- if (is.na(resp$status_code)) net_fails + 1L else 0L
    if (net_fails >= check_after || summary$requests %% recheck == 0) {
      g <- articles_identity_check(ctx, event, function() beat(list(done = i, total = nrow(chunk), requests = summary$requests)),
                                   after_failures = if (net_fails >= check_after) net_fails else NULL)
      net_fails <- 0L
      if (!g$ok) {
        summary$vpn_stop <- g$result
        event("vpn_stop", sprintf("identity check refused (%s): run stopped", g$result), "error")
        break
      }
      if (g$outage) {                                                  # the errors were the connection, not the outlets
        for (k in names(tracker)) { tracker[[k]]$errors <- 0L; tracker[[k]]$last_reason <- NA_character_ }
      }
      if (g$changed) {                                                 # follow the reconnect (CORE-7)
        ctx$identity_ip <- g$ip; ctx$identity_org <- g$org
        buffer_upload(ctx$buf, ctx$con)                                # its identity row before requests refer to it
      }
    }
    sleep_after()
  }
  for (p in pool) for (ses in p$sessions) {
    buffer_update_session(ctx$buf, ses$outlet_id, ses$slot, requests_made = ses$request_count)
  }
  summary$stopped_outlets <- names(tracker)[vapply(tracker, function(t) t$stopped || t$exhausted, TRUE)]
  summary
}
