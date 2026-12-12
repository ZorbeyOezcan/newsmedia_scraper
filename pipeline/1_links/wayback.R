# ==============================================================================
# pipeline/1_links/wayback.R: Wayback Machine backfill (old Steps 12 and 13)
# ==============================================================================
#
# Purpose:   - links_cdx_snapshots (step_12_get_snapshots_func): CDX list of
#              snapshot timestamps; any failure (transport, 429, >= 400, empty,
#              bad JSON, header row only) -> none.
#            - links_wayback_backfill (Step 12, L-29): for every sitemapindex of
#              every crawl, snapshots inside the Wayback window (window start to
#              window end + window_end_extra_days), pause after every CDX call;
#              each raw snapshot (id_) is read and every <loc> not yet in the
#              crawl becomes a new node. Q-19 fixed (Zorbey 2026-12-11): the new
#              entries go through the same string and URL-date filters as live
#              children (links_sort_children), and each counts once (the thesis
#              compared with a copy taken before the loop). The crawl goes back
#              to in progress.
#            - links_wayback_recheck (Step 13, L-30): every urlset whose
#              lastmods were all outside the window is looked up again; every
#              snapshot with a lastmod inside the window is processed as that
#              urlset (kept, links extracted). No pause after the CDX call in the
#              old code: settings recheck_cdx_pause_seconds (0 = as the thesis).
#            Every CDX call and snapshot fetch is recorded as a request of the
#            node it is about; snapshots are stored as files.
#            New (LINKS-8): after links.wayback.give_up_after_failures Wayback
#            failures in a row the run makes no more Wayback requests
#            (links_wayback_health); a lost connection stops the run
#            (links_network_guard, pass.R) instead of being swallowed per URL.
#            New (LINKS-18, 2026-12-12; no change to which links count):
#            - at most one Wayback request every links.wayback.min_interval_seconds
#              (run 166 got 429 after 5.5 h when the re-check sent 44 CDX calls in
#              one minute); a 429 is waited out (rate_limit_wait_seconds, up to
#              rate_limit_waits times in a row) and sent again, then the run makes no
#              more Wayback requests (links_wayback_request);
#            - the CDX call also asks for each snapshot's digest, and a snapshot whose
#              digest equals one already read for the same file is not fetched
#              (identical content gives the same links; skip_identical_snapshots);
#            - a Wayback pass (wayback_pass.R, --wayback-of <run>) does the lookups a
#              finished run left out; then only the nodes in st$wb_todo are looked up,
#              and with --all-files (st$wb_all, recovery, LINKS-19) also the urlsets
#              inside the window.
# Inputs:    crawl states, the run context.
# Outputs:   updated states; counts.
# Side effects: HTTP requests to the Wayback Machine.
# ==============================================================================

#' No snapshots: the empty result of links_cdx_snapshots
links_cdx_none <- function() data.frame(timestamp = character(), digest = character(), stringsAsFactors = FALSE)

#' Snapshots of a URL from the CDX API (old step_12_get_snapshots_func)
#'
#' The thesis asked only for the timestamps; the digest (a hash of the archived content) is asked
#' for too, so identical snapshots need not be fetched (LINKS-18).
#' @return data.frame(timestamp, digest); no rows on any failure (as the old code)
links_cdx_snapshots <- function(st, ctx, node_url) {
  if (isTRUE(ctx$wayback_off)) return(links_cdx_none())             # given up for this run (links_wayback_health)
  w <- ctx$settings$links$wayback
  q <- paste0(w$base_url, "/cdx/search/cdx?url=", utils::URLencode(node_url, reserved = TRUE), "&output=json&fl=timestamp,digest")
  resp <- links_wayback_request(st, ctx, node_url, q)
  links_record_request(st, ctx, node_url, q, resp, links_outcome(resp), "none")
  links_wayback_health(ctx, resp)
  if (!isTRUE(resp$success) || is.na(resp$status_code) || resp$status_code >= 400L) return(links_cdx_none())
  links_cdx_parse(links_raw_text(resp$body_raw))
}

#' Parse a CDX JSON answer (a header row, then one row per snapshot)
#' @return data.frame(timestamp, digest); digest NA when the answer has no digest column
links_cdx_parse <- function(txt) {
  if (is.na(txt) || !nzchar(txt)) return(links_cdx_none())
  e <- tryCatch(jsonlite::fromJSON(txt), error = function(e) NULL)
  if (is.null(e) || length(e) <= 1) return(links_cdx_none())
  m <- if (is.matrix(e)) e else matrix(unlist(e), ncol = 1)
  if (nrow(m) <= 1) return(links_cdx_none())
  head <- as.character(m[1, ]); m <- m[-1, , drop = FALSE]
  col <- function(name, fallback) {
    k <- match(name, head)
    if (is.na(k)) k <- fallback
    if (is.na(k) || k > ncol(m)) rep(NA_character_, nrow(m)) else as.character(m[, k])
  }
  data.frame(timestamp = col("timestamp", 1L), digest = col("digest", NA_integer_), stringsAsFactors = FALSE)
}

#' One request to the Wayback Machine, paced and with 429s waited out (LINKS-18)
#'
#' Sends at most one Wayback request every links.wayback.min_interval_seconds. A 429 (too many
#' requests) is recorded, waited out (rate_limit_wait_seconds, heartbeat kept) and sent again, at
#' most rate_limit_waits times in a row; if it is still 429, the run makes no more Wayback requests
#' (a Wayback pass, --wayback-of, can do the missing lookups later).
#' @param perform the HTTP call (tests pass a stand-in)
#' @return the last response; the caller records it (the 429s before it are recorded here)
links_wayback_request <- function(st, ctx, node_url, url, perform = http_perform) {
  w <- ctx$settings$links$wayback
  gap <- w$min_interval_seconds %||% 0
  max_waits <- as.integer(w$rate_limit_waits %||% 0L)
  waits <- 0L
  repeat {
    if (gap > 0 && !is.null(ctx$wb_last)) {
      rest <- gap - as.numeric(difftime(Sys.time(), ctx$wb_last, units = "secs"))
      if (rest > 0) Sys.sleep(rest)
    }
    ctx$wb_last <- Sys.time()
    resp <- perform(url, timeout = w$timeout_seconds, as_raw = TRUE)
    if (!identical(resp$status_code, 429L) || waits >= max_waits) break
    waits <- waits + 1L
    links_record_request(st, ctx, node_url, url, resp, links_outcome(resp), "none")
    wait <- w$rate_limit_wait_seconds %||% 300
    links_run_event(ctx, "info", "wayback_rate_limited",
                    sprintf("the Wayback Machine answered 429 (too many requests): waiting %s s, then trying again (%d of %d)",
                            wait, waits, max_waits))
    links_wayback_wait(ctx, wait)
  }
  if (identical(resp$status_code, 429L) && max_waits > 0L && !isTRUE(ctx$wayback_off)) {
    ctx$wayback_off <- TRUE
    links_run_event(ctx, "warning", "wayback_unavailable",
                    sprintf("the Wayback Machine still answered 429 after %d waits: no more Wayback requests in this run (finish them later: jobs/run_links.R --wayback-of %s)",
                            waits, ctx$wayback_of %||% ctx$run_id))
  }
  resp
}

#' Wait, keeping the heartbeat (the dashboard raises an alert when it stops)
links_wayback_wait <- function(ctx, seconds) {
  end <- Sys.time() + seconds
  repeat {
    left <- as.numeric(difftime(end, Sys.time(), units = "secs"))
    if (left <= 0) break
    Sys.sleep(min(30, left))
    links_beat(ctx)
  }
  invisible(NULL)
}

#' Fetch one raw snapshot; returns list(doc, ns, sha) or NULL
links_wayback_fetch <- function(st, ctx, node_url, ts) {
  if (isTRUE(ctx$wayback_off)) return(NULL)
  w <- ctx$settings$links$wayback
  u <- sprintf("%s/web/%sid_/%s", w$base_url, ts, node_url)
  resp <- links_wayback_request(st, ctx, node_url, u)
  links_wayback_health(ctx, resp)
  ok <- isTRUE(resp$success) && !is.na(resp$status_code) && resp$status_code < 400L
  txt <- if (ok) links_raw_text(resp$body_raw) else NA_character_
  doc <- if (!is.na(txt) && nzchar(txt)) tryCatch(xml2::read_xml(txt), error = function(e) NULL) else NULL
  seq <- links_record_request(st, ctx, node_url, u, resp,
                              if (ok && is.null(doc)) "xml_parse_error" else links_outcome(resp), "none")
  if (is.null(doc)) return(NULL)
  list(doc = doc, ns = links_doc_namespaces(doc), sha = links_store_xml(st, ctx, as.character(doc), seq), seq = seq)
}

#' Give the Wayback Machine up for the rest of the run after links.wayback.give_up_after_failures
#' failures in a row (no answer, 429, 5xx) while the connection itself works (LINKS-8)
#'
#' Without it, a Wayback outage costs a 30 s timeout per lookup (thousands in a long run). The
#' lookups left out are not done: the completeness check marks those newspapers (wayback_failed).
links_wayback_health <- function(ctx, resp) {
  sc <- resp$status_code %||% NA_integer_
  bad <- is.na(sc) || sc == 429L || sc >= 500L
  ctx$wb_fails <- if (bad) (ctx$wb_fails %||% 0L) + 1L else 0L
  limit <- ctx$settings$links$wayback$give_up_after_failures %||% 10L
  if (bad && ctx$wb_fails >= limit && !isTRUE(ctx$wayback_off)) {
    ctx$wayback_off <- TRUE
    links_run_event(ctx, "warning", "wayback_unavailable",
                    sprintf("the Wayback Machine failed %d times in a row: no more Wayback requests in this run (the completeness check marks the newspapers whose lookups are missing)",
                            ctx$wb_fails))
  }
  invisible(bad)
}

#' Timestamps of the snapshots inside the Wayback window
#'
#' With links.wayback.skip_identical_snapshots, a snapshot whose digest equals an earlier one of the
#' same file is left out (identical content, so the same links; LINKS-18). Snapshots without a known
#' digest (none, "-") are always kept.
#' @param snaps data.frame(timestamp, digest) from links_cdx_snapshots
#' @return the timestamps to fetch, oldest first; attribute "skipped" = identical ones left out
links_wayback_select <- function(snaps, ctx) {
  ts <- snaps$timestamp
  d <- suppressWarnings(as.Date(substr(ts, 1, 8), "%Y%m%d"))
  keep <- !is.na(ts) & !is.na(d) & d >= ctx$wayback_from & d <= ctx$wayback_to & grepl("^[0-9]{14}$", ts)
  sel <- snaps[keep, , drop = FALSE]
  sel <- sel[order(sel$timestamp), , drop = FALSE]
  skipped <- 0L
  if (!isFALSE(ctx$settings$links$wayback$skip_identical_snapshots) && nrow(sel)) {
    dg <- sel$digest
    known <- !is.na(dg) & grepl("^[A-Za-z0-9+/=]{16,}$", dg)          # a real hash; "-" or empty means unknown
    dup <- known & duplicated(ifelse(known, dg, NA_character_))
    skipped <- sum(dup)
    sel <- sel[!dup, , drop = FALSE]
  }
  structure(sel$timestamp, skipped = skipped)
}

#' The nodes a Wayback step looks up in a crawl: all of a kind, or in a Wayback pass only the open ones
links_wayback_todo <- function(st, urls) if (is.null(st$wb_todo)) urls else urls[urls %in% st$wb_todo]

#' Step 12: add sitemap entries that only archived versions of a sitemapindex list (L-29)
#' @return number of nodes added per crawl (named by sitemap url)
links_wayback_backfill <- function(states, ctx) {
  pause <- ctx$settings$links$wayback$cdx_pause_seconds
  todo <- lapply(states, function(st) links_wayback_todo(st, st$nodes$url[st$nodes$root_tag == "sitemapindex"]))   # fixed before the loop, as the old code
  added <- integer()
  for (i in seq_along(states)) {
    st <- states[[i]]
    total <- 0L; skipped <- 0L
    for (u in todo[[i]]) {
      res <- tryCatch({
        snaps <- links_cdx_snapshots(st, ctx, u)
        if (pause > 0) Sys.sleep(pause)
        sel <- links_wayback_select(snaps, ctx)
        skipped <- skipped + attr(sel, "skipped")
        for (t in sel) {
          snap <- links_wayback_fetch(st, ctx, u, t)
          if (is.null(snap) || is.null(snap$ns)) next
          locs <- trimws(links_doc_values(snap$doc, snap$ns, "loc"))
          locs <- locs[grepl("^https?://[^/[:space:]]+", locs) & !grepl("[[:space:]]", locs)]
          new <- unique(locs[!locs %in% st$nodes$url])               # against the crawl as it is now (Q-19 fixed)
          if (!length(new)) next
          links_sort_children(st, links_node_row(st, u), new, ctx$excluded_pattern, ctx$window_from, ctx$window_to,
                              ctx$date_patterns, source = "wayback_index", wayback_timestamp = t)   # the live filters (Q-19 fixed)
          total <- total + length(new)
          links_tree_refresh(st, rt = "sitemapindex")
        }
        TRUE
      }, error = function(e) {
        if (inherits(e, "links_stop")) stop(e)                       # lost connection: the run stops (pass.R)
        links_event(st, "wayback_error", sprintf("Wayback backfill of %s: %s", u, conditionMessage(e)), "warning")
        FALSE
      })
      links_beat(ctx)                                                  # heartbeat + progress during the Wayback steps
    }
    if (total > 0L) {
      st$crawl$ua_index <- NA_integer_                               # the old master update reset the user agent
      links_crawl_status(st)
      links_event(st, "wayback_backfill", sprintf("%d sitemap entries added from archived versions", total), "info",
                  list(added = total, identical_skipped = skipped))
    }
    added[st$crawl$url] <- total
  }
  added
}

#' Step 13: archived versions of urlsets whose current lastmods are all outside the window (L-30)
#' @return number of urlsets kept per crawl
links_wayback_recheck <- function(states, ctx) {
  pause <- ctx$settings$links$wayback$recheck_cdx_pause_seconds %||% 0
  todo <- lapply(states, function(st) {                              # a recovery pass (--all-files) reads every urlset (LINKS-19)
    links_wayback_todo(st, st$nodes$url[st$nodes$root_tag == "urlset" & (isTRUE(st$wb_all) | st$nodes$range_check %in% "out_of_range")])
  })
  kept <- integer()
  for (i in seq_along(states)) {
    st <- states[[i]]
    total <- 0L; skipped <- 0L
    for (u in todo[[i]]) {
      tryCatch({
        snaps <- links_cdx_snapshots(st, ctx, u)
        if (pause > 0) Sys.sleep(pause)
        sel <- links_wayback_select(snaps, ctx)
        skipped <- skipped + attr(sel, "skipped")
        for (t in sel) {
          snap <- links_wayback_fetch(st, ctx, u, t)
          if (is.null(snap)) next
          if (is.null(snap$ns)) stop("snapshot without a default namespace")   # old: the error ended this urlset's loop
          chk <- links_date_check_lastmods(links_doc_values(snap$doc, snap$ns, "lastmod"), ctx$window_from, ctx$window_to)
          if (chk$decision == "proceed" && chk$reason == "in_range") {
            r <- links_node_row(st, u)
            if (links_process_urlset(st, ctx, r, snap$doc, snap$ns, snap$sha,
                                     set = list(source = "wayback_recheck", wayback_timestamp = t, last_request_seq = snap$seq))) {
              total <- total + 1L
            }
          }
        }
      }, error = function(e) {
        if (inherits(e, "links_stop")) stop(e)
        links_event(st, "wayback_error", sprintf("Wayback re-check of %s: %s", u, conditionMessage(e)), "warning")
      })
      links_beat(ctx)
    }
    st$wayback_done <- TRUE                                          # both Wayback steps have passed this crawl (progress.R)
    if (total > 0L) {
      st$crawl$ua_index <- NA_integer_
      links_crawl_status(st)
      links_event(st, "wayback_recheck", sprintf("%d urlsets kept from archived versions", total), "info",
                  list(kept = total, identical_skipped = skipped))
    }
    kept[st$crawl$url] <- total
  }
  kept
}
