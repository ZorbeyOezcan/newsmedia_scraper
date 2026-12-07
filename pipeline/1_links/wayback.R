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
#              crawl becomes a new node (they skip the string and URL-date
#              filters, Q-19, kept). The crawl goes back to in progress.
#            - links_wayback_recheck (Step 13, L-30): every urlset whose
#              lastmods were all outside the window is looked up again; every
#              snapshot with a lastmod inside the window is processed as that
#              urlset (kept, links extracted). No pause after the CDX call in the
#              old code: settings recheck_cdx_pause_seconds (0 = as the thesis).
#            Every CDX call and snapshot fetch is recorded as a request of the
#            node it is about; snapshots are stored as files.
# Inputs:    crawl states, the run context.
# Outputs:   updated states; counts.
# Side effects: HTTP requests to the Wayback Machine.
# ==============================================================================

#' Snapshot timestamps of a URL from the CDX API (old step_12_get_snapshots_func)
links_cdx_snapshots <- function(st, ctx, node_url) {
  w <- ctx$settings$links$wayback
  q <- paste0(w$base_url, "/cdx/search/cdx?url=", utils::URLencode(node_url, reserved = TRUE), "&output=json&fl=timestamp")
  resp <- http_perform(q, timeout = w$timeout_seconds, as_raw = TRUE)
  links_record_request(st, ctx, node_url, q, resp, links_outcome(resp), "none")
  if (!isTRUE(resp$success) || is.na(resp$status_code) || resp$status_code >= 400L) return(character())
  txt <- links_raw_text(resp$body_raw)
  if (is.na(txt) || !nzchar(txt)) return(character())
  e <- tryCatch(jsonlite::fromJSON(txt), error = function(e) NULL)
  if (is.null(e) || length(e) <= 1) return(character())
  as.character(unlist(if (is.matrix(e)) e[-1, ] else e[-1]))
}

#' Fetch one raw snapshot; returns list(doc, ns, sha) or NULL
links_wayback_fetch <- function(st, ctx, node_url, ts) {
  w <- ctx$settings$links$wayback
  u <- sprintf("%s/web/%sid_/%s", w$base_url, ts, node_url)
  resp <- http_perform(u, timeout = w$timeout_seconds, as_raw = TRUE)
  ok <- isTRUE(resp$success) && !is.na(resp$status_code) && resp$status_code < 400L
  txt <- if (ok) links_raw_text(resp$body_raw) else NA_character_
  doc <- if (!is.na(txt) && nzchar(txt)) tryCatch(xml2::read_xml(txt), error = function(e) NULL) else NULL
  seq <- links_record_request(st, ctx, node_url, u, resp,
                              if (ok && is.null(doc)) "xml_parse_error" else links_outcome(resp), "none")
  if (is.null(doc)) return(NULL)
  list(doc = doc, ns = links_doc_namespaces(doc), sha = links_store_xml(st, ctx, as.character(doc), seq), seq = seq)
}

#' Timestamps of the snapshots inside the Wayback window
links_wayback_select <- function(ts, ctx) {
  d <- suppressWarnings(as.Date(substr(ts, 1, 8), "%Y%m%d"))
  ts[!is.na(d) & d >= ctx$wayback_from & d <= ctx$wayback_to & grepl("^[0-9]{14}$", ts)]
}

#' Step 12: add sitemap entries that only archived versions of a sitemapindex list (L-29)
#' @return number of nodes added per crawl (named by sitemap url)
links_wayback_backfill <- function(states, ctx) {
  pause <- ctx$settings$links$wayback$cdx_pause_seconds
  todo <- lapply(states, function(st) st$nodes$url[st$nodes$root_tag == "sitemapindex"])   # fixed before the loop, as the old code
  added <- integer()
  for (i in seq_along(states)) {
    st <- states[[i]]
    existing <- st$nodes$url
    total <- 0L
    for (u in todo[[i]]) {
      res <- tryCatch({
        ts <- links_cdx_snapshots(st, ctx, u)
        if (pause > 0) Sys.sleep(pause)
        for (t in links_wayback_select(ts, ctx)) {
          snap <- links_wayback_fetch(st, ctx, u, t)
          if (is.null(snap) || is.null(snap$ns)) next
          locs <- trimws(links_doc_values(snap$doc, snap$ns, "loc"))
          locs <- locs[grepl("^https?://[^/[:space:]]+", locs) & !grepl("[[:space:]]", locs)]
          new <- locs[!locs %in% existing]
          if (!length(new)) next
          prow <- links_node_row(st, u)
          for (nl in new) {
            is_new <- is.na(links_node_row(st, nl))                   # decided before the insert
            links_node_update(st, nl, parent_key = st$nodes$node_key[prow], in_range = NA_character_,
                              set = if (is_new) list(source = "wayback_index", wayback_timestamp = t) else list())
            total <- total + 1L
          }
          links_node_update(st, u, root_tag = "sitemapindex")
          links_tree_refresh(st, rt = "sitemapindex")
        }
        TRUE
      }, error = function(e) {
        links_event(st, "wayback_error", sprintf("Wayback backfill of %s: %s", u, conditionMessage(e)), "warning")
        FALSE
      })
    }
    if (total > 0L) {
      st$crawl$ua_index <- NA_integer_                               # the old master update reset the user agent
      links_crawl_status(st)
      links_event(st, "wayback_backfill", sprintf("%d sitemap entries added from archived versions", total), "info", list(added = total))
    }
    added[st$crawl$url] <- total
  }
  added
}

#' Step 13: archived versions of urlsets whose current lastmods are all outside the window (L-30)
#' @return number of urlsets kept per crawl
links_wayback_recheck <- function(states, ctx) {
  pause <- ctx$settings$links$wayback$recheck_cdx_pause_seconds %||% 0
  todo <- lapply(states, function(st) st$nodes$url[st$nodes$root_tag == "urlset" & st$nodes$range_check %in% "out_of_range"])
  kept <- integer()
  for (i in seq_along(states)) {
    st <- states[[i]]
    total <- 0L
    for (u in todo[[i]]) {
      tryCatch({
        ts <- links_cdx_snapshots(st, ctx, u)
        if (pause > 0) Sys.sleep(pause)
        for (t in links_wayback_select(ts, ctx)) {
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
        links_event(st, "wayback_error", sprintf("Wayback re-check of %s: %s", u, conditionMessage(e)), "warning")
      })
    }
    if (total > 0L) {
      st$crawl$ua_index <- NA_integer_
      links_crawl_status(st)
      links_event(st, "wayback_recheck", sprintf("%d urlsets kept from archived versions", total), "info", list(kept = total))
    }
    kept[st$crawl$url] <- total
  }
  kept
}
