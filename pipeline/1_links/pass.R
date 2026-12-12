# ==============================================================================
# pipeline/1_links/pass.R: one pass over one top-level sitemap (old Steps 7.3, 7.4, 8)
# ==============================================================================
#
# Purpose:   links_crawl_pass = step_8_recursive_processing_func:
#            - user agent of the pass: unset -> pool index 2, then (i mod 5) + 1 (L-21);
#            - budget 20 requests (15 and a 3 s pause after each request in
#              soft-block mode, L-17, L-22); stop after 5 consecutive non-200 (L-18);
#            - validate candidate pagination groups first (3 probes, counted as 3, L-14);
#            - next node: ungrouped by (parent, sort place, id), then grouped by
#              (parent, group, index, id) (L-13); failed nodes never again (L-25);
#            - non-200: block classification, counters, action (L-23, L-24);
#              200: counters reset; unreadable XML -> xml_error; root other than
#              urlset / sitemapindex -> unsupported_root_tag (also "sitemap",
#              which the old code accepted but never handled, so it refetched it
#              forever, Q-07); no default namespace -> xml_error (the old code
#              stopped with an error on every pass);
#            - urlset -> links_process_urlset (old step_7_4, L-11, L-15, L-36);
#              sitemapindex -> links_sort_children. New (Zorbey 2026-12-11,
#              LINKS-11): a urlset whose URL date lies in the window but whose
#              lastmods all lie after it (articles edited later) is kept too.
#            - numbered pages (LINKS-12, pages.R): when no node is left to fetch
#              and the crawl's sitemap has numbered pages, the next page is
#              fetched; 404/410 there is the end (a request without a node),
#              any other answer makes it a node of the crawl; after every page
#              that is a urlset, links_pages_after plans the next one.
#            Every request is recorded (ops.requests, stage links), every fetched
#            sitemap is stored as a file (ARCH-3), links of kept urlsets are
#            extracted (L-34) and written with the next persist.
# Inputs:    a crawl state and the run context.
# Outputs:   the updated state; pending writes.
# Side effects: HTTP requests; raw files under the raw-file root.
# ==============================================================================

#' Queue one request of the links stage; returns its run-wide sequence number
links_record_request <- function(st, ctx, node_url, url, resp, outcome, route, user_agent_id = NA_real_,
                                 block_category = NA_character_, action_taken = NA_character_) {
  ctx$seq$n <- ctx$seq$n + 1L
  non200 <- !identical(resp$status_code, 200L)
  snippet <- NA_character_
  if (non200 && length(resp$body_raw)) snippet <- substr(links_raw_text(utils::head(resp$body_raw, 4000)), 1, 2000)
  else if (non200 && !is.na(resp$body %||% NA)) snippet <- substr(resp$body, 1, 2000)
  st$pending$requests[[length(st$pending$requests) + 1L]] <- data.frame(
    local_seq = ctx$seq$n, node_url = node_url, url = url, user_agent_id = user_agent_id,
    ip_address = ctx$identity_ip %||% NA_character_,                   # the address it was sent from (CORE-7)
    requested_at = resp$requested_at, status_code = resp$status_code, outcome = outcome, route = route,
    block_category = block_category, action_taken = action_taken, error_message = resp$error_message,
    total_ms = resp$total_ms,
    response_bytes = if (length(resp$body_raw)) length(resp$body_raw) else NA_real_,
    content_type = resp$content_type %||% NA_character_, server = resp$server %||% NA_character_,
    retry_after = resp$retry_after %||% NA_character_, final_url = resp$final_url %||% NA_character_,
    response_headers = if (non200 && length(resp$headers)) as.character(jsonlite::toJSON(resp$headers, auto_unbox = TRUE)) else NA_character_,
    response_snippet = snippet, stringsAsFactors = FALSE)
  links_network_guard(ctx, resp)                                       # may wait for the connection or stop the run
  ctx$seq$n
}

#' Notice a lost connection instead of ticking off steps without answers (LINKS-8)
#'
#' Run 157 lost its connection during the Wayback steps and recorded 1,962 lookups that never
#' reached a server as done. Every request of the links stage passes here: answers without any
#' HTTP status (DNS, connection, timeout) are counted in a row across the run. At
#' links.network.check_after_failures in a row the connection is checked with the VPN lookup:
#' it works -> one host is down, go on; the lookup fails -> wait up to links.network.wait_minutes
#' for the connection to come back (vpn_await_connection). Back with the same IP, or (CORE-7,
#' 2026-12-11) with another IP of the same provider network (a VPN reconnect, e.g. after the Mac
#' slept: followed, links_identity_follow) -> go on. Anything else (another provider, home
#' network, still no connection) -> the run stops with a links_stop condition, which no
#' per-sitemap error handler swallows.
links_network_guard <- function(ctx, resp) {
  if (!is.na(resp$status_code %||% NA_integer_)) {
    ctx$net_fails <- 0L
    return(invisible(TRUE))
  }
  ctx$net_fails <- (ctx$net_fails %||% 0L) + 1L
  n <- ctx$settings$links$network %||% list()
  if (is.null(ctx$vpn_recheck) || ctx$net_fails < (n$check_after_failures %||% 5L)) return(invisible(TRUE))
  ctx$net_fails <- 0L
  v <- ctx$vpn_recheck(ctx$identity_ip)
  if (isTRUE(v$ok)) return(links_identity_follow(ctx, v))
  if (identical(v$result, "refused_lookup_failed")) {
    links_run_event(ctx, "warning", "network_lost", sprintf("no answer to %d requests in a row and the connection check said %s: waiting up to %s minutes",
                                                           n$check_after_failures %||% 5L, v$result, n$wait_minutes %||% 30))
    v <- vpn_await_connection(function() ctx$vpn_recheck(ctx$identity_ip), n, on_wait = function() links_beat(ctx), first = v)
    if (isTRUE(v$ok)) {
      links_run_event(ctx, "info", "network_back", sprintf("connection back after %s: the run goes on", vpn_outage_text(v)))
      return(links_identity_follow(ctx, v))
    }
  }
  stop(structure(class = c("links_stop", "error", "condition"),
                 list(message = sprintf("connection lost (%s): the run stopped instead of recording requests that got no answer", v$result),
                      call = NULL)))
}

#' After a check that passed: follow a new IP of the same provider network (CORE-7)
#'
#' The run goes on under the new IP: requests and blocks from now on are recorded with it, and its
#' identity row is uploaded at once so that the next requests can refer to it.
links_identity_follow <- function(ctx, v) {
  if (!isTRUE(v$changed)) return(invisible(TRUE))
  ctx$identity_ip <- v$ip; ctx$identity_org <- v$org
  links_run_event(ctx, "warning", "identity_changed",
                  "the VPN came back with another address of the same provider (reconnect): the run goes on under the new address")
  if (!is.null(ctx$con) && !is.null(ctx$buf)) buffer_upload(ctx$buf, ctx$con)
  invisible(TRUE)
}

#' A run event that belongs to no single crawl (written through the run's buffer)
links_run_event <- function(ctx, level, kind, message) {
  if (is.null(ctx$buf)) return(invisible(NULL))
  buffer_write(ctx$buf, "run_events", data.frame(at = buffer_time(Sys.time()), level = level, kind = kind, message = message))
  invisible(NULL)
}

#' Outcome label of a response (same vocabulary as the articles stage)
links_outcome <- function(resp) {
  if (!isTRUE(resp$success) || is.na(resp$status_code)) "network_error"
  else if (resp$status_code == 200L) "valid"
  else paste0("http_error_", resp$status_code)
}

#' Store a fetched sitemap file and queue its pointer; returns its sha256
links_store_xml <- function(st, ctx, text, request_seq) {
  if (is.null(text) || is.na(text) || !nzchar(text)) return(NA_character_)
  f <- raw_store(text, "urlset_xml", ctx$raw_root)
  st$pending$raw[[length(st$pending$raw) + 1L]] <- data.frame(kind = f$kind, rel_path = f$rel_path, sha256 = f$sha256,
                                                                bytes = f$bytes, stored_bytes = f$stored_bytes, request_seq = request_seq)
  f$sha256
}

#' Block classification of a non-200 response and the per-crawl counters (old step_7_3, L-23)
links_classify_failure <- function(st, status_code) {
  cat <- if (is.na(status_code) || status_code %in% c(401L, 403L, 407L)) "hard_block_indication"
         else if (status_code %in% c(406L, 408L, 429L, 503L)) "soft_block_indication" else "other_error"
  lg <- st$log
  prev <- function(k, field) if (identical(lg$category, k)) lg[[field]] else 0L
  soft <- if (cat == "soft_block_indication") prev("soft_block_indication", "soft") + 1L else 0L
  hard <- if (cat == "hard_block_indication") prev("hard_block_indication", "hard") + 1L else 0L
  other <- if (cat == "other_error") prev("other_error", "other") + 1L else 0L
  action <- if (soft > 10L) "soft_block_handling" else if (hard > 10L || other > 10L) "hard_block" else "logged"
  st$log <- list(category = cat, soft = soft, hard = hard, other = other, last_action = action)
  # Q-09 fixed (Zorbey 2026-12-11): a server error (5xx) of the main pass gets one more try in the retry
  # pass; 404/410 and other client errors stay final (the file is gone or moved)
  retry <- cat != "other_error" || (!is.na(status_code) && status_code >= 500L && identical(st$crawl$pass, "main"))
  if (retry) st$retry_any <- TRUE
  list(category = cat, action = action, retry = retry, counts = c(soft = soft, hard = hard, other = other))
}

#' Process a fetched urlset (old step_7_4_urlset_scraper_func)
#'
#' @param r row of the node; doc/ns the parsed file; xml_sha256 its stored copy
#' @return TRUE if the urlset was kept with lastmods inside the window
links_process_urlset <- function(st, ctx, r, doc, ns, xml_sha256, seen_at = Sys.time(), set = list()) {
  from <- ctx$window_from; to <- ctx$window_to
  url <- st$nodes$url[r]; grp <- st$nodes$pagination_group[r]; gidx <- st$nodes$pagination_index[r]
  lastmods <- links_doc_values(doc, ns, "lastmod")
  chk <- links_date_check_lastmods(lastmods, from, to)
  d <- as.Date(gsub("T.*", "", lastmods), "%Y-%m-%d"); d <- d[!is.na(d)]
  info <- c(set, list(lastmod_min = if (length(d)) min(d) else as.Date(NA), lastmod_max = if (length(d)) max(d) else as.Date(NA),
                      link_count = length(links_doc_values(doc, ns, "loc")), xml_sha256 = xml_sha256))
  if (!is.na(grp) && length(d) && max(d) < from) {                     # a group member before the window (L-15)
    links_node_update(st, url, processed = TRUE, processing_status = "excluded_by_date", in_range = "no", root_tag = "urlset",
                      pagination_group = grp, pagination_index = gidx, pagination_group_status = "date_before_range",
                      set = c(info, list(excluded_by = "lastmod")))
    links_tree_refresh(st, rt = "urlset", group = grp, group_status = "date_before_range")
    return(FALSE)
  }
  inside <- d[d >= from & d <= to]
  if (chk$reason == "in_range" && length(inside)) info <- c(info, list(in_range_min = min(inside), in_range_max = max(inside)))
  file_range <- c(st$nodes$url_date_from[r], st$nodes$url_date_to[r])
  edited <- chk$decision != "proceed" && links_file_edited_later(file_range, d, from, to)
  if (chk$decision == "proceed" || edited) {                           # kept: its links go to links.links (L-34)
    ex <- links_extract_urlset(doc)
    if (!nrow(ex) && isTRUE(info$link_count > 0)) {                  # Q-11 count check: links listed, none read
      links_event(st, "urlset_no_links", sprintf("%s lists %d <loc> entries but no article link could be read", url, info$link_count),
                  "warning")
    }
    if (nrow(ex)) {
      ex$node_url <- url; ex$seen_at <- seen_at
      st$pending$links[[length(st$pending$links) + 1L]] <- ex
      links_count_found(ctx, st$crawl$domain, ex, file_range)         # live clean-link counter (progress.R)
    }
  }
  # A file of the window whose links were all edited after its own date range is kept as well
  # (Zorbey 2026-12-11, TODO LINKS-11); its range_check stays out_of_range, so the Wayback
  # re-check still looks for the dates it had during the window (L-30).
  status <- if (chk$reason %in% c("in_range", "no_lastmod_found") || edited) "scraped" else "excluded_by_date"
  links_node_update(st, url, processed = TRUE, processing_status = status, in_range = chk$reason, root_tag = "urlset",
                    pagination_group = grp, pagination_index = gidx,
                    set = c(info, if (status == "excluded_by_date") list(excluded_by = "lastmod")))
  links_tree_refresh(st, rt = "urlset", group = grp)
  isTRUE(chk$decision == "proceed" && chk$reason == "in_range")
}

#' Validate a candidate pagination group with 3 probes (old step_8_2, L-14)
links_validate_group <- function(st, ctx, g) {
  rows <- which(st$nodes$pagination_group %in% g)
  probe <- rows[c(1, ceiling(length(rows) / 2), length(rows))]
  ua <- ctx$user_agents[ctx$user_agents$pool_index == 2, ][1, ]
  tags <- character(); dates <- as.Date(character())
  for (r in probe) {
    url <- st$nodes$url[r]
    resp <- http_perform(url, c(`User-Agent` = ua$user_agent), timeout = ctx$settings$links$http_timeout_seconds, as_raw = TRUE)
    links_record_request(st, ctx, url, url, resp, links_outcome(resp), "none", ua$user_agent_id)
    if (!isTRUE(resp$success) || !identical(resp$status_code, 200L)) next
    txt <- links_raw_text(resp$body_raw)
    doc <- if (is.na(txt)) NULL else tryCatch(xml2::read_xml(txt), error = function(e) NULL)
    tag <- if (is.null(doc)) NA_character_ else links_root_tag(doc)            # old: an error here ended the pass (Q-17)
    tags <- c(tags, tag)
    if (identical(tag, "urlset")) {
      ns <- links_doc_namespaces(doc)
      if (!is.null(ns)) {
        dd <- as.Date(gsub("T.*", "", links_doc_values(doc, ns, "lastmod")), "%Y-%m-%d"); dd <- dd[!is.na(dd)]
        if (length(dd)) dates <- c(dates, min(dd))
      }
    }
  }
  if (!(length(tags) == 3 && all(tags %in% "urlset"))) {
    for (r in rows) links_node_update(st, st$nodes$url[r], pagination_group_status = "invalid_urlsets")
    links_tree_refresh(st)
    return(FALSE)
  }
  k <- length(dates)
  up <- all(dates[-1] >= dates[-k] - 2); down <- all(dates[-1] <= dates[-k] + 2)
  status <- if (up) "valid_up" else if (down) "valid_down" else "invalid"
  for (r in rows) links_node_update(st, st$nodes$url[r], pagination_group_status = status)
  links_tree_refresh(st)
  status %in% c("valid_up", "valid_down")
}

#' One pass over one top-level sitemap (old step_8_recursive_processing_func)
#' @return number of requests made
links_crawl_pass <- function(st, ctx) {
  s <- ctx$settings$links
  pool <- ctx$user_agents
  cur <- st$crawl$ua_index
  cur <- if (is.na(cur) || cur == 0L) as.integer(s$first_user_agent) else (cur %% nrow(pool)) + 1L
  st$crawl$ua_index <- cur
  ua <- pool[pool$pool_index == cur, ][1, ]
  soft <- identical(st$crawl$processing_flag, "softblock")
  max_req <- if (soft) s$requests_per_pass_softblock else s$requests_per_pass
  pause <- if (soft) s$softblock_sleep_seconds else 0
  st$crawl$iterations <- st$crawl$iterations + 1L
  req <- 0L; err <- 0L
  fetch_err <- links_status_fetch_err()
  repeat {
    if (req >= max_req || err >= s$consecutive_error_stop) break
    for (g in unique(st$nodes$pagination_group[st$nodes$pagination_group_status %in% "candidate"])) {
      links_validate_group(st, ctx, g)
      req <- req + 3L
      st$crawl$request_count <- st$crawl$request_count + 3L
    }
    n <- st$nodes
    cand <- which(!n$processing_status %in% fetch_err & !n$processed & (is.na(n$root_tag) | n$root_tag == "unknown"))
    a <- cand[is.na(n$pagination_group[cand]) & is.na(n$pagination_index[cand])]
    r <- if (length(a)) a[order(n$parent_key[a], n$sort_place[a], n$node_key[a])][1] else {
      b <- cand[!is.na(n$pagination_group[cand]) & !is.na(n$pagination_index[cand])]
      if (length(b)) b[order(n$parent_key[b], n$pagination_group[b], n$pagination_index[b], n$node_key[b])][1] else NA_integer_
    }
    page_no <- NA_integer_
    if (is.na(r)) {
      if (is.null(st$pages$next_url)) break
      url <- st$pages$next_url; page_no <- st$pages$next_no          # the next numbered page (pages.R)
    } else {
      url <- n$url[r]
    }
    resp <- http_perform(url, c(`User-Agent` = ua$user_agent), timeout = s$http_timeout_seconds, as_raw = TRUE)
    req <- req + 1L
    st$crawl$request_count <- st$crawl$request_count + 1L
    if (pause > 0) Sys.sleep(pause)
    links_beat(ctx)                                                    # live progress, time-throttled (progress.R)
    if (!is.na(page_no)) {
      st$pages$next_url <- NULL; st$pages$next_no <- NA_integer_
      if (isTRUE(resp$success) && isTRUE(resp$status_code %in% c(404L, 410L))) {
        links_pages_end(st, ctx, url, page_no, resp, ua$user_agent_id)   # past the last page: no file, no failure
        next
      }
      r <- links_node_update(st, url, parent_key = links_pages_parent(st), pagination_group = st$pages$base,
                             pagination_index = page_no)
    }

    if (!isTRUE(resp$success) || !identical(resp$status_code, 200L)) {
      f <- links_classify_failure(st, if (isTRUE(resp$success)) resp$status_code else NA_integer_)
      seq <- links_record_request(st, ctx, url, url, resp, links_outcome(resp), if (f$retry) "retry" else "none",
                                  ua$user_agent_id, f$category, f$action)
      if (f$action != "logged" && !identical(f$action, st$last_block_action)) {
        block_record(ctx$buf, st$crawl$outlet_id, ctx$identity_ip, if (f$action == "soft_block_handling") "soft_block_mode" else "hard_block",
                     list(sitemap = st$crawl$url, counts = as.list(f$counts), status_code = resp$status_code))
      }
      st$last_block_action <- f$action
      links_node_update(st, url, processing_status = "response_error",
                        set = list(retry_flag = f$retry, last_request_seq = seq))
      links_tree_refresh(st)
      err <- err + 1L
      next
    }
    st$log[c("soft", "hard", "other")] <- list(0L, 0L, 0L)          # a 200 resets the counters (L-18, L-23)
    err <- 0L
    doc <- links_read_sitemap(resp$body_raw, url)
    tag <- if (is.null(doc)) NA_character_ else links_root_tag(doc)
    ns <- if (is.null(doc)) NULL else links_doc_namespaces(doc)
    outcome <- if (is.null(doc) || (tag %in% c("urlset", "sitemapindex") && is.null(ns))) "xml_parse_error"
               else if (!tag %in% c("urlset", "sitemapindex")) "unsupported_root_tag" else "valid"
    route <- switch(outcome, valid = "crawl", xml_parse_error = if (identical(st$crawl$pass, "main")) "retry" else "none", "none")
    seq <- links_record_request(st, ctx, url, url, resp, outcome, route, ua$user_agent_id)
    text <- if (is.null(doc)) links_raw_text(resp$body_raw) else as.character(doc)
    sha <- links_store_xml(st, ctx, text, seq)
    if (outcome == "xml_parse_error") {
      if (!is.null(doc)) links_event(st, "no_default_namespace", paste(url, "declares no default namespace"), "warning")
      again <- identical(st$crawl$pass, "main")                        # Q-09 fixed: broken XML gets one more try (retry pass)
      if (again) st$retry_any <- TRUE
      links_node_update(st, url, processing_status = "xml_error", set = list(last_request_seq = seq, xml_sha256 = sha, retry_flag = again))
      links_tree_refresh(st)
      next
    }
    if (outcome == "unsupported_root_tag") {
      links_node_update(st, url, processing_status = "unsupported_root_tag", set = list(last_request_seq = seq, xml_sha256 = sha))
      links_tree_refresh(st)
      next
    }
    data.table::set(st$nodes, r, "last_request_seq", seq)
    if (tag == "urlset") {
      links_process_urlset(st, ctx, r, doc, ns, sha, seen_at = resp$requested_at)
      links_pages_after(st, ctx, url, doc, ns)                         # numbered pages: plan the next one (pages.R)
    } else {
      children <- links_doc_values(doc, ns, "loc")
      links_sort_children(st, r, children, ctx$excluded_pattern, ctx$window_from, ctx$window_to, ctx$date_patterns)
      links_node_update(st, url, processing_status = "subsitemap_sorted", root_tag = "sitemapindex",
                        set = list(xml_sha256 = sha, link_count = length(children)))
      links_tree_refresh(st, rt = "sitemapindex")
    }
  }
  links_tree_refresh(st)
  links_crawl_status(st)
  req
}
