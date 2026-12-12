# ==============================================================================
# pipeline/1_links/tree.R: the crawl state of one top-level sitemap (old Step 7)
# ==============================================================================
#
# Purpose:   In-memory state of one crawl (old sitemap_id_<n>_progression_dt +
#            master row + response-log counters), with the old update rules:
#            - links_node_update = step_7_1_progression_update, as the old code
#              actually behaved. On an EXISTING row it changes only: processed,
#              processing_status, in_range, root_tag (only while "unknown") and
#              pagination group / index / status (only when a value is given).
#              Parent, sort place and "sorted" never change: in the old
#              data.table code `sort_place = sort_place` etc. referred to the
#              column itself (so a candidate pagination group survives sorting
#              and is validated; the catalogue's Q-10 reading was wrong).
#            - links_tree_refresh = the end of step_7_1: parent aggregation
#              (L-28), pagination early abort (L-15), dissolve (L-16).
#            - links_crawl_status = step_7_2 (status, processing flag, retry
#              reclassification; L-24, L-27). Q-08 fixed (LINKS-8): a crawl
#              that read no sitemap file because of errors ends as total_error.
#            Two guards the old code lacked, used only where it would have
#            hung (master loop forever): a fetched urlset is never set back to
#            in_progress, and a sitemapindex without children counts as done.
#            New (LINKS-12): a top-level sitemap with numbered pages
#            (config.sitemaps.pagination) keeps its crawl in progress while the
#            next page is still to be fetched (pages.R).
# Inputs:    the crawl's top-level sitemap.
# Outputs:   an environment holding the crawl, its nodes and pending writes.
# Side effects: none (state only).
# ==============================================================================

links_status_ok  <- function() c("excluded_by_string", "excluded_by_date", "scraped", "all_child_links_processed")
links_status_err <- function() c("response_error", "xml_error", "unsupported_root_tag", "all_processed_some_errors")
links_status_fetch_err <- function() c("response_error", "xml_error", "unsupported_root_tag")

#' A new crawl state for one top-level sitemap and pass
#' @param sm one row: sitemap_id, outlet_id, domain, url and optionally pagination (numbered pages, pages.R)
#' @param seeds retry pass: the URLs to fetch again, without parent (old retry progression, L-33);
#'   NULL: the top-level sitemap is the root node
links_crawl_state <- function(sm, pass = "main", source = "live", started_at = Sys.time(), seeds = NULL) {
  st <- new.env(parent = emptyenv())
  st$crawl <- list(crawl_id = NA_real_, sitemap_id = sm$sitemap_id, outlet_id = sm$outlet_id, domain = sm$domain, url = sm$url,
                   pass = pass, status = "in_progress", processing_flag = "normal", request_count = 0L, urlsets_kept = 0L,
                   iterations = 0L, ua_index = 0L, started_at = started_at, last_checked_at = as.POSIXct(NA), finished_at = as.POSIXct(NA))
  st$nodes <- data.table::data.table(
    node_key = integer(), parent_key = integer(), url = character(), root_tag = character(), processed = logical(),
    processing_status = character(), excluded_by = character(), range_check = character(),
    url_date_from = as.Date(character()), url_date_to = as.Date(character()), lastmod_min = as.Date(character()),
    lastmod_max = as.Date(character()), in_range_min = as.Date(character()), in_range_max = as.Date(character()),
    link_count = integer(), sort_place = integer(), pagination_group = character(), pagination_index = integer(),
    pagination_group_status = character(), source = character(), wayback_timestamp = character(), retry_flag = logical(),
    last_request_seq = integer(), xml_sha256 = character(), first_seen_at = as.POSIXct(character()),
    processed_at = as.POSIXct(character()), dirty = logical(), node_id = numeric())
  st$idx <- new.env(parent = emptyenv())                     # url -> row (= key)
  st$log <- list(category = NA_character_, soft = 0L, hard = 0L, other = 0L, last_action = NA_character_)
  st$retry_any <- FALSE
  st$pending <- list(requests = list(), raw = list(), links = list(), events = list())
  st$crawl_dirty <- TRUE
  st$default_source <- source
  if (is.null(seeds)) links_node_update(st, sm$url, parent_key = 0L)
  else links_nodes_insert(st, data.frame(url = unique(seeds), parent_key = NA_integer_, stringsAsFactors = FALSE))
  pg <- links_pages_init(st, if ("pagination" %in% names(sm)) sm$pagination else NA_character_, sm$url)
  if (!is.null(pg)) {                                        # the pages read so far form one group (pages.R)
    for (u in st$nodes$url) {
      k <- links_page_number(u, pg$base, pg$param)
      if (!is.na(k)) data.table::set(st$nodes, links_node_row(st, u), c("pagination_group", "pagination_index"), list(pg$base, k))
    }
  }
  st
}

#' Row of a URL in the crawl (NA if new)
links_node_row <- function(st, url) {
  r <- st$idx[[url]]
  if (is.null(r)) NA_integer_ else r
}

#' Insert or update a node exactly like old step_7_1_progression_update (without the refresh)
#'
#' @param set named list of new columns (excluded_by, url_date_from, lastmod_*, link_count, source,
#'   wayback_timestamp, retry_flag, xml_sha256, ...) written on insert and update
#' @return the row
links_node_update <- function(st, url, parent_key = NA_integer_, root_tag = "unknown", processed = FALSE,
                              processing_status = "in_progress", sort_place = NA_integer_, in_range = "unknown",
                              pagination_group = NA_character_, pagination_index = NA_integer_,
                              pagination_group_status = NA_character_, set = list()) {
  n <- st$nodes
  r <- links_node_row(st, url)
  now <- Sys.time()
  if (is.na(r)) {
    r <- nrow(n) + 1L
    row <- data.table::data.table(
      node_key = r, parent_key = as.integer(parent_key), url = url, root_tag = root_tag, processed = processed,
      processing_status = processing_status, excluded_by = NA_character_, range_check = as.character(in_range),
      url_date_from = as.Date(NA), url_date_to = as.Date(NA), lastmod_min = as.Date(NA), lastmod_max = as.Date(NA),
      in_range_min = as.Date(NA), in_range_max = as.Date(NA), link_count = NA_integer_, sort_place = as.integer(sort_place),
      pagination_group = pagination_group, pagination_index = as.integer(pagination_index),
      pagination_group_status = pagination_group_status, source = st$default_source, wayback_timestamp = NA_character_,
      retry_flag = FALSE, last_request_seq = NA_integer_, xml_sha256 = NA_character_, first_seen_at = now,
      processed_at = as.POSIXct(NA), dirty = TRUE, node_id = NA_real_)
    st$nodes <- n <- data.table::rbindlist(list(n, row), use.names = TRUE)
    assign(url, r, envir = st$idx)
  } else {
    old_status <- n$processing_status[r]
    keep_final <- n$root_tag[r] %in% c("urlset", "other") && !old_status %in% c("in_progress", "subsitemap_sorted") &&
      processing_status %in% c("in_progress", "subsitemap_sorted")
    if (keep_final) {                                        # guard: the old code would hang on this row
      links_event(st, "node_reset_refused", sprintf("%s stays %s (listed again)", url, old_status), "info")
    } else {
      data.table::set(n, r, c("processed", "processing_status", "range_check"),
                      list(processed, processing_status, as.character(in_range)))
    }
    if (n$root_tag[r] == "unknown") data.table::set(n, r, "root_tag", root_tag)
    if (!is.na(pagination_group)) data.table::set(n, r, "pagination_group", pagination_group)
    if (!is.na(pagination_index)) data.table::set(n, r, "pagination_index", as.integer(pagination_index))
    if (!is.na(pagination_group_status)) data.table::set(n, r, "pagination_group_status", pagination_group_status)
    data.table::set(n, r, "dirty", TRUE)
  }
  for (k in names(set)) data.table::set(n, r, k, set[[k]])
  links_node_finalise(st, r)
  r
}

#' Insert many NEW nodes at once (same values as links_node_update would give a new row)
#'
#' @param rows data.frame with url and any of the node columns; urls must not exist yet and be unique
links_nodes_insert <- function(st, rows) {
  if (!nrow(rows)) return(invisible(integer()))
  n <- st$nodes
  k <- nrow(n) + seq_len(nrow(rows))
  now <- Sys.time()
  col <- function(name, default) if (name %in% names(rows)) rows[[name]] else rep(default, nrow(rows))
  new <- data.table::data.table(
    node_key = k, parent_key = as.integer(col("parent_key", NA_integer_)), url = rows$url, root_tag = col("root_tag", "unknown"),
    processed = col("processed", FALSE), processing_status = col("processing_status", "in_progress"),
    excluded_by = col("excluded_by", NA_character_), range_check = as.character(col("range_check", "unknown")),
    url_date_from = as.Date(col("url_date_from", as.Date(NA))), url_date_to = as.Date(col("url_date_to", as.Date(NA))),
    lastmod_min = as.Date(NA), lastmod_max = as.Date(NA), in_range_min = as.Date(NA), in_range_max = as.Date(NA),
    link_count = NA_integer_, sort_place = as.integer(col("sort_place", NA_integer_)),
    pagination_group = col("pagination_group", NA_character_), pagination_index = as.integer(col("pagination_index", NA_integer_)),
    pagination_group_status = col("pagination_group_status", NA_character_), source = col("source", st$default_source),
    wayback_timestamp = col("wayback_timestamp", NA_character_), retry_flag = FALSE, last_request_seq = NA_integer_,
    xml_sha256 = NA_character_, first_seen_at = now, processed_at = as.POSIXct(NA), dirty = TRUE, node_id = NA_real_)
  st$nodes <- data.table::rbindlist(list(n, new), use.names = TRUE)
  for (i in seq_along(k)) {
    assign(rows$url[i], k[i], envir = st$idx)
    links_node_finalise(st, k[i])
  }
  invisible(k)
}

#' Keep the derived columns of a row consistent with its status (database CHECKs)
links_node_finalise <- function(st, r) {
  n <- st$nodes
  s <- n$processing_status[r]
  if (s == "excluded_by_string" && !n$excluded_by[r] %in% c("string", "input_string")) data.table::set(n, r, "excluded_by", "string")
  if (s == "excluded_by_date" && !n$excluded_by[r] %in% c("url_date", "lastmod", "pagination_abort", "input_url_date")) {
    data.table::set(n, r, "excluded_by", "lastmod")
  }
  if (!s %in% c("excluded_by_string", "excluded_by_date")) data.table::set(n, r, "excluded_by", NA_character_)
  final <- !s %in% c("in_progress", "subsitemap_sorted")
  if (final && is.na(n$processed_at[r])) data.table::set(n, r, "processed_at", Sys.time())
  if (!final) data.table::set(n, r, "processed_at", as.POSIXct(NA))
}

#' The end of old step_7_1: parent aggregation, pagination abort, dissolve
#'
#' @param rt,group,group_status the root tag, pagination group and group status of the update that
#'   triggered the refresh (the abort check only runs for a urlset update of a grouped row)
links_tree_refresh <- function(st, rt = "unknown", group = NA_character_, group_status = NA_character_) {
  n <- st$nodes
  ok <- links_status_ok(); err <- links_status_err(); fetch_err <- links_status_fetch_err()
  # parent aggregation (L-28), children before parents (a parent always has the smaller key)
  for (p in rev(which(n$root_tag == "sitemapindex"))) {
    kids <- n$processing_status[which(n$parent_key == n$node_key[p])]
    nk <- length(kids); done <- sum(kids %in% c(ok, err))
    new <- if (nk == 0 || all(kids %in% ok)) list(TRUE, "all_child_links_processed")     # nk == 0: guard (old: in progress forever)
           else if (all(kids %in% c(ok, err))) list(FALSE, "all_processed_some_errors")
           else list(FALSE, "in_progress")
    if (!identical(n$processing_status[p], new[[2]]) || !identical(n$processed[p], new[[1]])) {
      data.table::set(n, p, c("processed", "processing_status", "dirty"), list(new[[1]], new[[2]], TRUE))
      links_node_finalise(st, p)
    }
  }
  # pagination early abort (L-15): 3 consecutive members before the window (ascending index order,
  # descending only when the triggering update itself said valid_up, as the old code)
  if (rt == "urlset" && !is.na(group)) {
    g <- which(n$pagination_group %in% group)
    g <- g[order(n$pagination_index[g], decreasing = identical(group_status, "valid_up"))]
    r <- rle(ifelse(is.na(n$pagination_group_status[g]), paste0("<NA>", seq_along(g)), n$pagination_group_status[g]))
    if (any(r$values == "date_before_range" & r$lengths >= 3)) {
      ab <- which(n$pagination_group %in% group & !n$processed & !n$processing_status %in% fetch_err)
      for (a in ab) {
        data.table::set(n, a, c("processed", "processing_status", "pagination_group_status", "excluded_by", "dirty"),
                        list(TRUE, "excluded_by_date", "aborted", "pagination_abort", TRUE))
        links_node_finalise(st, a)
      }
    }
  }
  # dissolve a valid group that contains a sitemapindex (L-16)
  for (gname in unique(n$pagination_group[n$pagination_group_status %in% c("valid_up", "valid_down")])) {
    rows <- which(n$pagination_group %in% gname)
    if (any(n$root_tag[rows] == "sitemapindex")) {
      for (d in rows[!n$processing_status[rows] %in% fetch_err]) {
        if (n$root_tag[d] %in% c("urlset", "other") && n$processing_status[d] %in% ok) next   # guard, see header
        data.table::set(n, d, c("processed", "processing_status", "pagination_group_status", "pagination_group",
                                "pagination_index", "dirty"),
                        list(FALSE, "in_progress", "dissolved", NA_character_, NA_integer_, TRUE))
        links_node_finalise(st, d)
      }
    }
  }
  invisible(st)
}

#' Status, processing flag and retry reclassification of the crawl (old step_7_2)
links_crawl_status <- function(st) {
  s <- unique(stats::na.omit(st$nodes$processing_status))
  finals <- c(links_status_ok(), links_status_err())
  status <- if (any(s %in% c("in_progress", "subsitemap_sorted"))) "in_progress"
            else if (all(s %in% finals)) "fully_processed"
            else "in_progress"
  if (!is.null(st$pages$next_url)) status <- "in_progress"           # the next numbered page is still to come (pages.R)
  if (status == "fully_processed" && isTRUE(st$retry_any)) status <- "partially_processed_and_moved_to_retry"
  # Q-08 (fixed reporting, LINKS-8): a crawl that could not read a single sitemap file because of
  # response or XML errors (e.g. its sitemap answers 404) is a total_error, not "fully processed".
  # A top-level file that is merely no sitemap (an RSS feed: unsupported_root_tag) stays as before.
  if (status == "fully_processed" && !any(st$nodes$root_tag %in% c("urlset", "sitemapindex")) &&
      any(st$nodes$processing_status %in% c("response_error", "xml_error"))) status <- "total_error"
  flag <- switch(st$log$last_action %||% "none", logged = "normal", soft_block_handling = "softblock", hard_block = "retry", "normal")
  if (!identical(status, st$crawl$status)) {
    st$crawl$status <- status
    if (status != "in_progress") st$crawl$finished_at <- Sys.time() else st$crawl$finished_at <- as.POSIXct(NA)
  }
  st$crawl$processing_flag <- flag
  st$crawl$urlsets_kept <- sum(st$nodes$processing_status == "scraped" & !is.na(st$nodes$xml_sha256))
  st$crawl$last_checked_at <- Sys.time()
  st$crawl_dirty <- TRUE
  invisible(status)
}

#' Queue a run event of this crawl (written with the next persist)
links_event <- function(st, kind, message, level = "info", details = list()) {
  st$pending$events[[length(st$pending$events) + 1L]] <- data.frame(
    at = Sys.time(), level = level, kind = kind, outlet_id = st$crawl$outlet_id, message = message,
    details = as.character(jsonlite::toJSON(details, auto_unbox = TRUE, null = "null")))
  invisible(NULL)
}
