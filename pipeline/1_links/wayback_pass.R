# ==============================================================================
# pipeline/1_links/wayback_pass.R: a Wayback-only pass for a finished links run (TODO LINKS-18)
# ==============================================================================
#
# Purpose:   Run 166 (2025-03-01 – 2025-12-31) got 429 from the Wayback Machine
#            after 5.5 h of Wayback steps and left most of its lookups undone;
#            nothing could do them later. A Wayback pass (links_run(wayback_of =
#            <run>), jobs/run_links.R --wayback-of <run>) is a run of its own:
#            - links_wayback_pass_plan: the main run's finished crawls that still
#              have open lookups (links.wayback_lookups(): no run did them yet);
#            - links_wayback_pass_state: each such crawl's tree as the main run
#              left it, read from the database, as the starting state of a new
#              crawl with pass 'wayback'. Only the files the pass works on (the
#              open lookups, their parents, what the archived versions add) are
#              written to the new crawl; the rest is there only so that the
#              backfill does not take files the crawl already has for new ones;
#            - then links_run does the backfill and the re-check on the open
#              lookups only (st$wb_todo) and the second crawl of what they add,
#              exactly as the main run's own Wayback steps; links.completeness()
#              of the main run counts the pass.
#            Recovery (Zorbey 2026-12-12, LINKS-19, methodological: "recover"):
#            with all_files = TRUE (--all-files) the pass also reads the archived
#            versions of every urlset of the chosen outlets that lies inside the
#            window, not only of those whose lastmods all lie outside it (L-30). It
#            brings back articles an outlet took out of a sitemap file it still
#            has (tagesspiegel.de's agency copy, ndr.de's audio pages and short
#            news); their links count for the window by the dates the archived
#            versions give them.
#            Crawls of the main run that ended with an error or never finished
#            are left out (rerun the window). Block-type failures of the pass's
#            own crawl go to the next retry pass of the main run (run.R).
# Inputs:    a connection, the main run id, the run options.
# Outputs:   the plan; crawl states.
# Side effects: none (reads the database).
# ==============================================================================

#' The crawls and open Wayback lookups of a finished main links run
#'
#' @param all_files TRUE: also every urlset inside the window that no run has looked up yet (recovery)
#' @return list(run = the main run's row, sm = sitemaps to crawl (with from_crawl), open = data.frame(sitemap_id, url))
links_wayback_pass_plan <- function(con, run_id, outlets = NULL, sitemaps = NULL, all_files = FALSE) {
  run <- DBI::dbGetQuery(con, "
    SELECT run_id, kind, status, window_from, window_to, coalesce(parameters->>'pass', 'main') AS pass
    FROM ops.runs WHERE run_id = $1", params = list(run_id))
  if (!nrow(run) || !identical(run$kind, "links")) stop(sprintf("Run %s is not a links run.", run_id))
  if (!identical(run$pass, "main")) stop(sprintf("Run %s is a %s pass: give its main run.", run_id, run$pass))
  if (!identical(run$status, "done")) stop(sprintf("Run %s is %s: a Wayback pass needs a finished run (status done).", run_id, run$status))
  open <- DBI::dbGetQuery(con, "SELECT sitemap_id, url FROM links.wayback_lookups($1, $2) WHERE NOT done",
                          params = list(run_id, isTRUE(all_files)))
  sm <- DBI::dbGetQuery(con, "
    SELECT c.sitemap_id, s.url, o.outlet_id, o.domain, s.legacy_layer_1_url_id, NULL::text AS pagination, c.crawl_id AS from_crawl
    FROM links.sitemap_crawls c JOIN config.sitemaps s USING (sitemap_id) JOIN config.outlets o ON o.outlet_id = s.outlet_id
    WHERE c.run_id = $1 AND c.pass = 'main' AND c.status IN ('fully_processed', 'partially_processed_and_moved_to_retry')
    ORDER BY s.legacy_layer_1_url_id NULLS LAST, s.sitemap_id", params = list(run_id))
  if (!is.null(outlets)) {
    unknown <- setdiff(outlets, sm$domain)
    if (length(unknown)) stop("Not crawled (and finished) in run ", run_id, ": ", paste(unknown, collapse = ", "))
    sm <- sm[sm$domain %in% outlets, ]
  }
  if (!is.null(sitemaps)) sm <- sm[sm$url %in% sitemaps, ]
  sm <- sm[sm$sitemap_id %in% open$sitemap_id, , drop = FALSE]
  sm$excluded <- rep(NA_character_, nrow(sm))
  list(run = run, sm = sm, open = open[open$sitemap_id %in% sm$sitemap_id, , drop = FALSE])
}

#' The starting state of a Wayback pass's crawl: the main crawl's tree, the open lookups to do
#'
#' @param row a row of links_wayback_pass_plan()$sm
#' @param open_urls the files of this sitemap whose Wayback lookup is open
links_wayback_pass_state <- function(con, row, open_urls) {
  nd <- DBI::dbGetQuery(con, "
    SELECT node_id, parent_node_id, url, root_tag, processing_status, excluded_by, range_check, url_date_from, url_date_to,
           lastmod_min, lastmod_max, in_range_min, in_range_max, link_count, sort_place, pagination_group, pagination_index,
           pagination_group_status, source, wayback_timestamp, first_seen_at, processed_at
    FROM links.sitemap_nodes WHERE crawl_id = $1 ORDER BY node_id", params = list(row$from_crawl))
  if (!nrow(nd)) stop(sprintf("Crawl %s has no sitemap files.", row$from_crawl))
  # parents before children (links_tree_refresh relies on it): order by depth, then as found
  par <- match(nd$parent_node_id, nd$node_id)
  depth <- integer(nrow(nd)); cur <- par
  for (i in seq_len(100L)) {
    has <- !is.na(cur)
    if (!any(has)) break
    depth[has] <- depth[has] + 1L
    cur[has] <- par[cur[has]]
  }
  nd <- nd[order(depth, nd$node_id), , drop = FALSE]
  k <- seq_len(nrow(nd))
  parent_key <- match(nd$parent_node_id, nd$node_id)
  parent_key[is.na(parent_key) & nd$url == row$url] <- 0L            # the top-level sitemap, as links_crawl_state sets it
  open_status <- c("in_progress", "subsitemap_sorted", "all_processed_some_errors")

  st <- links_crawl_state(row, pass = "wayback", source = "live")
  st$nodes <- data.table::data.table(
    node_key = k, parent_key = as.integer(parent_key), url = nd$url, root_tag = nd$root_tag,
    processed = !nd$processing_status %in% open_status, processing_status = nd$processing_status,
    excluded_by = nd$excluded_by, range_check = nd$range_check,
    url_date_from = as.Date(nd$url_date_from), url_date_to = as.Date(nd$url_date_to),
    lastmod_min = as.Date(nd$lastmod_min), lastmod_max = as.Date(nd$lastmod_max),
    in_range_min = as.Date(nd$in_range_min), in_range_max = as.Date(nd$in_range_max),
    link_count = as.integer(nd$link_count), sort_place = as.integer(nd$sort_place),
    pagination_group = nd$pagination_group, pagination_index = as.integer(nd$pagination_index),
    pagination_group_status = nd$pagination_group_status, source = nd$source, wayback_timestamp = nd$wayback_timestamp,
    retry_flag = FALSE, last_request_seq = NA_integer_, xml_sha256 = NA_character_,
    first_seen_at = as.POSIXct(nd$first_seen_at), processed_at = as.POSIXct(nd$processed_at),
    dirty = FALSE, node_id = NA_real_)
  st$idx <- new.env(parent = emptyenv())
  for (i in k) assign(nd$url[i], i, envir = st$idx)
  # the files to look up, and their parents, belong to the new crawl (requests and sightings point to them)
  todo <- intersect(open_urls, st$nodes$url)
  mark <- match(todo, st$nodes$url)
  up <- st$nodes$parent_key[mark]
  repeat {
    up <- unique(up[!is.na(up) & up > 0L & !up %in% mark])
    if (!length(up)) break
    mark <- c(mark, up)
    up <- st$nodes$parent_key[up]
  }
  data.table::set(st$nodes, mark, "dirty", TRUE)
  st$wb_todo <- todo
  st
}
