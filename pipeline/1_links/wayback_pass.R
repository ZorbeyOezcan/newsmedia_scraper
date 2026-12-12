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
#            A Wayback run for a window (WB-3, Zorbey 2026-12-12: the Wayback check
#            is its own run, only with a reason): links_wayback_candidates (per
#            outlet the newest finished sitemap run covering the window, its open
#            lookups by kind, an estimate, whether the completeness rule requires
#            it), links_wayback_window (one pass per such run; jobs/run_links.R
#            --wayback --from --to --outlets); one archive.org job at a time and
#            the estimate are core/wayback.R (shared with the dashboard).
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

# ---- a Wayback run for a window and chosen outlets (WB-3) -------------------------
# Zorbey 2026-12-12 (WB-1): a sitemap run reads only the live sitemaps; the Wayback
# check is its own run, started per window and outlets when there is a reason.
# links_wayback_window() finds, per outlet, the newest finished sitemap run whose
# window covers the chosen one, and runs one Wayback pass per such run
# (links_run(wayback_of = ...)) for the outlets that still have open lookups.

#' Per outlet: the newest finished sitemap run whose window covers the chosen one, its open
#' Wayback lookups by kind, an estimate, and whether its completeness check requires them
#' (reason wayback_required, WB-7; or wayback_failed of checks made before it).
#' @param outlets domains (NULL: every active outlet that collects links)
#' @param all_files TRUE: also the urlsets inside the window (recovery, LINKS-19)
#' @return data.frame(domain, run_id, window_from, window_to, lookups, open, open_backfill,
#'   open_recheck, open_recovery, due, verdict, requests, hours), one row per outlet (run_id NA:
#'   no finished sitemap run covers the window), alphabetical
links_wayback_candidates <- function(con, window_from, window_to, outlets = NULL, all_files = FALSE,
                                     settings = config_read_settings()) {
  if (is.null(outlets)) {
    outlets <- DBI::dbGetQuery(con, "SELECT domain FROM config.outlets WHERE status = 'active' AND scrape_links")$domain
  }
  out <- DBI::dbGetQuery(con, "
    WITH o AS (SELECT outlet_id, domain FROM config.outlets WHERE domain = ANY ($3::text[])),
    base AS (                        -- per outlet the newest finished sitemap run covering the window
      SELECT DISTINCT ON (o.outlet_id) o.outlet_id, r.run_id, r.window_from, r.window_to
      FROM o
      JOIN config.sitemaps s       ON s.outlet_id = o.outlet_id
      JOIN links.sitemap_crawls c  ON c.sitemap_id = s.sitemap_id AND c.pass = 'main'
                                  AND c.status IN ('fully_processed', 'partially_processed_and_moved_to_retry')
      JOIN ops.runs r              ON r.run_id = c.run_id
      WHERE r.kind = 'links' AND r.status = 'done' AND coalesce(r.parameters->>'pass', 'main') = 'main'
        AND r.window_from <= $1::date AND r.window_to >= $2::date
      ORDER BY o.outlet_id, r.run_id DESC
    ),
    lk AS (                          -- the lookups of each base run, computed once per run
      SELECT b.run_id, w.outlet_id, w.done, w.kind
      FROM (SELECT DISTINCT run_id FROM base) b CROSS JOIN LATERAL links.wayback_lookups(b.run_id, $4::boolean) w
    ),
    chk AS (
      SELECT k.run_id, k.outlet_id, k.verdict,
             ('wayback_required' = ANY (k.reasons) OR 'wayback_failed' = ANY (k.reasons)) AS due
      FROM dashboard.links_completeness k WHERE k.run_id IN (SELECT run_id FROM base)
    )
    SELECT o.domain, b.run_id, b.window_from, b.window_to,
           count(l.outlet_id) AS lookups,
           count(l.outlet_id) FILTER (WHERE NOT l.done) AS open,
           count(l.outlet_id) FILTER (WHERE NOT l.done AND l.kind = 'backfill') AS open_backfill,
           count(l.outlet_id) FILTER (WHERE NOT l.done AND l.kind = 'recheck') AS open_recheck,
           count(l.outlet_id) FILTER (WHERE NOT l.done AND l.kind = 'recovery') AS open_recovery,
           coalesce(bool_or(k.due), false) AS due, max(k.verdict) AS verdict
    FROM o
    LEFT JOIN base b ON b.outlet_id = o.outlet_id
    LEFT JOIN lk l   ON l.run_id = b.run_id AND l.outlet_id = o.outlet_id
    LEFT JOIN chk k  ON k.run_id = b.run_id AND k.outlet_id = o.outlet_id
    GROUP BY o.domain, b.run_id, b.window_from, b.window_to",
    params = list(as.character(window_from), as.character(window_to), paste0("{", paste(outlets, collapse = ","), "}"),
                  isTRUE(all_files)))
  for (k in c("lookups", "open", "open_backfill", "open_recheck", "open_recovery")) out[[k]] <- as.numeric(out[[k]])
  out <- cbind(out, wayback_estimate(out$open, settings))
  out[order(tolower(out$domain), method = "radix"), , drop = FALSE]
}

#' A Wayback run for a window: one Wayback pass (links_run(wayback_of = ...)) per base run that
#' covers the window, for the chosen outlets with open lookups (links_wayback_candidates()).
#' Refused while another run reads from archive.org (wayback_busy(), core/wayback.R).
#' @param ... passed to links_run (started_by, lookup, spool_dir, raw_root_dir)
#' @return list(plan = links_wayback_candidates(), passes = list of links_run results, busy)
links_wayback_window <- function(con, window_from, window_to, outlets = NULL, all_files = FALSE, dry_run = FALSE,
                                 settings = config_read_settings(), ...) {
  plan <- links_wayback_candidates(con, window_from, window_to, outlets, all_files, settings)
  busy <- wayback_busy(con)
  todo <- plan[!is.na(plan$run_id) & plan$open > 0, , drop = FALSE]
  if (dry_run || !nrow(todo)) return(list(plan = plan, passes = list(), busy = busy))
  if (nrow(busy)) {
    stop(sprintf("Run %s (%s) reads from the Wayback Machine now: one archive.org job at a time.", busy$run_id[1], busy$label[1]))
  }
  ids <- sort(unique(todo$run_id), decreasing = TRUE)
  passes <- lapply(ids, function(id) {
    w <- todo[todo$run_id == id, , drop = FALSE]
    links_run(con, wayback_of = id, outlets = w$domain, all_files = all_files, settings = settings,
              label = sprintf("Wayback %s %s to %s", if (isTRUE(all_files)) "recovery" else "backfill",
                              w$window_from[1], w$window_to[1]), ...)
  })
  list(plan = plan, passes = passes, busy = busy)
}
