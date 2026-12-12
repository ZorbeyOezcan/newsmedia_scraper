# ==============================================================================
# pipeline/1_links/persist.R: write a crawl's progress to the database
# ==============================================================================
#
# Purpose:   After every pass (and after the Wayback steps) everything new of
#            one crawl goes to the database in ONE transaction:
#            crawl row -> changed nodes (+ parents) -> requests -> stored files
#            -> node pointers (last request, XML file) -> links (upsert) ->
#            sightings. Keys make it idempotent: crawl (run, sitemap, pass),
#            node (crawl, url), request (run, local_seq), file (sha256), link
#            (url), sighting (link, node). If the database is unreachable or the
#            transaction fails, nothing is lost: the writes stay pending in the
#            state and go with the next persist. A crash loses at most the
#            current pass of one sitemap (the crawl tree is mutable, so it is
#            kept in memory and committed per pass instead of row by row).
#            Run events go through the run buffer (core/buffer.R).
# Inputs:    a writer connection, the run context, a crawl state.
# Outputs:   TRUE if written, FALSE (attribute error) if postponed.
# Side effects: database writes.
# ==============================================================================

#' Write a data.frame to a typed temporary table
links_temp <- function(con, name, df, types) {
  for (c in names(types)) {
    if (!c %in% names(df)) df[[c]] <- NA
    df[[c]] <- switch(types[[c]], boolean = as.logical(df[[c]]), date = as.character(df[[c]]),
                      timestamptz = buffer_time(df[[c]]),
                      text = as.character(df[[c]]), jsonb = as.character(df[[c]]), as.numeric(df[[c]]))
  }
  DBI::dbWriteTable(con, name, df[, names(types), drop = FALSE], temporary = TRUE, overwrite = TRUE, field.types = unlist(types))
}

#' Persist one crawl state (see header)
links_persist <- function(con, ctx, st) {
  if (length(st$pending$events) > 0) {
    ev <- do.call(rbind, st$pending$events)
    ev$at <- buffer_time(ev$at)
    buffer_write(ctx$buf, "run_events", ev)
    st$pending$events <- list()
  }
  if (is.null(con)) return(structure(FALSE, error = "no database connection"))
  dirty <- as.data.frame(st$nodes[st$nodes$dirty, ])
  if (!st$crawl_dirty && !nrow(dirty) && !length(st$pending$requests) && !length(st$pending$links) && !length(st$pending$raw)) {
    return(TRUE)
  }
  ua_db <- function(i) if (is.na(i) || i == 0L) NA_real_ else ctx$user_agents$user_agent_id[match(i, ctx$user_agents$pool_index)]
  res <- tryCatch(DBI::dbWithTransaction(con, {
    c <- st$crawl
    if (is.na(c$crawl_id)) {
      crawl_id <- DBI::dbGetQuery(con, "
        INSERT INTO links.sitemap_crawls (run_id, sitemap_id, pass, status, processing_flag, request_count, urlsets_kept, iterations,
                                          current_user_agent_id, started_at, last_checked_at, finished_at)
        VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10::timestamptz, $11::timestamptz, $12::timestamptz) RETURNING crawl_id",
        params = list(ctx$run_id, c$sitemap_id, c$pass, c$status, c$processing_flag, c$request_count, c$urlsets_kept, c$iterations,
                      ua_db(c$ua_index), buffer_time(c$started_at),
                      buffer_time(c$last_checked_at),
                      buffer_time(c$finished_at)))$crawl_id
    } else {
      crawl_id <- c$crawl_id
      DBI::dbExecute(con, "
        UPDATE links.sitemap_crawls SET status = $2, processing_flag = $3, request_count = $4, urlsets_kept = $5, iterations = $6,
               current_user_agent_id = $7, last_checked_at = $8::timestamptz, finished_at = $9::timestamptz
        WHERE crawl_id = $1",
        params = list(crawl_id, c$status, c$processing_flag, c$request_count, c$urlsets_kept, c$iterations, ua_db(c$ua_index),
                      buffer_time(c$last_checked_at),
                      buffer_time(c$finished_at)))
    }
    out <- list(crawl_id = crawl_id, node_ids = NULL)
    if (nrow(dirty)) {
      dirty$parent_url <- st$nodes$url[match(dirty$parent_key, st$nodes$node_key)]
      links_temp(con, "ln_nodes", dirty, list(
        url = "text", parent_url = "text", root_tag = "text", processing_status = "text", excluded_by = "text", range_check = "text",
        url_date_from = "date", url_date_to = "date", lastmod_min = "date", lastmod_max = "date", in_range_min = "date",
        in_range_max = "date", link_count = "integer", sort_place = "integer", pagination_group = "text", pagination_index = "integer",
        pagination_group_status = "text", source = "text", wayback_timestamp = "text", retry_flag = "boolean",
        first_seen_at = "timestamptz", processed_at = "timestamptz"))
      ids <- DBI::dbGetQuery(con, "
        INSERT INTO links.sitemap_nodes AS n (crawl_id, url, root_tag, processing_status, excluded_by, range_check, url_date_from,
               url_date_to, lastmod_min, lastmod_max, in_range_min, in_range_max, link_count, sort_place, pagination_group,
               pagination_index, pagination_group_status, source, wayback_timestamp, error_category, retry_flag, first_seen_at, processed_at)
        SELECT $1, url, root_tag, processing_status, excluded_by, range_check, url_date_from::date, url_date_to::date,
               lastmod_min::date, lastmod_max::date, in_range_min::date, in_range_max::date, link_count, sort_place, pagination_group,
               pagination_index, pagination_group_status, source, wayback_timestamp,
               CASE processing_status WHEN 'response_error' THEN 'response_error' WHEN 'xml_error' THEN 'xml_parse_error'
                    WHEN 'unsupported_root_tag' THEN 'unsupported_root_tag' END,
               coalesce(retry_flag, false), first_seen_at::timestamptz, processed_at::timestamptz
        FROM ln_nodes
        ON CONFLICT (crawl_id, url) DO UPDATE SET
          root_tag = EXCLUDED.root_tag, processing_status = EXCLUDED.processing_status, excluded_by = EXCLUDED.excluded_by,
          range_check = EXCLUDED.range_check, url_date_from = EXCLUDED.url_date_from, url_date_to = EXCLUDED.url_date_to,
          lastmod_min = EXCLUDED.lastmod_min, lastmod_max = EXCLUDED.lastmod_max, in_range_min = EXCLUDED.in_range_min,
          in_range_max = EXCLUDED.in_range_max, link_count = EXCLUDED.link_count, sort_place = EXCLUDED.sort_place,
          pagination_group = EXCLUDED.pagination_group, pagination_index = EXCLUDED.pagination_index,
          pagination_group_status = EXCLUDED.pagination_group_status, source = EXCLUDED.source,
          wayback_timestamp = EXCLUDED.wayback_timestamp, error_category = EXCLUDED.error_category,
          retry_flag = EXCLUDED.retry_flag, processed_at = EXCLUDED.processed_at
        RETURNING node_id, url", params = list(crawl_id))
      DBI::dbExecute(con, "
        UPDATE links.sitemap_nodes c SET parent_node_id = p.node_id
        FROM ln_nodes t JOIN links.sitemap_nodes p ON p.crawl_id = $1 AND p.url = t.parent_url
        WHERE c.crawl_id = $1 AND c.url = t.url AND c.parent_node_id IS DISTINCT FROM p.node_id", params = list(crawl_id))
      out$node_ids <- ids
    }
    if (length(st$pending$requests)) {
      rq <- do.call(rbind, st$pending$requests)
      links_temp(con, "ln_req", rq, list(
        local_seq = "integer", node_url = "text", url = "text", user_agent_id = "bigint", ip_address = "text", requested_at = "timestamptz",
        status_code = "integer", outcome = "text", route = "text", block_category = "text", action_taken = "text",
        error_message = "text", total_ms = "integer", response_bytes = "bigint", content_type = "text", server = "text",
        retry_after = "text", final_url = "text", response_headers = "jsonb", response_snippet = "text"))
      DBI::dbExecute(con, "
        INSERT INTO ops.requests (run_id, local_seq, stage, method, url, outlet_id, node_id, identity_id, user_agent_id,
                                  requested_at, status_code, outcome, route, block_category, action_taken, error_message,
                                  total_ms, response_bytes, content_type, server, retry_after, final_url, response_headers,
                                  response_snippet)
        SELECT $1, r.local_seq, 'links', 'GET', r.url, $2, n.node_id, i.identity_id, r.user_agent_id, r.requested_at::timestamptz,
               r.status_code, r.outcome, r.route, r.block_category, r.action_taken, r.error_message, r.total_ms, r.response_bytes,
               r.content_type, r.server, r.retry_after, r.final_url, r.response_headers::jsonb, r.response_snippet
        FROM ln_req r
        LEFT JOIN links.sitemap_nodes n ON n.crawl_id = $3 AND n.url = r.node_url
        LEFT JOIN ops.identities i ON i.ip_address = r.ip_address::inet       -- the address of each request (CORE-7)
        ON CONFLICT (run_id, local_seq) DO NOTHING", params = list(ctx$run_id, st$crawl$outlet_id, crawl_id))
    }
    if (length(st$pending$raw)) {
      rf <- do.call(rbind, st$pending$raw)
      links_temp(con, "ln_raw", rf, list(kind = "text", rel_path = "text", sha256 = "text", bytes = "bigint",
                                         stored_bytes = "bigint", request_seq = "integer"))
      DBI::dbExecute(con, "
        INSERT INTO ops.raw_files (kind, run_id, request_id, rel_path, sha256, bytes, stored_bytes)
        SELECT u.kind, $1, q.request_id, u.rel_path, u.sha256, u.bytes, u.stored_bytes FROM ln_raw u
        LEFT JOIN ops.requests q ON q.run_id = $1 AND q.local_seq = u.request_seq
        ON CONFLICT DO NOTHING", params = list(ctx$run_id))
    }
    if (nrow(dirty)) {
      ptr <- data.frame(url = dirty$url, last_request_seq = dirty$last_request_seq, xml_sha256 = dirty$xml_sha256)
      links_temp(con, "ln_ptr", ptr, list(url = "text", last_request_seq = "integer", xml_sha256 = "text"))
      DBI::dbExecute(con, "
        UPDATE links.sitemap_nodes n
        SET last_request_id = coalesce(q.request_id, n.last_request_id), xml_file_id = coalesce(f.file_id, n.xml_file_id)
        FROM ln_ptr p
        LEFT JOIN ops.requests q ON q.run_id = $2 AND q.local_seq = p.last_request_seq
        LEFT JOIN ops.raw_files f ON f.sha256 = p.xml_sha256
        WHERE n.crawl_id = $1 AND n.url = p.url AND (q.request_id IS NOT NULL OR f.file_id IS NOT NULL)",
        params = list(crawl_id, ctx$run_id))
    }
    if (length(st$pending$links)) {
      lk <- do.call(rbind, st$pending$links)
      links_temp(con, "ln_links", lk, list(node_url = "text", url = "text", url_as_found = "text", lastmod_raw = "text",
                                           lastmod_date = "date", publication_raw = "text", publication_date = "date",
                                           seen_at = "timestamptz"))
      DBI::dbExecute(con, "
        INSERT INTO links.links AS l (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at,
                                      publication_date, lastmod_first, lastmod_latest)
        SELECT url, $2, $1, min(seen_at::timestamptz), $1, max(seen_at::timestamptz), max(publication_date::date),
               min(lastmod_date::date), max(lastmod_date::date)
        FROM ln_links GROUP BY url
        ON CONFLICT (url) DO UPDATE SET
          last_seen_run_id = EXCLUDED.last_seen_run_id,
          last_seen_at = greatest(l.last_seen_at, EXCLUDED.last_seen_at),
          publication_date = coalesce(l.publication_date, EXCLUDED.publication_date),
          lastmod_first = least(l.lastmod_first, EXCLUDED.lastmod_first),
          lastmod_latest = greatest(l.lastmod_latest, EXCLUDED.lastmod_latest)", params = list(ctx$run_id, st$crawl$outlet_id))
      DBI::dbExecute(con, "
        INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, lastmod_raw, lastmod_date, publication_raw,
                                          publication_date, seen_at)
        SELECT l.link_id, $1, n.node_id, t.url_as_found, t.lastmod_raw, t.lastmod_date::date, t.publication_raw,
               t.publication_date::date, t.seen_at::timestamptz
        FROM ln_links t
        JOIN links.links l ON l.url = t.url
        JOIN links.sitemap_nodes n ON n.crawl_id = $2 AND n.url = t.node_url
        ON CONFLICT (link_id, node_id) DO NOTHING", params = list(ctx$run_id, crawl_id))
    }
    out
  }), error = function(e) e)
  if (inherits(res, "error")) {
    msg <- conditionMessage(res)
    links_event(st, "persist_postponed", paste("database write postponed:", msg), "warning")
    return(structure(FALSE, error = msg))
  }
  # committed: mark everything written
  ctx$persisted$requests <- ctx$persisted$requests + length(st$pending$requests)
  st$crawl$crawl_id <- res$crawl_id
  if (!is.null(res$node_ids)) {
    m <- match(st$nodes$url, res$node_ids$url)
    data.table::set(st$nodes, which(!is.na(m)), "node_id", res$node_ids$node_id[m[!is.na(m)]])
  }
  data.table::set(st$nodes, NULL, "dirty", FALSE)
  st$pending$requests <- list(); st$pending$raw <- list(); st$pending$links <- list()
  st$crawl_dirty <- FALSE
  TRUE
}
