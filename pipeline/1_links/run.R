# ==============================================================================
# pipeline/1_links/run.R: one links run, start to finish (LINKS-1, LINKS-2)
# ==============================================================================
#
# Purpose:   The old Phase 2 (02_urlset_scraper.Rmd + 03 post-processing) as one
#            run, in the order of CLAUDE.md section 5.3:
#            1. recover leftover buffers, sync config, run record (CORE-1/2);
#            2. hard VPN gate before any request (CORE-4);
#            3. top-level sitemaps of the chosen outlets; input exclusions by
#               string and URL date, recorded (L-09, Step 10);
#            4. master loop: round-robin, one pass per unfinished sitemap per
#               round, until every crawl is final (L-19, L-27); a pass that
#               fails is recorded and the loop goes on (crash isolation);
#            5. Wayback backfill and re-check, then a second crawl (L-29...L-31): only
#               when asked (wayback = TRUE, --with-wayback, or links.wayback.in_sitemap_runs);
#               since WB-2 (Zorbey 2026-12-12) a sitemap run reads only the live
#               sitemaps, and the Wayback check is its own run (wayback_pass.R);
#            6. every pass committed to the database (persist.R); final count check;
#            7. completeness check of every newspaper (completeness.R, LINKS-8): only
#               complete newspapers count as collected; a retry pass re-judges its main run.
#            A lost connection stops the run (links_network_guard, pass.R), and the
#            Wayback steps are given up after repeated failures (wayback.R). A VPN
#            reconnect to another IP of the same provider is followed (CORE-7).
#            Live progress per outlet (sitemap files, clean links, done) goes to
#            ops.runs.progress with the heartbeat and at every phase (progress.R, APP-8).
#            The retry pass (old 03, L-33) is a separate run after a VPN change:
#            --retry-of <run>: the URLs that got a block-type response (in the run
#            and in its Wayback passes), with the retry user agents; an unchanged
#            IP is only a warning (Q-16, kept).
#            The Wayback pass (LINKS-18, wayback_pass.R) is a separate run too:
#            --wayback-of <run>: the Wayback lookups a finished run left open, then
#            a crawl of what they add; --all-files also reads the archived versions
#            of the urlsets inside the window (recovery, LINKS-19). Its window is
#            the run's; the run's completeness check counts it.
#            Two guards where the old code would have looped forever: a crawl
#            whose pass sends no request but is not finished, and a crawl whose
#            pass fails three times in a row, end as total_error with a reason.
# Inputs:    a writer connection and the run options.
# Outputs:   list(run_id, status, summary) or, for a dry run, the plan.
# Side effects: HTTP requests (not in a dry run), database writes, files in data/raw/.
# ==============================================================================

#' The top-level sitemaps a run crawls
#' @param sitemaps optional top-level sitemap URLs to restrict the run to
links_sitemaps <- function(con, outlets = NULL, sitemaps = NULL) {
  sm <- DBI::dbGetQuery(con, "
    SELECT s.sitemap_id, s.url, o.outlet_id, o.domain, s.legacy_layer_1_url_id, s.pagination
    FROM config.sitemaps s JOIN config.outlets o USING (outlet_id)
    WHERE s.status = 'active' AND o.status = 'active' AND o.scrape_links
    ORDER BY s.legacy_layer_1_url_id NULLS LAST, s.sitemap_id")
  if (!is.null(outlets)) {
    unknown <- setdiff(outlets, sm$domain)
    if (length(unknown)) stop("No active sitemap, or links not collected, for: ", paste(unknown, collapse = ", "))
    sm <- sm[sm$domain %in% outlets, ]
  }
  if (!is.null(sitemaps)) {
    unknown <- setdiff(sitemaps, sm$url)
    if (length(unknown)) stop("Not an active top-level sitemap of the chosen outlets: ", paste(unknown, collapse = ", "))
    sm <- sm[sm$url %in% sitemaps, ]
  }
  sm
}

#' Input exclusions of top-level sitemaps (old Step 10, L-09)
#' @return the sitemaps with column `excluded` (NA, "input_string", "input_url_date")
links_input_exclusions <- function(sm, pattern, window_from, window_to, pats = links_url_date_patterns()) {
  sm$excluded <- NA_character_
  sm$excluded[stringr::str_detect(sm$url, pattern)] <- "input_string"
  domain <- if ("domain" %in% names(sm)) sm$domain else rep(NA_character_, nrow(sm))
  for (i in which(is.na(sm$excluded))) {
    chk <- links_date_check_url_outlet(sm$url[i], domain[i], window_from, window_to, pats)   # outlet rules first (LINKS-15)
    if (chk$reason == "out_of_range") sm$excluded[i] <- "input_url_date"
  }
  sm
}

#' Round-robin over the unfinished crawls until all are final (old step_9_master_loop_func)
#' @return NA, or the identity-check result that stopped the run
links_master_loop <- function(states, ctx) {
  repeat {
    pend <- Filter(function(st) st$crawl$status == "in_progress", states)
    if (!length(pend)) return(NA_character_)
    for (st in pend) {
      n <- tryCatch(links_crawl_pass(st, ctx), error = function(e) e)
      if (inherits(n, "links_stop")) stop(n)                          # lost connection: the whole run stops (LINKS-8)
      if (inherits(n, "error")) {
        st$fails <- (st$fails %||% 0L) + 1L
        links_event(st, "pass_failed", sprintf("pass over %s failed: %s", st$crawl$url, conditionMessage(n)), "warning")
        if (st$fails >= 3L) links_end_crawl(st, "crawl_failed", "three passes in a row failed")
        n <- 0L
      } else {
        st$fails <- 0L
        if (n == 0L && st$crawl$status == "in_progress") {
          open <- st$nodes$url[st$nodes$processing_status %in% c("in_progress", "subsitemap_sorted")]
          links_end_crawl(st, "crawl_stuck", sprintf("nothing left to fetch, but %d nodes are unfinished", length(open)),
                          list(examples = utils::head(open, 5)))
        }
      }
      links_persist(ctx$con, ctx, st)
      links_beat(ctx)                                                   # at most every links.progress_every_seconds
      ctx$since_check <- ctx$since_check + n
      if (ctx$since_check >= ctx$recheck_every) {
        ctx$since_check <- 0L
        v <- ctx$vpn_recheck(ctx$identity_ip)
        if (!isTRUE(v$ok)) return(v$result)
        links_identity_follow(ctx, v)                                   # a VPN reconnect of the same provider (CORE-7)
      }
    }
    buffer_upload(ctx$buf, ctx$con)
    links_progress_write(ctx)                                          # heartbeat + per-outlet progress (APP-8)
  }
}

#' The reason a run stopped, from the condition that stopped it
links_stop_reason <- function(e) {
  if (inherits(e, "links_stop")) conditionMessage(e) else paste("error:", conditionMessage(e))
}

#' End a crawl that the old code would have retried forever
links_end_crawl <- function(st, kind, why, details = list()) {
  st$crawl$status <- "total_error"
  st$crawl$finished_at <- Sys.time()
  st$crawl_dirty <- TRUE
  links_event(st, kind, sprintf("%s ended as total_error: %s", st$crawl$url, why), "warning", details)
}

#' Run (or plan, with dry_run = TRUE) one links run
#'
#' @param sitemaps optional top-level sitemap URLs (default: every active one of the outlets)
#' @param window_from,window_to the window (a Wayback pass takes its run's window; given, they must match it)
#' @param retry_of run id of a links run whose block-type failures are retried (old 03 retry pass)
#' @param wayback TRUE does the Wayback steps inside this run (the thesis way); NULL = the setting
#'   links.wayback.in_sitemap_runs (false since WB-2: the Wayback check is its own run). A Wayback
#'   pass always does them.
#' @param wayback_of run id of a finished links run whose open Wayback lookups this pass does (LINKS-18)
#' @param all_files with wayback_of: also the archived versions of the urlsets inside the window (recovery, LINKS-19)
#' @param settings config/settings.yaml as read (tests replace the Wayback address)
links_run <- function(con, window_from = NULL, window_to = NULL, outlets = NULL, sitemaps = NULL, retry_of = NULL, wayback = NULL,
                      wayback_of = NULL, all_files = FALSE,
                      dry_run = FALSE, started_by = "terminal", lookup = vpn_lookup, spool_dir = NULL, raw_root_dir = NULL,
                      label = NULL, settings = config_read_settings()) {
  s <- settings
  if (!is.null(retry_of) && !is.null(wayback_of)) stop("A run is either a retry pass (retry_of) or a Wayback pass (wayback_of).")
  if (isTRUE(all_files) && is.null(wayback_of)) stop("all_files (--all-files) belongs to a Wayback pass (wayback_of).")
  if (!is.null(wayback_of) && isFALSE(wayback)) stop("A Wayback pass cannot skip the Wayback steps.")
  if (is.null(wayback)) wayback <- !is.null(wayback_of) || isTRUE(s$links$wayback$in_sitemap_runs)   # WB-2: default without
  pass <- if (!is.null(wayback_of)) "wayback" else if (is.null(retry_of)) "main" else "retry"
  if (pass == "wayback") {                                           # its window is the run's (wayback_pass.R)
    w <- DBI::dbGetQuery(con, "SELECT window_from, window_to FROM ops.runs WHERE run_id = $1", params = list(wayback_of))
    if (!nrow(w)) stop(sprintf("Run %s does not exist.", wayback_of))
    w <- as.Date(c(w$window_from, w$window_to))
    if ((!is.null(window_from) && !identical(as.Date(window_from), w[1])) ||
        (!is.null(window_to) && !identical(as.Date(window_to), w[2]))) {
      stop(sprintf("A Wayback pass has the window of its run %s: %s to %s.", wayback_of, w[1], w[2]))
    }
    window_from <- w[1]; window_to <- w[2]
  }
  window_from <- as.Date(window_from %||% NA); window_to <- as.Date(window_to %||% NA)
  if (is.na(window_from) || is.na(window_to) || window_from > window_to) stop("Invalid window.")
  spool_dir <- spool_dir %||% here::here(s$buffer$spool_dir)
  raw_root_dir <- raw_root_dir %||% raw_root(s)
  filters <- config_read_yaml(here::here("config", "rules", "sitemap_filters.yaml"))$excluded_strings
  pattern <- paste(unlist(filters), collapse = "|")
  excl_rules <- exclusion_load_rules()                               # only to count clean links (progress.R)
  pats <- links_url_date_patterns()
  pats$outlet_rules <- links_url_date_rules()                        # outlet-specific URL dates first (LINKS-15, url_dates.R)
  if (!dry_run) buffer_recover(con, spool_dir, s$buffer$keep_days)
  config_sync(con)

  plan <- NULL
  if (pass == "main") {
    sm <- links_input_exclusions(links_sitemaps(con, outlets, sitemaps), pattern, window_from, window_to, pats)
    seeds <- NULL
  } else if (pass == "retry") {                                      # the run's and its Wayback passes' blocked files
    sm <- DBI::dbGetQuery(con, "
      SELECT * FROM (
        SELECT DISTINCT ON (c.sitemap_id) c.sitemap_id, s.url, o.outlet_id, o.domain, s.legacy_layer_1_url_id, s.pagination
        FROM links.sitemap_crawls c JOIN config.sitemaps s USING (sitemap_id) JOIN config.outlets o USING (outlet_id)
        JOIN ops.runs r ON r.run_id = c.run_id
        WHERE (c.run_id = $1 OR (r.parent_run_id = $1 AND r.parameters->>'pass' = 'wayback'))
          AND c.status = 'partially_processed_and_moved_to_retry'
        ORDER BY c.sitemap_id) x
      ORDER BY x.legacy_layer_1_url_id NULLS LAST, x.sitemap_id", params = list(retry_of))
    if (!is.null(outlets)) sm <- sm[sm$domain %in% outlets, ]
    if (!is.null(sitemaps)) sm <- sm[sm$url %in% sitemaps, ]
    sm$excluded <- rep(NA_character_, nrow(sm))
    seeds <- DBI::dbGetQuery(con, "
      SELECT DISTINCT c.sitemap_id, q.url FROM ops.requests q
      JOIN links.sitemap_nodes n ON n.node_id = q.node_id JOIN links.sitemap_crawls c ON c.crawl_id = n.crawl_id
      JOIN ops.runs r ON r.run_id = q.run_id
      WHERE (q.run_id = $1 OR (r.parent_run_id = $1 AND r.parameters->>'pass' = 'wayback'))
        AND q.stage = 'links' AND q.route = 'retry'", params = list(retry_of))
  } else {
    plan <- links_wayback_pass_plan(con, wayback_of, outlets, sitemaps, all_files)
    sm <- plan$sm
    seeds <- NULL
  }
  if (dry_run) {
    return(list(sitemaps = nrow(sm), crawled = sum(is.na(sm$excluded)), excluded = sm[!is.na(sm$excluded), c("domain", "url", "excluded")],
                per_outlet = as.data.frame(table(domain = sm$domain[is.na(sm$excluded)])), pass = pass,
                lookups = if (pass == "wayback") nrow(plan$open) else NULL))
  }
  if (!nrow(sm)) stop(if (pass == "wayback") sprintf("Run %s has no open Wayback lookups for these outlets.", wayback_of) else "Nothing to crawl.")
  if (pass == "wayback" || (wayback && pass == "main")) {           # one archive.org job at a time (WB-3)
    busy <- wayback_busy(con)
    if (nrow(busy)) stop(sprintf("Run %s (%s) reads from the Wayback Machine now: one archive.org job at a time.",
                                 busy$run_id[1], busy$label[1]))
  }

  parent <- if (pass == "main") NULL else (retry_of %||% wayback_of)
  suffix <- switch(pass, main = "", retry = " (retry)", wayback = if (isTRUE(all_files)) " (Wayback recovery)" else " (Wayback pass)")
  r <- run_start(con, "links", label = label %||% sprintf("Links %s to %s%s", window_from, window_to, suffix),
                 parameters = c(list(pass = pass, retry_of = retry_of, wayback_of = wayback_of, wayback = wayback, sitemaps = nrow(sm)),
                                if (pass == "wayback") list(all_files = isTRUE(all_files), lookups = nrow(plan$open))),
                 window_from = window_from, window_to = window_to, outlets = sort(unique(sm$domain)), started_by = started_by,
                 parent_run_id = parent)
  run_id <- r$run_id
  buf <- buffer_open(run_id, spool_dir)
  run_power_warning(buf)                                           # on battery: the Mac may sleep (CORE-7)
  on.exit(buffer_close(buf), add = TRUE)
  ctx <- new.env(parent = emptyenv())
  ctx$con <- con; ctx$buf <- buf; ctx$run_id <- run_id; ctx$settings <- s; ctx$raw_root <- raw_root_dir
  ctx$window_from <- window_from; ctx$window_to <- window_to
  ctx$wayback_from <- window_from; ctx$wayback_to <- window_to + s$links$wayback$window_end_extra_days
  ctx$excluded_pattern <- pattern; ctx$date_patterns <- pats
  ctx$wayback_of <- wayback_of                                       # named in the advice when archive.org keeps refusing
  ctx$seq <- new.env(parent = emptyenv()); ctx$seq$n <- 0L
  ctx$persisted <- new.env(parent = emptyenv()); ctx$persisted$requests <- 0L
  ctx$since_check <- 0L; ctx$recheck_every <- s$identity$recheck_every_requests %||% 500L
  ctx$beat <- run_beat(con, run_id, s$links$progress_every_seconds %||% 60)
  links_progress_init(ctx, sm, wayback = wayback && pass != "retry", rules = excl_rules)
  states <- list()

  finish <- function(status, error = NULL, summary = NULL) {
    for (st in states) {                                              # last writes; a few tries if the database is down
      for (k in 1:3) { if (isTRUE(links_persist(con, ctx, st))) break; Sys.sleep(5) }
    }
    links_progress_write(ctx, "finished")                             # the final per-outlet progress stays with the run
    rec <- tryCatch(buffer_reconcile(buf, con, compare = c("ops.blocks", "ops.run_events", "ops.identity_checks")),
                    error = function(e) list(ok = FALSE, error = conditionMessage(e)))
    db_req <- tryCatch(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1", params = list(run_id))$n,
                       error = function(e) NA)
    if (!isTRUE(rec$ok) || !identical(as.numeric(db_req), as.numeric(ctx$seq$n))) {
      why <- if (!is.null(rec$error)) rec$error else sprintf("requests sent %d, stored %s; buffer check %s", ctx$seq$n, db_req, isTRUE(rec$ok))
      error <- paste(c(error, why), collapse = "; "); status <- "failed"
    }
    crawl_status <- table(vapply(states, function(st) st$crawl$status, ""))
    if (length(states)) {                                             # completeness of every newspaper (LINKS-8)
      judged <- if (pass == "main") run_id else parent                # a retry or Wayback pass re-judges its main run
      chk <- tryCatch(links_completeness_check(con, judged, s, checked_by = run_id),
                      error = function(e) structure(list(), error = conditionMessage(e)))
      if (!is.null(attr(chk, "error"))) {
        buffer_write(buf, "run_events", data.frame(at = buffer_time(Sys.time()), level = "error", kind = "completeness_check_failed",
          message = paste("the completeness check failed, so no newspaper of this run counts as collected:", attr(chk, "error"))))
        summary <- c(summary, list(completeness = list(error = attr(chk, "error"))))
      } else {
        summary <- c(summary, list(completeness = c(list(run_id = judged), as.list(table(chk$verdict)))))
      }
    }
    counts <- tryCatch(DBI::dbGetQuery(con, "
      SELECT (SELECT count(*) FROM links.link_sightings WHERE run_id = $1) AS sightings,
             (SELECT count(*) FROM links.links WHERE first_seen_run_id = $1) AS new_links,
             (SELECT count(DISTINCT link_id) FROM links.link_sightings WHERE run_id = $1) AS links_seen", params = list(run_id)),
      error = function(e) NULL)
    summary <- c(summary, list(requests = ctx$seq$n, crawls = as.list(crawl_status), links = as.list(counts)))
    run_finish(con, run_id, status, counts = list(buffer = rec$buffer[c("ops.blocks", "ops.run_events", "ops.identity_checks")],
                                                  summary = summary), error_message = error)
    list(run_id = run_id, status = status, summary = summary)
  }

  disk <- run_disk_check(c(raw_root_dir, spool_dir), s$raw_files$min_free_disk_gb)   # CORE-7, CLAUDE.md 5.3 step 1
  if (!disk$ok) return(finish("failed", run_disk_text(disk)))
  gate <- vpn_check(buf, s, con = con, outlet_ids = unique(sm$outlet_id), lookup = lookup)
  if (!gate$ok) return(finish("failed", sprintf("VPN gate refused (%s): no request was sent", gate$result)))
  buffer_upload(buf, con)                                            # the identity row must exist before requests are written
  ctx$identity_ip <- gate$ip; ctx$identity_org <- gate$org
  ctx$vpn_recheck <- function(expected) vpn_check(buf, s, expected_ip = expected, expected_org = ctx$identity_org, lookup = lookup)
  ctx$user_agents <- DBI::dbGetQuery(con, "SELECT user_agent_id, pool_index, user_agent FROM config.user_agents
                                          WHERE pool = $1 AND active ORDER BY pool_index",
                                     params = list(if (pass == "retry") "links_retry" else "links"))
  if (pass == "retry") {
    prev <- DBI::dbGetQuery(con, "SELECT DISTINCT host(ip_address) AS ip FROM ops.identity_checks WHERE run_id = $1 AND result IN ('ok', 'ok_changed', 'warn_recent_blocks')",
                            params = list(retry_of))$ip
    if (gate$ip %in% prev) {
      buffer_write(buf, "run_events", data.frame(at = buffer_time(Sys.time()), level = "warning", kind = "vpn_not_changed",
        message = "the retry pass runs from the same IP as the main run: change the VPN server first (old warning, Q-16)"))
    }
  }

  for (i in seq_len(nrow(sm))) {
    row <- sm[i, ]
    if (pass == "retry") {
      u <- seeds$url[seeds$sitemap_id == row$sitemap_id]
      if (!length(u)) next
      st <- links_crawl_state(row, pass = "retry", source = "retry", seeds = u)
    } else if (pass == "wayback") {
      st <- links_wayback_pass_state(con, row, plan$open$url[plan$open$sitemap_id == row$sitemap_id])
      st$wb_all <- isTRUE(all_files)
    } else {
      st <- links_crawl_state(row)
      if (!is.na(row$excluded)) {
        links_node_update(st, row$url, processed = TRUE, in_range = NA_character_,
                          processing_status = if (row$excluded == "input_string") "excluded_by_string" else "excluded_by_date",
                          set = list(excluded_by = row$excluded))
        st$crawl$status <- "excluded_at_input"; st$crawl$finished_at <- Sys.time()
      }
    }
    ok <- links_persist(con, ctx, st)                                # inserting the crawl claims the sitemap
    if (!isTRUE(ok) && grepl("sitemap_crawls_one_in_progress", attr(ok, "error"))) {
      buffer_write(buf, "run_events", data.frame(at = buffer_time(Sys.time()), level = "warning", kind = "sitemap_busy",
                                                 outlet_id = row$outlet_id, message = paste(row$url, "is being crawled by another run: skipped")))
      next
    }
    states[[length(states) + 1L]] <- st
  }
  ctx$states <- states
  if (pass == "wayback") for (st in states) links_crawl_status(st)  # the main crawl's tree is final: nothing to crawl yet
  links_progress_write(ctx, "crawl")

  stop_reason <- if (pass == "wayback") NA_character_ else tryCatch(links_master_loop(states, ctx), error = links_stop_reason)
  if (is.na(stop_reason) && wayback && pass != "retry") {
    stop_reason <- tryCatch({
      links_progress_write(ctx, "wayback_backfill")
      bf <- links_wayback_backfill(states, ctx)
      for (st in states) links_persist(con, ctx, st)
      links_progress_write(ctx, "wayback_recheck")
      rc <- links_wayback_recheck(states, ctx)
      for (st in states) links_persist(con, ctx, st)
      links_progress_write(ctx, "second_crawl")
      links_master_loop(states, ctx)                                 # second crawl (L-31)
    }, error = links_stop_reason)
  }
  if (!is.na(stop_reason)) {
    for (st in states) if (st$crawl$status == "in_progress") links_end_crawl(st, "run_stopped", stop_reason)
    return(finish("failed", sprintf("links run stopped: %s", stop_reason)))
  }
  finish("done")
}
