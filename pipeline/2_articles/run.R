# ==============================================================================
# pipeline/2_articles/run.R: one articles run, start to finish (ART-3, ART-4)
# ==============================================================================
#
# Purpose:   The whole run as CLAUDE.md section 5.3 describes it:
#            1. recover leftover buffers of crashed runs (CORE-2);
#            2. sync config, start the run record (CORE-1);
#            3. hard VPN gate before a single request (CORE-4);
#            4. eligible links of the window (links.eligible_links), the chunk
#               (chunk.R), claim them (CORE-3);
#            5. the request loop (scrape.R), every result into the buffer;
#            6. final upload, count check, claims released, run finished.
#            A failure anywhere still uploads what was done and records why.
# Inputs:    a writer connection and the run options.
# Outputs:   list(run_id, summary, counts) or, for a dry run, the chunk plan.
# Side effects: sends HTTP requests (not in a dry run); writes the database,
#            data/spool/ and data/raw/.
# ==============================================================================

#' Run (or plan, with dry_run = TRUE) one articles run
#'
#' @param window_from,window_to the date window (links.population)
#' @param outlets domains to include (NULL: every active outlet with scrape_articles)
#' @param size chunk size (NULL: settings default); not used by spread = "custom"
#' @param level aggressiveness 1-5 (NULL: settings default)
#' @param sleep NULL, seconds, or c(min, max)
#' @param include_parse_failures also take parse failures (the same as adding "parse_failure" to statuses)
#' @param spread how the size is split over the outlets: "proportional" (thesis), "equal", "custom"
#'   (NULL: settings default; "custom" when per_outlet is given); core/quotas.R
#' @param per_outlet spread = "custom": named numbers per domain, e.g. c(taz.de = 500, zeit.de = 200);
#'   without outlets, these domains are the run's outlets
#' @param link_order which open links of an outlet first: "random" (thesis), "oldest", "newest" (NULL: settings default)
#' @param statuses which open links: any of "pending", "retry", "parse_failure" (NULL: settings default)
#' @param lookup the identity lookup (replaceable in tests)
#' @param settings config/settings.yaml as read (tests shorten waits)
articles_run <- function(con, window_from, window_to, outlets = NULL, size = NULL, level = NULL, sleep = NULL,
                         include_parse_failures = FALSE, spread = NULL, per_outlet = NULL, link_order = NULL,
                         statuses = NULL, dry_run = FALSE, started_by = "terminal",
                         lookup = vpn_lookup, spool_dir = NULL, raw_root_dir = NULL, label = NULL,
                         settings = config_read_settings()) {
  s <- settings
  spool_dir <- spool_dir %||% here::here(s$buffer$spool_dir)
  raw_root_dir <- raw_root_dir %||% raw_root(s)
  level <- as.integer(level %||% s$articles$aggressiveness_default)
  shape <- articles_run_shape(s, size, spread, per_outlet, link_order, statuses, include_parse_failures)
  if (!dry_run) buffer_recover(con, spool_dir, s$buffer$keep_days)
  config_sync(con)

  out <- DBI::dbGetQuery(con, "
    SELECT outlet_id, domain, homepage_url, parser_choice, paperboy_file FROM config.outlets
    WHERE status = 'active' AND scrape_articles ORDER BY domain")
  if (shape$spread == "custom" && is.null(outlets)) outlets <- names(shape$per_outlet)
  if (!is.null(outlets)) {
    unknown <- setdiff(outlets, out$domain)
    if (length(unknown)) stop("Not active or not scraped: ", paste(unknown, collapse = ", "))
    out <- out[out$domain %in% outlets, ]
  }
  custom <- NULL
  if (shape$spread == "custom") {
    outside <- setdiff(names(shape$per_outlet), out$domain)
    if (length(outside)) stop("A number is given for domains that are not among the outlets: ", paste(outside, collapse = ", "))
    out <- out[out$domain %in% names(shape$per_outlet)[shape$per_outlet > 0], ]
    if (!nrow(out)) stop("The numbers per domain are all 0.")
    custom <- stats::setNames(shape$per_outlet[out$domain], as.character(out$outlet_id))
  }
  ids <- paste0("{", paste(out$outlet_id, collapse = ","), "}")
  backoff <- articles_backoff_settings(s)
  eligible <- DBI::dbGetQuery(con, "
    SELECT e.link_id, e.outlet_id, e.status, l.url,
           coalesce(l.publication_date, l.lastmod_first, l.lastmod_latest) AS link_date
    FROM links.eligible_links($1::date, $2::date, $3::bigint[], $4, $5, $6) e
    JOIN links.links l USING (link_id)",
    params = list(as.character(window_from), as.character(window_to), ids, "parse_failure" %in% shape$statuses,
                  backoff$after_attempts, backoff$wait_days))
  eligible <- eligible[eligible$status %in% shape$statuses, , drop = FALSE]
  if (dry_run) {
    waiting <- if ("retry" %in% shape$statuses) articles_count_backoff(con, window_from, window_to, ids, backoff) else 0L
    if (nrow(eligible) == 0) {
      return(list(plan = articles_chunk_plan(out, eligible, eligible), eligible = 0L, chunk = 0L,
                  waiting_backoff = waiting, shape = shape))
    }
  }
  chunk <- articles_build_chunk(eligible, shape$size, spread = shape$spread, custom = custom, link_order = shape$link_order)
  plan <- articles_chunk_plan(out, eligible, chunk)
  if (dry_run) {
    return(list(plan = plan, eligible = nrow(eligible), chunk = nrow(chunk), waiting_backoff = waiting, shape = shape))
  }

  taken <- plan[plan$take > 0, ]
  r <- run_start(con, "articles", label = label %||% sprintf("Articles %s to %s", window_from, window_to),
                 parameters = list(size = if (shape$spread == "custom") sum(shape$per_outlet) else shape$size,
                                   spread = shape$spread, link_order = shape$link_order, statuses = shape$statuses,
                                   per_outlet = if (shape$spread == "custom") as.list(shape$per_outlet) else NULL,
                                   quota = as.list(stats::setNames(taken$take, taken$domain)),
                                   aggressiveness = level, sleep = sleep,
                                   include_parse_failures = "parse_failure" %in% shape$statuses,
                                   eligible = nrow(eligible), retry_backoff = backoff),
                 window_from = window_from, window_to = window_to, outlets = sort(unique(out$domain[out$outlet_id %in% chunk$outlet_id])),
                 started_by = started_by)
  run_id <- r$run_id
  buf <- buffer_open(run_id, spool_dir)
  run_power_warning(buf)                                           # on battery: the Mac may sleep (CORE-7)
  on.exit(buffer_close(buf), add = TRUE)
  finish <- function(status, summary = NULL, error = NULL) {
    rec <- tryCatch(buffer_reconcile(buf, con), error = function(e) list(ok = FALSE, error = conditionMessage(e)))
    claim_release_run(con, run_id)
    counts <- list(buffer = rec$buffer[c("ops.requests", "ops.blocks", "ops.run_events", "ops.identity_checks")],
                   database = rec$database, summary = summary)
    if (!isTRUE(rec$ok)) {
      why <- if (!is.null(rec$error)) rec$error else "buffer and database counts differ after the final upload"
      error <- paste(c(error, why), collapse = "; ")
      status <- "failed"
    }
    run_finish(con, run_id, status, counts = counts, error_message = error)
    list(run_id = run_id, status = status, summary = summary, counts = counts)
  }

  chunk_outlets <- out[out$outlet_id %in% chunk$outlet_id, ]
  disk <- run_disk_check(c(raw_root_dir, spool_dir), s$raw_files$min_free_disk_gb)   # CORE-7, CLAUDE.md 5.3 step 1
  if (!disk$ok) return(finish("failed", error = run_disk_text(disk)))
  gate <- vpn_check(buf, s, con = con, outlet_ids = chunk_outlets$outlet_id, lookup = lookup)
  if (!gate$ok) return(finish("failed", error = sprintf("VPN gate refused (%s): no request was sent", gate$result)))

  claimed <- claim_links(con, run_id, chunk$link_id)
  chunk <- chunk[match(claimed$link_id, chunk$link_id), ]
  ua <- DBI::dbGetQuery(con, "SELECT user_agent_id, user_agent, browser, is_mobile FROM config.user_agents
                              WHERE pool = 'articles' AND active ORDER BY pool_index")
  ctx <- list(con = con, buf = buf, run_id = run_id, settings = s, level = level, sleep = sleep, raw_root = raw_root_dir,
              identity_ip = gate$ip, identity_org = gate$org, user_agents = ua, headers_cfg = config_read_headers(),
              parsers = articles_load_parsers(chunk_outlets), rules = articles_load_rules(),
              vpn_recheck = function(expected_ip, expected_org = NULL) {
                vpn_check(buf, s, expected_ip = expected_ip, expected_org = expected_org, lookup = lookup)
              },
              beat = run_beat(con, run_id, 60))
  summary <- tryCatch(articles_scrape(chunk, chunk_outlets, ctx), error = function(e) e)
  if (inherits(summary, "error")) return(finish("failed", error = conditionMessage(summary)))
  if (!is.na(summary$vpn_stop)) return(finish("failed", summary, sprintf("identity check refused during the run (%s)", summary$vpn_stop)))
  finish("done", summary)
}

#' The shape of a run (ART-11): spread, size, numbers per domain, order and which
#' open links, from the arguments or the settings defaults; stops on a bad value
#' @return list(spread, size, per_outlet, link_order, statuses)
articles_run_shape <- function(settings, size = NULL, spread = NULL, per_outlet = NULL, link_order = NULL,
                               statuses = NULL, include_parse_failures = FALSE) {
  ch <- settings$articles$chunk
  if (!is.null(per_outlet) && is.character(per_outlet)) per_outlet <- quota_parse(per_outlet)
  spread <- spread %||% (if (!is.null(per_outlet)) "custom" else ch$spread_default %||% "proportional")
  if (!spread %in% quota_spreads()) stop("Unknown spread: ", spread, " (", paste(quota_spreads(), collapse = ", "), ")")
  if (spread == "custom" && is.null(per_outlet)) stop("The custom spread needs a number per domain (--per-outlet a.de=500,b.de=200).")
  if (spread != "custom" && !is.null(per_outlet)) stop("Numbers per domain only work with the custom spread.")
  if (!is.null(per_outlet) && (is.null(names(per_outlet)) || anyNA(per_outlet) || any(per_outlet < 0))) {
    stop("The numbers per domain must be named and 0 or more.")
  }
  link_order <- link_order %||% ch$order_default %||% "random"
  if (!link_order %in% articles_link_orders()) {
    stop("Unknown order: ", link_order, " (", paste(articles_link_orders(), collapse = ", "), ")")
  }
  statuses <- statuses %||% c("pending", if (isTRUE(ch$include_retry %||% TRUE)) "retry",
                              if (isTRUE(ch$include_parse_failures)) "parse_failure")
  if (isTRUE(include_parse_failures)) statuses <- union(statuses, "parse_failure")
  bad <- setdiff(statuses, c("pending", "retry", "parse_failure"))
  if (length(bad) || !length(statuses)) stop("Which open links: any of pending, retry, parse_failure (got: ", paste(statuses, collapse = ", "), ")")
  list(spread = spread, size = if (spread == "custom") NULL else as.integer(size %||% ch$default_size),
       per_outlet = per_outlet, link_order = link_order, statuses = statuses)
}

#' Open links and the links the chunk takes, per outlet (the dry-run plan)
#' @return data.frame(domain, open, take), every outlet with open links, biggest share first
articles_chunk_plan <- function(out, eligible, chunk) {
  n <- function(x) as.integer(table(factor(as.character(x), levels = as.character(out$outlet_id))))
  plan <- data.frame(domain = out$domain, open = n(eligible$outlet_id), take = n(chunk$outlet_id))
  plan <- plan[plan$open > 0 | plan$take > 0, , drop = FALSE]
  plan <- plan[order(-plan$take, -plan$open, plan$domain), , drop = FALSE]
  rownames(plan) <- NULL
  plan
}

#' The retry back-off of the settings (G-10) as list(after_attempts, wait_days)
#'
#' NA for both when the section is missing or a value is null: the database
#' function then applies no back-off (the thesis rule).
articles_backoff_settings <- function(settings) {
  b <- settings$articles$retry_backoff
  val <- function(x) if (is.null(x) || length(x) != 1 || is.na(x)) NA_integer_ else as.integer(x)
  list(after_attempts = val(b$after_attempts), wait_days = val(b$wait_days))
}

#' Number of retry links of a window held back by the back-off (for the dry-run plan)
articles_count_backoff <- function(con, window_from, window_to, outlet_ids_array, backoff) {
  if (is.na(backoff$after_attempts) || is.na(backoff$wait_days)) return(0L)
  DBI::dbGetQuery(con, "
    SELECT count(*)::int AS n
    FROM links.population($1::date, $2::date, $3::bigint[]) p
    JOIN links.links l USING (link_id)
    WHERE links.in_backoff(l.status, l.attempts, l.last_attempt_at, $4, $5)",
    params = list(as.character(window_from), as.character(window_to), outlet_ids_array,
                  backoff$after_attempts, backoff$wait_days))$n
}
