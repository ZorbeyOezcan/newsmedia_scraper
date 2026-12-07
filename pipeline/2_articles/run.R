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
#' @param size chunk size (NULL: settings default)
#' @param level aggressiveness 1-5 (NULL: settings default)
#' @param sleep NULL, seconds, or c(min, max)
#' @param lookup the identity lookup (replaceable in tests)
articles_run <- function(con, window_from, window_to, outlets = NULL, size = NULL, level = NULL, sleep = NULL,
                         include_parse_failures = FALSE, dry_run = FALSE, started_by = "terminal",
                         lookup = vpn_lookup, spool_dir = NULL, raw_root_dir = NULL, label = NULL) {
  s <- config_read_settings()
  spool_dir <- spool_dir %||% here::here(s$buffer$spool_dir)
  raw_root_dir <- raw_root_dir %||% raw_root(s)
  level <- as.integer(level %||% s$articles$aggressiveness_default)
  size <- size %||% s$articles$chunk$default_size
  if (!dry_run) buffer_recover(con, spool_dir, s$buffer$keep_days)
  config_sync(con)

  out <- DBI::dbGetQuery(con, "
    SELECT outlet_id, domain, homepage_url, parser_choice, paperboy_file FROM config.outlets
    WHERE status = 'active' AND scrape_articles ORDER BY domain")
  if (!is.null(outlets)) {
    unknown <- setdiff(outlets, out$domain)
    if (length(unknown)) stop("Not active or not scraped: ", paste(unknown, collapse = ", "))
    out <- out[out$domain %in% outlets, ]
  }
  ids <- paste0("{", paste(out$outlet_id, collapse = ","), "}")
  eligible <- DBI::dbGetQuery(con, "
    SELECT e.link_id, e.outlet_id, l.url FROM links.eligible_links($1::date, $2::date, $3::bigint[], $4) e
    JOIN links.links l USING (link_id)",
    params = list(as.character(window_from), as.character(window_to), ids, include_parse_failures))
  chunk <- articles_build_chunk(eligible, size)
  plan <- merge(as.data.frame(table(outlet_id = chunk$outlet_id)), out[, c("outlet_id", "domain")], by = "outlet_id")
  if (dry_run) return(list(plan = plan[order(-plan$Freq), c("domain", "Freq")], eligible = nrow(eligible), chunk = nrow(chunk)))

  r <- run_start(con, "articles", label = label %||% sprintf("Articles %s to %s", window_from, window_to),
                 parameters = list(size = size, aggressiveness = level, sleep = sleep, include_parse_failures = include_parse_failures,
                                   eligible = nrow(eligible)),
                 window_from = window_from, window_to = window_to, outlets = sort(unique(out$domain[out$outlet_id %in% chunk$outlet_id])),
                 started_by = started_by)
  run_id <- r$run_id
  buf <- buffer_open(run_id, spool_dir)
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
  gate <- vpn_check(buf, s, con = con, outlet_ids = chunk_outlets$outlet_id, lookup = lookup)
  if (!gate$ok) return(finish("failed", error = sprintf("VPN gate refused (%s): no request was sent", gate$result)))

  claimed <- claim_links(con, run_id, chunk$link_id)
  chunk <- chunk[match(claimed$link_id, chunk$link_id), ]
  ua <- DBI::dbGetQuery(con, "SELECT user_agent_id, user_agent, browser, is_mobile FROM config.user_agents
                              WHERE pool = 'articles' AND active ORDER BY pool_index")
  ctx <- list(con = con, buf = buf, run_id = run_id, settings = s, level = level, sleep = sleep, raw_root = raw_root_dir,
              identity_ip = gate$ip, user_agents = ua, headers_cfg = config_read_headers(),
              parsers = articles_load_parsers(chunk_outlets), rules = articles_load_rules(),
              vpn_recheck = function(expected) vpn_check(buf, s, expected_ip = expected, lookup = lookup))
  summary <- tryCatch(articles_scrape(chunk, chunk_outlets, ctx), error = function(e) e)
  if (inherits(summary, "error")) return(finish("failed", error = conditionMessage(summary)))
  if (!is.na(summary$vpn_stop)) return(finish("failed", summary, sprintf("identity check refused during the run (%s)", summary$vpn_stop)))
  finish("done", summary)
}
