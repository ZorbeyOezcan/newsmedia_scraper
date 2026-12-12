# ==============================================================================
# pipeline/1_links/discovery.R: find each outlet's top-level sitemaps (old Phase 1; TODO LINKS-3)
# ==============================================================================
#
# Purpose:   Translates old_codebase/R/get_links/01_sitemap_scraper.Rmd
#            (L-01...L-08) with the rules in config/rules/discovery.yaml:
#            1. robots.txt: three variants checked with HEAD, the first 200 wins (L-02);
#            2. robots.txt downloaded (L-03);
#            3. declared sitemaps extracted with the old regex (L-04);
#            4. outlets without a declared sitemap: 42 typical paths checked with
#               HEAD, every 200 kept (L-05);
#            5. every candidate downloaded (120 s, .gz decompressed), status kept;
#               a failed download that was the outlet's only sitemap is flagged (L-06);
#            6. the six exclusion filters in the old order, each with its reason (L-07).
#            Every request goes through the VPN gate and into ops.requests (stage
#            discovery), every robots.txt and sitemap response into data/raw/,
#            every decision into links.sitemap_discovery (L-08). The run only
#            PROPOSES changes to config/sitemaps.yaml (new sitemaps, active ones
#            no longer found, excluded ones accepted again); it never edits config/.
#            Q-03 fixed (Zorbey 2026-12-11): the fallback paths are tried on www.<domain>
#            too when the bare host answers none of them.
#            Deliberate differences: the robots.txt variants stop at the first 200
#            (the thesis sent all three, same result); every request has a timeout
#            (the thesis robots.txt requests had none); no diagnostic second HEAD.
# Inputs:    a connection, config/rules/discovery.yaml, settings$discovery.
# Outputs:   list(run_id, status, results, proposals).
# Side effects: none when sourced; links_discovery_run() sends requests and writes.
# ==============================================================================

#' The discovery rules (config/rules/discovery.yaml)
links_discovery_rules <- function(path = here::here("config", "rules", "discovery.yaml")) config_read_yaml(path)

#' Outlets in scope: the given domains, else registry outlets matching the old scope pattern (L-01)
#' @return data.frame(domain, outlet_id, host); host replaces {domain} in the URL templates
links_discovery_targets <- function(con, rules, outlets = NULL) {
  o <- DBI::dbGetQuery(con, "SELECT outlet_id, domain FROM config.outlets ORDER BY domain")
  keep <- if (is.null(outlets)) grepl(rules$scope_pattern, o$domain, perl = TRUE) else o$domain %in% outlets
  if (!is.null(outlets) && length(setdiff(outlets, o$domain))) {
    stop("Not in config/outlets.yaml: ", paste(setdiff(outlets, o$domain), collapse = ", "))
  }
  data.frame(domain = o$domain[keep], outlet_id = o$outlet_id[keep], host = o$domain[keep], stringsAsFactors = FALSE)
}

#' Declared sitemaps of a robots.txt (old step 3, regex and prefix removal unchanged)
links_discovery_extract <- function(content, pattern) {
  if (is.null(content) || is.na(content) || !nzchar(content)) return(character())
  clean <- gsub("[\r\n]+", " ", content)
  m <- regmatches(clean, gregexpr(pattern, clean, perl = TRUE))[[1]]
  unique(gsub("(?i)sitemap[:\\s]+", "", m, perl = TRUE))
}

#' Text of a sitemap response: NA unless status 200; .gz (by URL, as in the thesis) decompressed
links_discovery_text <- function(resp, url) {
  if (!isTRUE(resp$success) || !identical(resp$status_code, 200L) || !length(resp$body_raw)) return(NA_character_)
  if (grepl("\\.gz$", url, ignore.case = TRUE)) {
    con <- tryCatch(gzcon(rawConnection(resp$body_raw, "rb")), error = function(e) NULL)
    if (is.null(con)) return(NA_character_)
    on.exit(close(con), add = TRUE)
    txt <- tryCatch(paste(readLines(con, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), error = function(e) NA_character_)
    return(txt)
  }
  links_raw_text(resp$body_raw)
}

#' Steps 1-5 for one outlet
#'
#' @param target one row of links_discovery_targets()
#' @param fetch function(url, method, timeout) returning an http_perform() result
#' @param record function(target, url, method, resp) -> request sequence number (writes the request)
#' @param store function(text, kind, request_seq) (stores a response body)
#' @return data.frame: domain, outlet_id, robots_url, robots_status, candidate_url, source, http_status, content, checked_at
links_discovery_outlet <- function(target, rules, settings, fetch, record, store) {
  d <- settings$discovery
  fill <- function(tpl) gsub("{domain}", target$host, tpl, fixed = TRUE)
  get <- function(url, method, timeout) {
    resp <- fetch(url, method = method, timeout = timeout)
    list(resp = resp, seq = record(target, url, method, resp))
  }
  # 1. robots.txt variants (first 200 wins)
  robots_url <- NA_character_
  for (v in rules$robots_variants) {
    g <- get(fill(v), "HEAD", d$robots_timeout_seconds)
    if (identical(g$resp$status_code, 200L)) { robots_url <- fill(v); break }
  }
  # 2. robots.txt content
  robots_status <- NA_character_; content <- NA_character_
  if (!is.na(robots_url)) {
    g <- get(robots_url, "GET", d$robots_timeout_seconds)
    robots_status <- if (isTRUE(g$resp$success)) as.character(g$resp$status_code) else "error"
    if (identical(g$resp$status_code, 200L)) {
      content <- links_raw_text(g$resp$body_raw)
      store(content, "robots_txt", g$seq)
    }
  }
  # 3. declared sitemaps; 4. typical paths for outlets without one
  candidates <- links_discovery_extract(content, rules$sitemap_directive)
  source <- rep("robots", length(candidates))
  if (!length(candidates)) {
    for (b in c(rules$fallback_base, rules$fallback_base_second)) {   # Q-03 fixed: www. when the bare host has none
      for (p in rules$fallback_paths) {
        url <- paste0(fill(b), p)
        g <- get(url, "HEAD", d$head_timeout_seconds)
        if (identical(g$resp$status_code, 200L)) candidates <- c(candidates, url)
      }
      if (length(candidates)) break
    }
    source <- rep("fallback_path", length(candidates))
  }
  base <- data.frame(domain = target$domain, outlet_id = target$outlet_id, robots_url = robots_url, robots_status = robots_status,
                     stringsAsFactors = FALSE)
  if (!length(candidates)) {
    return(cbind(base, candidate_url = NA_character_, source = NA_character_, http_status = NA_character_,
                 content = NA_character_, checked_at = Sys.time(), stringsAsFactors = FALSE))
  }
  # 5. every candidate downloaded
  rows <- lapply(seq_along(candidates), function(i) {
    g <- get(candidates[i], "GET", d$sitemap_timeout_seconds)
    txt <- links_discovery_text(g$resp, candidates[i])
    if (!is.na(txt)) store(txt, "urlset_xml", g$seq)
    data.frame(candidate_url = candidates[i], source = source[i],
               http_status = if (isTRUE(g$resp$success)) as.character(g$resp$status_code) else "error",
               content = txt, checked_at = g$resp$requested_at, stringsAsFactors = FALSE)
  })
  cbind(base, do.call(rbind, rows), stringsAsFactors = FALSE)
}

#' Step 6: the exclusion filters in the old order (pure)
#' @param rows result of links_discovery_outlet() for one or more outlets
#' @return rows with decision (accepted / excluded / failed / no_sitemap), category, reason, is_only_sitemap
links_discovery_classify <- function(rows, rules) {
  n <- nrow(rows)
  decision <- rep(NA_character_, n); category <- rep(NA_character_, n); reason <- rep(NA_character_, n)
  open <- function() is.na(decision)
  set <- function(hit, f, d = "excluded", why = rep(f$reason, n)) {
    hit <- hit & open()
    decision[hit] <<- d; category[hit] <<- f$category; reason[hit] <<- why[hit]
  }
  url <- rows$candidate_url; content <- rows$content
  for (f in rules$filters) {
    if (!is.null(f$url_terms)) set(grepl(paste(unlist(f$url_terms), collapse = "|"), url, ignore.case = TRUE) & !is.na(url), f)
    if (!is.null(f$content_pattern)) set(grepl(f$content_pattern, content, ignore.case = TRUE) & !is.na(content), f)
    if (!is.null(f$domains)) {
      hit <- rows$domain %in% unlist(f$domains)
      set(hit & !is.na(url), f)
      set(hit & is.na(url), f, d = "no_sitemap", why = rep(paste0(f$reason, " (no sitemap found)"), n))
    }
    if (!is.null(f$urls)) {
      why <- vapply(url, function(u) if (!is.na(u) && u %in% names(f$urls)) paste0(f$reason, ": ", f$urls[[u]]) else NA_character_, "")
      set(url %in% names(f$urls), f, why = unname(why))
    }
  }
  nosm <- open() & is.na(url)
  decision[nosm] <- "no_sitemap"; category[nosm] <- "no_sitemap_found"; reason[nosm] <- "no sitemap declared or found at a typical path"
  failed <- open() & is.na(content)
  decision[failed] <- "failed"; category[failed] <- "download_failed"
  reason[failed] <- sprintf("download failed (status %s)", rows$http_status[failed])
  decision[open()] <- "accepted"
  with_content <- unique(rows$domain[!is.na(content)])
  rows$decision <- decision; rows$category <- category; rows$reason <- reason
  rows$is_only_sitemap <- ifelse(decision == "failed", !rows$domain %in% with_content, NA)
  rows
}

#' What the run suggests for config/sitemaps.yaml (it never edits it)
#' @return list(add = accepted now, not configured; review_active = configured active, not accepted now;
#'   review_excluded = configured excluded, accepted now)
links_discovery_proposals <- function(con, res) {
  cfg <- DBI::dbGetQuery(con, "SELECT o.domain, s.url, s.status FROM config.sitemaps s JOIN config.outlets o USING (outlet_id)
                               WHERE o.domain = ANY ($1::text[])",
                         params = list(paste0("{", paste(unique(res$domain), collapse = ","), "}")))
  acc <- res[res$decision == "accepted", ]
  add <- acc[!acc$candidate_url %in% cfg$url, c("domain", "candidate_url", "source")]
  act <- cfg[cfg$status == "active" & !cfg$url %in% acc$candidate_url, c("domain", "url")]
  now <- res[match(act$url, res$candidate_url), ]
  act$today <- ifelse(is.na(now$decision), "not declared and not found any more", paste0(now$decision, ": ", now$reason))
  exc <- cfg[cfg$status == "excluded" & cfg$url %in% acc$candidate_url, c("domain", "url")]
  list(add = add, review_active = act, review_excluded = exc)
}

#' A discovery run (kind 'discovery')
#'
#' @param targets optional data.frame(domain, outlet_id, host) instead of the scope (tests)
#' @param fetch the HTTP function (replaceable in tests)
#' @return list(run_id, status, results, proposals, proposal_file); for dry_run: the targets
links_discovery_run <- function(con, outlets = NULL, dry_run = FALSE, started_by = "terminal", lookup = vpn_lookup,
                                fetch = function(url, method, timeout) http_perform(url, timeout = timeout, as_raw = TRUE, method = method),
                                rules = links_discovery_rules(), targets = NULL, spool_dir = NULL, raw_root_dir = NULL,
                                proposal_dir = here::here("data", "logs", "discovery"), label = NULL,
                                settings = config_read_settings()) {
  s <- settings
  spool_dir <- spool_dir %||% here::here(s$buffer$spool_dir)
  raw_root_dir <- raw_root_dir %||% raw_root(s)
  if (!dry_run) buffer_recover(con, spool_dir, s$buffer$keep_days)
  config_sync(con)
  targets <- targets %||% links_discovery_targets(con, rules, outlets)
  if (!nrow(targets)) stop("No outlet in scope.")
  if (dry_run) return(list(targets = targets, max_requests_per_outlet = 3 + 1 + length(rules$fallback_paths)))

  r <- run_start(con, "discovery", label = label %||% "Sitemap discovery", outlets = targets$domain, started_by = started_by,
                 parameters = list(outlets = nrow(targets), fallback_paths = length(rules$fallback_paths)))
  run_id <- r$run_id
  buf <- buffer_open(run_id, spool_dir)
  on.exit(buffer_close(buf), add = TRUE)
  n_req <- 0L; ip <- NA_character_
  finish <- function(status, error = NULL, counts = list()) {
    up <- tryCatch({ buffer_upload(buf, con); TRUE }, error = function(e) conditionMessage(e))
    db_req <- tryCatch(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1", params = list(run_id))$n,
                       error = function(e) NA)
    if (!isTRUE(up) || !identical(as.numeric(db_req), as.numeric(n_req))) {
      status <- "failed"
      error <- paste(c(error, sprintf("requests sent %d, stored %s%s", n_req, db_req, if (isTRUE(up)) "" else paste(";", up))), collapse = "; ")
    }
    run_finish(con, run_id, status, counts = c(list(requests = n_req), counts), error_message = error)
    status
  }
  gate <- vpn_check(buf, s, con = con, outlet_ids = targets$outlet_id, lookup = lookup)
  if (!gate$ok) {
    st <- finish("failed", sprintf("VPN gate refused (%s): no request was sent", gate$result))
    return(list(run_id = run_id, status = st, results = NULL, proposals = NULL))
  }
  buffer_upload(buf, con)
  ip <- gate$ip
  record <- function(target, url, method, resp) {
    non200 <- !identical(resp$status_code, 200L)
    snippet <- if (non200 && length(resp$body_raw)) substr(links_raw_text(utils::head(resp$body_raw, 4000)), 1, 2000) else NA_character_
    seq <- buffer_write(buf, "requests", data.frame(
      stage = "discovery", method = method, url = url, outlet_id = target$outlet_id, ip_address = ip,
      requested_at = resp$requested_at, status_code = resp$status_code, outcome = links_outcome(resp), route = "none",
      error_message = resp$error_message, total_ms = resp$total_ms,
      response_bytes = if (length(resp$body_raw)) length(resp$body_raw) else NA_real_,
      content_type = resp$content_type %||% NA_character_, server = resp$server %||% NA_character_,
      final_url = resp$final_url %||% NA_character_, response_snippet = snippet,
      response_headers = if (non200 && length(resp$headers)) as.character(jsonlite::toJSON(resp$headers, auto_unbox = TRUE)) else NA_character_,
      stringsAsFactors = FALSE))
    n_req <<- n_req + 1L
    seq
  }
  store <- function(text, kind, request_seq) {
    f <- raw_store(text, kind, raw_root_dir)
    if (!is.null(f)) buffer_write(buf, "raw_files", data.frame(kind = f$kind, rel_path = f$rel_path, sha256 = f$sha256, bytes = f$bytes,
                                                               stored_bytes = f$stored_bytes, request_seq = request_seq))
  }

  rows <- list(); stop_reason <- NULL; since_check <- 0L
  for (i in seq_len(nrow(targets))) {
    before <- n_req
    t <- targets[i, ]
    rows[[i]] <- tryCatch(links_discovery_outlet(t, rules, s, fetch, record, store), error = function(e) {
      buffer_write(buf, "run_events", data.frame(at = buffer_time(Sys.time()), level = "error", kind = "discovery_outlet_failed",
                                                 outlet_id = t$outlet_id, message = conditionMessage(e)))
      NULL
    })
    since_check <- since_check + (n_req - before)
    run_heartbeat(con, run_id, list(outlets_done = i, outlets = nrow(targets), requests = n_req))
    if (n_req %/% 300 > before %/% 300) buffer_upload(buf, con)
    if (since_check >= (s$identity$recheck_every_requests %||% 500L)) {
      since_check <- 0L
      chk <- vpn_check(buf, s, expected_ip = ip, lookup = lookup)
      if (!chk$ok) { stop_reason <- sprintf("VPN check during the run refused (%s): stopped after %d outlets", chk$result, i); break }
    }
  }
  res <- links_discovery_classify(do.call(rbind, rows[!vapply(rows, is.null, TRUE)]), rules)
  buffer_upload(buf, con)
  out <- res
  out$has_content <- !is.na(res$content)
  out$checked_at <- format(out$checked_at, "%Y-%m-%d %H:%M:%OS3+00", tz = "UTC")
  db_transaction(con, {
    DBI::dbWriteTable(con, "disc_up", out[, c("domain", "outlet_id", "robots_url", "robots_status", "candidate_url", "source",
                                              "http_status", "has_content", "decision", "reason", "is_only_sitemap", "checked_at")],
                      temporary = TRUE, overwrite = TRUE)
    DBI::dbExecute(con, "
      INSERT INTO links.sitemap_discovery (run_id, domain, outlet_id, robots_url, robots_status, candidate_url, source, http_status,
                                           has_content, is_only_sitemap, decision, reason, checked_at)
      SELECT $1, domain, outlet_id, robots_url, robots_status, candidate_url, source, http_status,
             has_content, is_only_sitemap, decision, reason, checked_at::timestamptz
      FROM disc_up ON CONFLICT DO NOTHING", params = list(run_id))
    DBI::dbExecute(con, "DROP TABLE disc_up")
  })
  proposals <- links_discovery_proposals(con, res)
  dir.create(proposal_dir, recursive = TRUE, showWarnings = FALSE)
  proposal_file <- file.path(proposal_dir, sprintf("run_%s_proposal.yaml", run_id))
  yaml::write_yaml(list(run_id = run_id, note = "Suggestions for config/sitemaps.yaml; nothing was changed. Review, then edit by hand.",
                        add = proposals$add, review_active = proposals$review_active, review_excluded = proposals$review_excluded),
                   proposal_file)
  counts <- list(outlets = nrow(targets), decisions = as.list(table(res$decision)), proposed_add = nrow(proposals$add),
                 review_active = nrow(proposals$review_active), review_excluded = nrow(proposals$review_excluded))
  status <- finish(if (is.null(stop_reason)) "done" else "failed", stop_reason, counts)
  list(run_id = run_id, status = status, results = res, proposals = proposals, proposal_file = proposal_file)
}
