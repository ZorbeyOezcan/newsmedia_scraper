# ==============================================================================
# core/buffer.R: the local buffer of a run and its upload (TODO CORE-2)
# ==============================================================================
#
# Purpose:   CLAUDE.md section 5.3: every result is written to a local SQLite
#            file (data/spool/<run_id>.sqlite) the moment it exists, so a
#            crash loses seconds, not hours. buffer_upload() moves the rows to
#            PostgreSQL in one transaction per batch; re-uploading a batch
#            creates no duplicates (natural keys, ON CONFLICT DO NOTHING) and
#            raises each link's status in the same transaction (precedence
#            done > parse_failure > error > retry > pending). If the database
#            is unreachable the run keeps working and the rows wait for the
#            next upload. At the end buffer_reconcile() compares the counts.
#            Replaces the old 1,000-URL checkpoints and whole-file rewrites
#            (A-36, Q-31) and the silent type coercion (Q-30): a bad value
#            stops the batch with an error.
# Inputs:    run id, spool folder; rows as data frames (one per buffer table).
# Outputs:   SQLite file; rows in ops/articles/links tables.
# Side effects: none when sourced.
# ==============================================================================

#' The buffer tables and their columns (all values stored as text, numbers or 0/1)
buffer_tables <- function() list(
  identity_checks = c("checked_at", "service", "ip_address", "org", "country", "result", "latency_ms", "details"),
  sessions        = c("outlet_id", "slot", "user_agent_id", "browser_type", "is_mobile", "accept", "accept_language",
                      "accept_encoding", "upgrade_insecure_requests", "homepage_referer", "created_at", "killed_at",
                      "kill_reason", "requests_made"),
  raw_files       = c("kind", "rel_path", "sha256", "bytes", "stored_bytes", "request_seq"),
  requests        = c("stage", "method", "url", "outlet_id", "link_id", "node_key", "session_slot", "ip_address",
                      "user_agent_id", "referer", "connection", "sec_fetch_site", "is_first_request",
                      "session_request_count", "aggressiveness_level", "requested_at", "status_code", "outcome", "route",
                      "block_category", "action_taken", "error_message", "total_ms", "response_bytes", "content_type",
                      "server", "server_date", "retry_after", "final_url", "response_headers", "response_snippet",
                      "html_sha256"),
  articles        = c("link_id", "request_seq", "accessed_at", "published_at", "headline", "author", "text", "paywall",
                      "paywall_source", "parser_path", "paywall_rule_path", "source"),
  parse_failures  = c("link_id", "request_seq", "reason", "published_at", "headline", "author", "text", "paywall",
                      "html_sha256", "parser_path"),
  blocks          = c("outlet_id", "ip_address", "session_slot", "detected_at", "kind", "evidence",
                      "first_request_seq", "last_request_seq"),
  run_events      = c("at", "level", "kind", "outlet_id", "message", "details")
)

#' PostgreSQL types of the buffer columns (for the staging tables of an upload)
buffer_pg_types <- function() c(
  local_seq = "bigint", uploaded = "integer",
  checked_at = "timestamptz", service = "text", ip_address = "text", org = "text", country = "text", result = "text",
  latency_ms = "integer", details = "jsonb",
  outlet_id = "bigint", slot = "smallint", user_agent_id = "bigint", browser_type = "text", is_mobile = "boolean",
  accept = "text", accept_language = "text", accept_encoding = "text", upgrade_insecure_requests = "boolean",
  homepage_referer = "text", created_at = "timestamptz", killed_at = "timestamptz", kill_reason = "text", requests_made = "integer",
  kind = "text", rel_path = "text", sha256 = "text", bytes = "bigint", stored_bytes = "bigint", request_seq = "bigint",
  stage = "text", method = "text", url = "text", link_id = "bigint", node_key = "text", session_slot = "smallint",
  referer = "text", connection = "text", sec_fetch_site = "text", is_first_request = "boolean", session_request_count = "integer",
  aggressiveness_level = "smallint", requested_at = "timestamptz", status_code = "smallint", outcome = "text", route = "text",
  block_category = "text", action_taken = "text", error_message = "text", total_ms = "integer", response_bytes = "bigint",
  content_type = "text", server = "text", server_date = "timestamptz", retry_after = "text", final_url = "text",
  response_headers = "jsonb", response_snippet = "text", html_sha256 = "text",
  accessed_at = "timestamptz", published_at = "timestamptz", headline = "text", author = "text", text = "text",
  paywall = "boolean", paywall_source = "text", parser_path = "text", paywall_rule_path = "text", source = "text",
  reason = "text", detected_at = "timestamptz", evidence = "jsonb", first_request_seq = "bigint", last_request_seq = "bigint",
  at = "timestamptz", level = "text", message = "text")

#' Format times as ISO 8601 UTC text for the buffer
buffer_time <- function(x) if (is.null(x)) NA_character_ else format(as.POSIXct(x), "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")

#' Open (or create) the buffer of a run
#' @return list(db = SQLite connection, run_id, path)
buffer_open <- function(run_id, spool_dir = here::here("data", "spool")) {
  dir.create(spool_dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(spool_dir, paste0(run_id, ".sqlite"))
  db <- DBI::dbConnect(RSQLite::SQLite(), path)
  DBI::dbExecute(db, "PRAGMA journal_mode = WAL")
  DBI::dbExecute(db, "PRAGMA synchronous = NORMAL")
  for (t in names(buffer_tables())) {
    cols <- paste(sprintf('"%s"', buffer_tables()[[t]]), collapse = ", ")
    DBI::dbExecute(db, sprintf('CREATE TABLE IF NOT EXISTS "%s" (local_seq INTEGER PRIMARY KEY AUTOINCREMENT, %s, uploaded INTEGER NOT NULL DEFAULT 0)', t, cols))
  }
  DBI::dbExecute(db, "CREATE TABLE IF NOT EXISTS meta (key TEXT PRIMARY KEY, value TEXT)")
  DBI::dbExecute(db, "INSERT OR IGNORE INTO meta VALUES ('run_id', ?)", params = list(as.character(run_id)))
  list(db = db, run_id = run_id, path = path)
}

#' Close a buffer
buffer_close <- function(buf) DBI::dbDisconnect(buf$db)

#' Write rows into a buffer table at once; returns their local_seq values
buffer_write <- function(buf, table, rows) {
  cols <- buffer_tables()[[table]]
  if (is.null(cols)) stop("Unknown buffer table: ", table)
  rows <- as.data.frame(rows, stringsAsFactors = FALSE)
  extra <- setdiff(names(rows), cols)
  if (length(extra)) stop("Unknown columns for buffer table ", table, ": ", paste(extra, collapse = ", "))
  for (c in setdiff(cols, names(rows))) rows[[c]] <- NA
  for (c in names(rows)) if (inherits(rows[[c]], "POSIXct")) rows[[c]] <- buffer_time(rows[[c]])
  for (c in names(rows)) if (is.logical(rows[[c]])) rows[[c]] <- as.integer(rows[[c]])
  rows <- rows[cols]
  DBI::dbWithTransaction(buf$db, {
    DBI::dbAppendTable(buf$db, table, rows)
    last <- DBI::dbGetQuery(buf$db, "SELECT last_insert_rowid() AS id")$id
  })
  seq(last - nrow(rows) + 1, last)
}

#' Replace the state of a session in the buffer (kill time, request count)
buffer_update_session <- function(buf, outlet_id, slot, killed_at = NULL, kill_reason = NULL, requests_made = NULL) {
  DBI::dbExecute(buf$db, "
    UPDATE sessions SET killed_at = coalesce(?, killed_at), kill_reason = coalesce(?, kill_reason),
                        requests_made = coalesce(?, requests_made), uploaded = 0
    WHERE outlet_id = ? AND slot = ?",
    params = list(buffer_time(killed_at), kill_reason %||% NA_character_, requests_made %||% NA_integer_, outlet_id, slot))
}

#' Number of rows not yet uploaded, per table
buffer_pending <- function(buf) {
  vapply(names(buffer_tables()), function(t)
    DBI::dbGetQuery(buf$db, sprintf('SELECT count(*) AS n FROM "%s" WHERE uploaded = 0', t))$n, 0)
}

#' Upload pending buffer rows to PostgreSQL in one transaction
#'
#' @param con writer connection (or NULL / a broken connection: then nothing
#'   happens and FALSE is returned, the rows stay in the buffer)
#' @param max_requests upper bound of request rows per batch
#' @return TRUE if a batch was uploaded (or nothing was pending), FALSE if the
#'   database could not be reached or the batch failed (the error is kept in
#'   attr(, "error")).
buffer_upload <- function(buf, con, max_requests = 300) {
  pend <- buffer_pending(buf)
  if (sum(pend) == 0) return(TRUE)
  if (is.null(con) || !isTRUE(tryCatch(DBI::dbIsValid(con), error = function(e) FALSE))) return(FALSE)
  read <- function(t, where = "uploaded = 0", n = -1) {
    q <- sprintf('SELECT * FROM "%s" WHERE %s ORDER BY local_seq', t, where)
    if (n > 0) q <- paste(q, "LIMIT", n)
    DBI::dbGetQuery(buf$db, q)
  }
  req <- read("requests", n = max_requests)
  max_req <- if (nrow(req)) max(req$local_seq) else DBI::dbGetQuery(buf$db, "SELECT coalesce(max(local_seq), 0) AS m FROM requests")$m
  batch <- list(
    identity_checks = read("identity_checks"),
    sessions        = read("sessions"),
    raw_files       = read("raw_files", sprintf("uploaded = 0 AND (request_seq IS NULL OR request_seq <= %s)", max_req)),
    requests        = req,
    articles        = read("articles", sprintf("uploaded = 0 AND (request_seq IS NULL OR request_seq <= %s)", max_req)),
    parse_failures  = read("parse_failures", sprintf("uploaded = 0 AND (request_seq IS NULL OR request_seq <= %s)", max_req)),
    blocks          = read("blocks", sprintf("uploaded = 0 AND (last_request_seq IS NULL OR last_request_seq <= %s)", max_req)),
    run_events      = read("run_events"))
  res <- tryCatch({
    counts <- buffer_upload_batch(con, buf$run_id, batch)
    TRUE
  }, error = function(e) structure(FALSE, error = conditionMessage(e)))
  if (!isTRUE(res)) return(res)
  DBI::dbWithTransaction(buf$db, {
    for (t in names(batch)) if (nrow(batch[[t]])) {
      DBI::dbExecute(buf$db, sprintf('UPDATE "%s" SET uploaded = 1 WHERE local_seq IN (%s) AND uploaded = 0', t,
                                     paste(batch[[t]]$local_seq, collapse = ",")))
    }
  })
  TRUE
}

#' Write one batch into PostgreSQL (one transaction); returns rows written per table
buffer_upload_batch <- function(con, run_id, b) {
  types <- buffer_pg_types()
  temp <- function(name, df) {
    known <- intersect(names(df), names(types))
    for (c in known) {
      df[[c]] <- if (types[[c]] == "boolean") as.logical(as.integer(df[[c]]))
                 else if (types[[c]] %in% c("text", "jsonb", "timestamptz")) as.character(df[[c]])
                 else as.numeric(df[[c]])
    }
    DBI::dbWriteTable(con, name, df, temporary = TRUE, overwrite = TRUE,
                      field.types = if (length(known)) types[known] else NULL)
  }
  n <- list()
  DBI::dbWithTransaction(con, {
    if (nrow(b$identity_checks)) {
      temp("up_ic", b$identity_checks)
      DBI::dbExecute(con, "
        INSERT INTO ops.identities (ip_address, kind, provider, country, first_seen_at, last_seen_at)
        SELECT DISTINCT ON (ip_address) ip_address::inet,
               CASE WHEN result = 'refused_home' THEN 'home' ELSE 'vpn' END, org, country,
               checked_at::timestamptz, checked_at::timestamptz
        FROM up_ic WHERE ip_address IS NOT NULL ORDER BY ip_address, checked_at DESC
        ON CONFLICT (ip_address) DO UPDATE
          SET last_seen_at = greatest(identities.last_seen_at, EXCLUDED.last_seen_at),
              provider = coalesce(identities.provider, EXCLUDED.provider),
              country = coalesce(identities.country, EXCLUDED.country)")
      n$identity_checks <- DBI::dbExecute(con, "
        INSERT INTO ops.identity_checks (run_id, local_seq, checked_at, service, ip_address, identity_id, result, latency_ms, details)
        SELECT $1, u.local_seq, u.checked_at::timestamptz, u.service, u.ip_address::inet, i.identity_id, u.result,
               u.latency_ms, u.details::jsonb
        FROM up_ic u LEFT JOIN ops.identities i ON i.ip_address = u.ip_address::inet
        ON CONFLICT (run_id, local_seq) DO NOTHING", params = list(run_id))
    }
    if (nrow(b$sessions)) {
      temp("up_ses", b$sessions)
      n$sessions <- DBI::dbExecute(con, "
        INSERT INTO ops.sessions (run_id, outlet_id, slot, user_agent_id, browser_type, is_mobile, accept, accept_language,
                                  accept_encoding, upgrade_insecure_requests, homepage_referer, created_at, killed_at,
                                  kill_reason, requests_made)
        SELECT $1, outlet_id, slot, user_agent_id, browser_type, is_mobile::int::boolean, accept, accept_language,
               accept_encoding, upgrade_insecure_requests::int::boolean, homepage_referer, created_at::timestamptz,
               killed_at::timestamptz, kill_reason, coalesce(requests_made, 0)
        FROM up_ses
        ON CONFLICT (run_id, outlet_id, slot) DO UPDATE
          SET killed_at = EXCLUDED.killed_at, kill_reason = EXCLUDED.kill_reason, requests_made = EXCLUDED.requests_made",
        params = list(run_id))
    }
    if (nrow(b$requests)) {
      temp("up_req", b$requests)
      ins <- DBI::dbGetQuery(con, "
        INSERT INTO ops.requests (run_id, local_seq, stage, method, url, outlet_id, link_id, node_id, session_id, identity_id,
                                  user_agent_id, referer, connection, sec_fetch_site, is_first_request, session_request_count,
                                  aggressiveness_level, requested_at, status_code, outcome, route, block_category, action_taken,
                                  error_message, total_ms, response_bytes, content_type, server, server_date, retry_after,
                                  final_url, response_headers, response_snippet)
        SELECT $1, u.local_seq, u.stage, coalesce(u.method, 'GET'), u.url, u.outlet_id, u.link_id, NULL, s.session_id, i.identity_id,
               u.user_agent_id, u.referer, u.connection, u.sec_fetch_site, u.is_first_request::int::boolean, u.session_request_count,
               u.aggressiveness_level, u.requested_at::timestamptz, u.status_code, u.outcome, u.route, u.block_category,
               u.action_taken, u.error_message, u.total_ms, u.response_bytes, u.content_type, u.server,
               u.server_date::timestamptz, u.retry_after, u.final_url, u.response_headers::jsonb, u.response_snippet
        FROM up_req u
        LEFT JOIN ops.sessions s ON s.run_id = $1 AND s.outlet_id = u.outlet_id AND s.slot = u.session_slot
        LEFT JOIN ops.identities i ON i.ip_address = u.ip_address::inet
        ON CONFLICT (run_id, local_seq) DO NOTHING
        RETURNING request_id, link_id, route, outcome, requested_at", params = list(run_id))
      n$requests <- nrow(ins)
      if (nrow(ins)) {
        temp("up_ins", ins)
        # attempts and the latest request: only requests inserted now (idempotent re-uploads add nothing)
        DBI::dbExecute(con, "
          UPDATE links.links l
          SET attempts = l.attempts + x.n, last_request_id = x.last_id, last_attempt_at = x.last_at
          FROM (SELECT link_id, count(*) AS n,
                       (array_agg(request_id ORDER BY requested_at DESC, request_id DESC))[1] AS last_id,
                       max(requested_at) AS last_at
                FROM up_ins WHERE link_id IS NOT NULL GROUP BY link_id) x
          WHERE l.link_id = x.link_id")
        # status from the outcome (articles and parse failures raise it below, with their rows)
        DBI::dbExecute(con, "
          UPDATE links.links l
          SET status = x.st, status_reason = x.outcome
          FROM (SELECT DISTINCT ON (link_id) link_id, outcome,
                       CASE route WHEN 'error' THEN 'error' WHEN 'retry' THEN 'retry' END AS st
                FROM up_ins WHERE link_id IS NOT NULL AND route IN ('error', 'retry')
                ORDER BY link_id, CASE route WHEN 'error' THEN 2 ELSE 1 END DESC, requested_at DESC) x
          WHERE l.link_id = x.link_id AND links.status_rank(x.st) > links.status_rank(l.status)")
      }
    }
    if (nrow(b$articles)) {
      temp("up_art", b$articles)
      art <- DBI::dbGetQuery(con, "
        INSERT INTO articles.articles (link_id, run_id, request_id, accessed_at, published_at, headline, author, text, paywall,
                                       paywall_source, parser_version_id, paywall_rule_version_id, source, is_current)
        SELECT u.link_id, $1, q.request_id, u.accessed_at::timestamptz, u.published_at::timestamptz, u.headline, u.author, u.text,
               u.paywall::int::boolean, u.paywall_source,
               (SELECT rule_version_id FROM config.rule_versions rv WHERE rv.path = u.parser_path ORDER BY rule_version_id DESC LIMIT 1),
               (SELECT rule_version_id FROM config.rule_versions rv WHERE rv.path = u.paywall_rule_path ORDER BY rule_version_id DESC LIMIT 1),
               coalesce(u.source, 'scraper'),
               NOT EXISTS (SELECT 1 FROM articles.articles a WHERE a.link_id = u.link_id AND a.is_current)
        FROM up_art u LEFT JOIN ops.requests q ON q.run_id = $1 AND q.local_seq = u.request_seq
        ON CONFLICT (link_id, run_id) DO NOTHING
        RETURNING link_id", params = list(run_id))
      n$articles <- nrow(art)
      DBI::dbExecute(con, "
        UPDATE links.links l SET status = 'done', status_reason = 'valid'
        FROM up_art u
        WHERE l.link_id = u.link_id AND links.status_rank('done') > links.status_rank(l.status)
          AND EXISTS (SELECT 1 FROM articles.articles a WHERE a.link_id = l.link_id AND a.is_current)")
    }
    if (nrow(b$raw_files)) {
      # after the requests, so a file row is written once with the request that fetched it (the content
      # guard never lets request_id change later); identical content already stored keeps its first request
      temp("up_raw", b$raw_files)
      n$raw_files <- DBI::dbExecute(con, "
        INSERT INTO ops.raw_files (kind, run_id, request_id, rel_path, sha256, bytes, stored_bytes)
        SELECT u.kind, $1, q.request_id, u.rel_path, u.sha256, u.bytes, u.stored_bytes FROM up_raw u
        LEFT JOIN ops.requests q ON q.run_id = $1 AND q.local_seq = u.request_seq
        ON CONFLICT DO NOTHING", params = list(run_id))
    }
    if (nrow(b$parse_failures)) {
      temp("up_pf", b$parse_failures)
      n$parse_failures <- DBI::dbExecute(con, "
        INSERT INTO articles.parse_failures (link_id, run_id, request_id, reason, published_at, headline, author, text, paywall,
                                             html_file_id, parser_version_id)
        SELECT u.link_id, $1, q.request_id, u.reason, u.published_at::timestamptz, u.headline, u.author, u.text,
               u.paywall::int::boolean, f.file_id,
               (SELECT rule_version_id FROM config.rule_versions rv WHERE rv.path = u.parser_path ORDER BY rule_version_id DESC LIMIT 1)
        FROM up_pf u
        JOIN ops.raw_files f ON f.sha256 = u.html_sha256
        LEFT JOIN ops.requests q ON q.run_id = $1 AND q.local_seq = u.request_seq
        ON CONFLICT (link_id, run_id) DO NOTHING", params = list(run_id))
      DBI::dbExecute(con, "
        UPDATE links.links l SET status = 'parse_failure', status_reason = u.reason
        FROM up_pf u
        WHERE l.link_id = u.link_id AND u.reason = 'parsing_failed_no_paywall'
          AND links.status_rank('parse_failure') > links.status_rank(l.status)")
    }
    if (nrow(b$blocks)) {
      temp("up_blk", b$blocks)
      n$blocks <- DBI::dbExecute(con, "
        INSERT INTO ops.blocks (run_id, local_seq, outlet_id, identity_id, session_id, detected_at, kind, evidence,
                                first_request_id, last_request_id)
        SELECT $1, u.local_seq, u.outlet_id, i.identity_id, s.session_id, u.detected_at::timestamptz, u.kind,
               coalesce(u.evidence, '{}')::jsonb, q1.request_id, q2.request_id
        FROM up_blk u
        LEFT JOIN ops.identities i ON i.ip_address = u.ip_address::inet
        LEFT JOIN ops.sessions s ON s.run_id = $1 AND s.outlet_id = u.outlet_id AND s.slot = u.session_slot
        LEFT JOIN ops.requests q1 ON q1.run_id = $1 AND q1.local_seq = u.first_request_seq
        LEFT JOIN ops.requests q2 ON q2.run_id = $1 AND q2.local_seq = u.last_request_seq
        ON CONFLICT (run_id, local_seq) DO NOTHING", params = list(run_id))
    }
    if (nrow(b$run_events)) {
      temp("up_ev", b$run_events)
      n$run_events <- DBI::dbExecute(con, "
        INSERT INTO ops.run_events (run_id, local_seq, at, level, kind, outlet_id, message, details)
        SELECT $1, local_seq, at::timestamptz, level, kind, outlet_id, message, details::jsonb FROM up_ev
        ON CONFLICT (run_id, local_seq) DO NOTHING", params = list(run_id))
    }
    batch_no <- DBI::dbGetQuery(con, "SELECT coalesce(max(batch_no), 0) + 1 AS b FROM ops.upload_batches WHERE run_id = $1",
                                params = list(run_id))$b
    DBI::dbExecute(con, "INSERT INTO ops.upload_batches (run_id, batch_no, rows) VALUES ($1, $2, $3::jsonb)",
                   params = list(run_id, batch_no, as.character(jsonlite::toJSON(n, auto_unbox = TRUE))))
  })
  n
}

#' Upload everything left, then compare buffer and database counts
#' @return list(buffer = counts per table, database = counts, ok = TRUE/FALSE)
#' @param compare the tables whose buffer and database counts must agree (the links stage writes its
#'   requests directly, per pass, so it leaves ops.requests out and checks them itself)
buffer_reconcile <- function(buf, con, max_rounds = 1000,
                             compare = c("ops.requests", "ops.blocks", "ops.run_events", "ops.identity_checks")) {
  for (i in seq_len(max_rounds)) {
    if (sum(buffer_pending(buf)) == 0) break
    ok <- buffer_upload(buf, con)
    if (!isTRUE(ok)) stop("Final upload failed: ", attr(ok, "error") %||% "database unreachable")
  }
  bc <- vapply(c(requests = "requests", articles = "articles", parse_failures = "parse_failures", blocks = "blocks",
                 run_events = "run_events", identity_checks = "identity_checks"),
               function(t) DBI::dbGetQuery(buf$db, sprintf('SELECT count(*) AS n FROM "%s"', t))$n, 0)
  q <- function(sql) DBI::dbGetQuery(con, sql, params = list(buf$run_id))$n
  dc <- c(requests = q("SELECT count(*) AS n FROM ops.requests WHERE run_id = $1"),
          articles = q("SELECT count(*) AS n FROM articles.articles WHERE run_id = $1"),
          parse_failures = q("SELECT count(*) AS n FROM articles.parse_failures WHERE run_id = $1"),
          blocks = q("SELECT count(*) AS n FROM ops.blocks WHERE run_id = $1"),
          run_events = q("SELECT count(*) AS n FROM ops.run_events WHERE run_id = $1"),
          identity_checks = q("SELECT count(*) AS n FROM ops.identity_checks WHERE run_id = $1"))
  names(bc) <- c("ops.requests", "articles.articles", "articles.parse_failures", "ops.blocks", "ops.run_events", "ops.identity_checks")
  names(dc) <- names(bc)
  # an article or parse failure of a link that already had one in this run is not a second row
  list(buffer = as.list(bc), database = as.list(dc), ok = all(dc[compare] == bc[compare]))
}

#' Every job starts here: upload leftovers of crashed runs, mark them, delete old buffers
#' @return run ids recovered
buffer_recover <- function(con, spool_dir = here::here("data", "spool"), keep_days = 7) {
  files <- list.files(spool_dir, pattern = "^[0-9]+[.]sqlite$", full.names = TRUE)
  recovered <- integer()
  for (f in files) {
    run_id <- as.integer(sub("[.]sqlite$", "", basename(f)))
    st <- DBI::dbGetQuery(con, "SELECT status, pid, host FROM ops.runs WHERE run_id = $1", params = list(run_id))
    if (nrow(st) == 1 && st$status == "running" && st$host == Sys.info()[["nodename"]] && run_process_alive(st$pid)) next
    buf <- buffer_open(run_id, spool_dir)
    if (sum(buffer_pending(buf)) > 0) {
      for (i in 1:1000) { if (sum(buffer_pending(buf)) == 0 || !isTRUE(buffer_upload(buf, con))) break }
      recovered <- c(recovered, run_id)
    }
    buffer_close(buf)
    if (nrow(st) == 1 && st$status != "running" && difftime(Sys.time(), file.mtime(f), units = "days") > keep_days) {
      unlink(c(f, paste0(f, "-wal"), paste0(f, "-shm")))
    }
  }
  run_recover(con)
  recovered
}
