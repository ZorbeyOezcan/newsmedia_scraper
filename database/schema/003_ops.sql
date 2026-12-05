-- =============================================================================
-- 003_ops.sql: operations shared by every stage
-- =============================================================================
-- Runs and their chunks, every HTTP request, the VPN identities and the checks
-- of them, browser sessions, blocks, pointers to raw files outside the
-- database, alerts, parser checks, the upload ledger of the run buffers, and
-- the audit of guard overrides. Foreign keys to links.* are added in
-- 007_guards.sql (links.* is created after this file).
-- =============================================================================

-- ---------------------------------------------------------------------------
-- ops.runs
-- ---------------------------------------------------------------------------
CREATE TABLE ops.runs (
  run_id        bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  kind          text NOT NULL,
  status        text NOT NULL DEFAULT 'queued',
  label         text,
  window_from   date,
  window_to     date,
  outlets       text[],
  parameters    jsonb NOT NULL DEFAULT '{}'::jsonb,
  git_commit    text,
  git_dirty     boolean,
  config_sha256 jsonb,
  host          text,
  pid           integer,
  r_version     text,
  started_by    text NOT NULL DEFAULT 'terminal',
  parent_run_id bigint REFERENCES ops.runs,
  buffer_path   text,
  created_at    timestamptz NOT NULL DEFAULT now(),
  started_at    timestamptz,
  heartbeat_at  timestamptz,
  finished_at   timestamptz,
  progress      jsonb,
  counts        jsonb,
  error_message text,
  legacy_chunk  text UNIQUE,
  notes         text,
  updated_at    timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT runs_kind_valid CHECK (kind IN (
    'links', 'articles', 'cleaning', 'discovery', 'import', 'reparse', 'paperboy_fallback',
    'raw_fetch', 'parser_check', 'paywall_setup', 'backup', 'maintenance', 'test')),
  CONSTRAINT runs_status_valid CHECK (status IN ('queued', 'running', 'done', 'failed', 'crashed', 'cancelled')),
  CONSTRAINT runs_started_by_valid CHECK (started_by IN ('dashboard', 'terminal', 'schedule', 'import', 'test')),
  CONSTRAINT runs_window_both_or_none CHECK ((window_from IS NULL) = (window_to IS NULL)),
  CONSTRAINT runs_window_order CHECK (window_from IS NULL OR window_from <= window_to),
  CONSTRAINT runs_parameters_object CHECK (jsonb_typeof(parameters) = 'object'),
  CONSTRAINT runs_git_commit CHECK (git_commit IS NULL OR git_commit ~ '^[0-9a-f]{40}$'),
  CONSTRAINT runs_legacy_chunk CHECK (legacy_chunk IS NULL OR legacy_chunk ~ '^chunk_[0-9]{3}$'),
  CONSTRAINT runs_times_order CHECK (finished_at IS NULL OR started_at IS NULL OR finished_at >= started_at),
  CONSTRAINT runs_status_times CHECK (
       (status = 'queued'    AND started_at IS NULL     AND finished_at IS NULL)
    OR (status = 'running'   AND started_at IS NOT NULL AND finished_at IS NULL)
    OR (status IN ('done', 'failed', 'crashed') AND started_at IS NOT NULL AND finished_at IS NOT NULL)
    OR (status = 'cancelled' AND finished_at IS NOT NULL)),
  CONSTRAINT runs_error_message CHECK (status NOT IN ('failed', 'crashed') OR error_message IS NOT NULL),
  CONSTRAINT runs_not_own_parent CHECK (parent_run_id IS NULL OR parent_run_id <> run_id)
);
CREATE INDEX runs_kind_status_idx ON ops.runs (kind, status);
CREATE INDEX runs_started_idx ON ops.runs (started_at);
COMMENT ON TABLE  ops.runs IS 'One row per job run of any kind (CLAUDE.md section 5.1 rule 4). A dashboard button, a terminal command or a schedule creates it; the job keeps status, heartbeat and counts current. The 137 thesis chunks become runs of kind articles (legacy_chunk). Closes G-05 (no run record).';
COMMENT ON COLUMN ops.runs.run_id        IS 'Database id of the run; every row a run writes carries it.';
COMMENT ON COLUMN ops.runs.kind          IS 'links, articles, cleaning, discovery (Phase 1), import, reparse (offline parser repair), paperboy_fallback, raw_fetch, parser_check, paywall_setup, backup, maintenance, test.';
COMMENT ON COLUMN ops.runs.status        IS 'queued -> running -> done | failed | crashed; queued or running -> cancelled. Final states never change again (guard in 007).';
COMMENT ON COLUMN ops.runs.label         IS 'Short human label shown in the dashboard.';
COMMENT ON COLUMN ops.runs.window_from   IS 'First day of the date window (links and articles runs), Europe/Berlin calendar date.';
COMMENT ON COLUMN ops.runs.window_to     IS 'Last day of the date window, inclusive.';
COMMENT ON COLUMN ops.runs.outlets       IS 'Domains the run was asked to work on; NULL = all active outlets.';
COMMENT ON COLUMN ops.runs.parameters    IS 'All other settings as JSON: chunk size, aggressiveness level (A-17), sleep timer (A-15), Wayback window, include_parse_failures, ...';
COMMENT ON COLUMN ops.runs.git_commit    IS 'Git commit of the code that ran.';
COMMENT ON COLUMN ops.runs.git_dirty     IS 'True if the working tree had uncommitted changes.';
COMMENT ON COLUMN ops.runs.config_sha256 IS 'sha256 of every config/ file at the start, as {"path": "sha256"}.';
COMMENT ON COLUMN ops.runs.host          IS 'Machine the run ran on.';
COMMENT ON COLUMN ops.runs.pid           IS 'Process id of the job (to detect a dead process).';
COMMENT ON COLUMN ops.runs.r_version     IS 'R version of the job.';
COMMENT ON COLUMN ops.runs.started_by    IS 'dashboard, terminal, schedule, import or test.';
COMMENT ON COLUMN ops.runs.parent_run_id IS 'Run this one belongs to (e.g. a retry pass started by a links run).';
COMMENT ON COLUMN ops.runs.buffer_path   IS 'Local SQLite buffer of the run (data/spool/<run_id>.sqlite).';
COMMENT ON COLUMN ops.runs.created_at    IS 'When the run was created (queued).';
COMMENT ON COLUMN ops.runs.started_at    IS 'When the job started working.';
COMMENT ON COLUMN ops.runs.heartbeat_at  IS 'Last sign of life from the job; the dashboard raises an alert when it stops.';
COMMENT ON COLUMN ops.runs.finished_at   IS 'When the run ended (any final status).';
COMMENT ON COLUMN ops.runs.progress      IS 'Live progress as JSON (e.g. {"done": 412, "total": 1000}).';
COMMENT ON COLUMN ops.runs.counts        IS 'Final counts as JSON, including the buffer-vs-database reconciliation (CORE-2 step 5).';
COMMENT ON COLUMN ops.runs.error_message IS 'Why the run failed or crashed (required then).';
COMMENT ON COLUMN ops.runs.legacy_chunk  IS 'Thesis chunk name (chunk_001 ... chunk_137) for imported runs.';
COMMENT ON COLUMN ops.runs.notes         IS 'Free notes.';
COMMENT ON COLUMN ops.runs.updated_at    IS 'When the row was last changed.';

CREATE TRIGGER runs_set_updated_at BEFORE UPDATE ON ops.runs
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();

-- ---------------------------------------------------------------------------
-- ops.overrides
-- ---------------------------------------------------------------------------
CREATE TABLE ops.overrides (
  override_id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  at          timestamptz NOT NULL DEFAULT now(),
  db_user     text NOT NULL DEFAULT current_user,
  table_name  text NOT NULL,
  operation   text NOT NULL,
  reason      text NOT NULL,
  old_row     jsonb,
  new_row     jsonb,
  CONSTRAINT overrides_operation_valid CHECK (operation IN ('DELETE', 'TRUNCATE', 'UPDATE', 'STATUS_DOWNGRADE', 'RUN_REOPEN')),
  CONSTRAINT overrides_reason_not_empty CHECK (btrim(reason) <> '')
);
CREATE INDEX overrides_at_idx ON ops.overrides (at);
COMMENT ON TABLE  ops.overrides IS 'Written automatically by the guards in 007_guards.sql whenever a deliberate tool passes one (db_with_override() in core/db.R): a deleted or changed protected row, a lowered link status, a reopened run. Deleted rows are kept here in full, so they can be restored.';
COMMENT ON COLUMN ops.overrides.override_id IS 'Database id.';
COMMENT ON COLUMN ops.overrides.at          IS 'When the override happened.';
COMMENT ON COLUMN ops.overrides.db_user     IS 'Database login that did it.';
COMMENT ON COLUMN ops.overrides.table_name  IS 'schema.table that was affected.';
COMMENT ON COLUMN ops.overrides.operation   IS 'DELETE, TRUNCATE, UPDATE (of protected content), STATUS_DOWNGRADE (link status lowered), RUN_REOPEN (final run status changed).';
COMMENT ON COLUMN ops.overrides.reason      IS 'The reason given to db_with_override().';
COMMENT ON COLUMN ops.overrides.old_row     IS 'The row before the change (full row for DELETE).';
COMMENT ON COLUMN ops.overrides.new_row     IS 'The row after the change (UPDATE, STATUS_DOWNGRADE, RUN_REOPEN).';

-- ---------------------------------------------------------------------------
-- ops.run_events
-- ---------------------------------------------------------------------------
CREATE TABLE ops.run_events (
  event_id   bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  run_id     bigint NOT NULL REFERENCES ops.runs,
  local_seq  bigint,
  at         timestamptz NOT NULL,
  level      text NOT NULL DEFAULT 'info',
  kind       text NOT NULL,
  outlet_id  bigint REFERENCES config.outlets,
  message    text NOT NULL,
  details    jsonb,
  created_at timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT run_events_level_valid CHECK (level IN ('debug', 'info', 'warning', 'error')),
  CONSTRAINT run_events_kind_format CHECK (kind ~ '^[a-z][a-z0-9_]*$'),
  UNIQUE (run_id, local_seq)
);
CREATE INDEX run_events_run_idx ON ops.run_events (run_id, at);
COMMENT ON TABLE  ops.run_events IS 'Notable events of a run, the persistent version of the old console messages: chunk start, checkpoint, outlet blocked for the chunk (A-19), early stop (A-21), database unreachable, VPN changed, ... Read in the morning to see what happened overnight.';
COMMENT ON COLUMN ops.run_events.event_id   IS 'Database id.';
COMMENT ON COLUMN ops.run_events.run_id     IS 'Run the event belongs to.';
COMMENT ON COLUMN ops.run_events.local_seq  IS 'Row number in the run''s local buffer; (run_id, local_seq) makes re-uploads idempotent. NULL for events written directly.';
COMMENT ON COLUMN ops.run_events.at         IS 'When the event happened.';
COMMENT ON COLUMN ops.run_events.level      IS 'debug, info, warning, error.';
COMMENT ON COLUMN ops.run_events.kind       IS 'Event type in snake_case, e.g. chunk_start, checkpoint, outlet_blocked, early_stop, db_unreachable (open vocabulary).';
COMMENT ON COLUMN ops.run_events.outlet_id  IS 'Outlet concerned, if any.';
COMMENT ON COLUMN ops.run_events.message    IS 'Human-readable message.';
COMMENT ON COLUMN ops.run_events.details    IS 'Extra data as JSON.';
COMMENT ON COLUMN ops.run_events.created_at IS 'When the row reached the database.';

-- ---------------------------------------------------------------------------
-- ops.identities
-- ---------------------------------------------------------------------------
CREATE TABLE ops.identities (
  identity_id       bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  ip_address        inet NOT NULL UNIQUE,
  kind              text NOT NULL DEFAULT 'unknown',
  provider          text,
  country           text,
  first_seen_at     timestamptz NOT NULL,
  last_seen_at      timestamptz NOT NULL,
  legacy_vpn_log_id integer,
  notes             text,
  created_at        timestamptz NOT NULL DEFAULT now(),
  updated_at        timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT identities_kind_valid CHECK (kind IN ('vpn', 'home', 'unknown')),
  CONSTRAINT identities_country CHECK (country IS NULL OR country ~ '^[A-Z]{2}$'),
  CONSTRAINT identities_seen_order CHECK (last_seen_at >= first_seen_at)
);
COMMENT ON TABLE  ops.identities IS 'Every public IP address the scraper has used or seen (old 03_vpn_log.rds, 56 IPs; A-06, A-07). How often each was used, and which outlets blocked it, come from views over ops.requests and ops.blocks, so the numbers can never drift (the old total_requests and blocked_by_domain were never filled, G-03).';
COMMENT ON COLUMN ops.identities.identity_id       IS 'Database id.';
COMMENT ON COLUMN ops.identities.ip_address        IS 'Public IP address as seen by the lookup service.';
COMMENT ON COLUMN ops.identities.kind              IS 'vpn = a VPN exit; home = the home network (requests from it are refused); unknown.';
COMMENT ON COLUMN ops.identities.provider          IS 'VPN provider or network, if known.';
COMMENT ON COLUMN ops.identities.country           IS 'Country of the exit (ISO 3166 alpha-2), if known.';
COMMENT ON COLUMN ops.identities.first_seen_at     IS 'First time this IP was seen.';
COMMENT ON COLUMN ops.identities.last_seen_at      IS 'Last time this IP was seen.';
COMMENT ON COLUMN ops.identities.legacy_vpn_log_id IS 'id in the thesis 03_vpn_log.rds.';
COMMENT ON COLUMN ops.identities.notes             IS 'Free notes.';
COMMENT ON COLUMN ops.identities.created_at        IS 'When the row was created.';
COMMENT ON COLUMN ops.identities.updated_at        IS 'When the row was last changed.';

CREATE TRIGGER identities_set_updated_at BEFORE UPDATE ON ops.identities
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();

-- ---------------------------------------------------------------------------
-- ops.identity_checks
-- ---------------------------------------------------------------------------
CREATE TABLE ops.identity_checks (
  check_id    bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  run_id      bigint REFERENCES ops.runs,
  local_seq   bigint,
  checked_at  timestamptz NOT NULL,
  service     text NOT NULL,
  ip_address  inet,
  identity_id bigint REFERENCES ops.identities,
  result      text NOT NULL,
  latency_ms  integer,
  details     jsonb,
  created_at  timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT identity_checks_result_valid CHECK (result IN (
    'ok', 'refused_home', 'refused_lookup_failed', 'refused_changed', 'warn_recent_blocks')),
  CONSTRAINT identity_checks_ip_unless_failed CHECK ((result = 'refused_lookup_failed') = (ip_address IS NULL)),
  CONSTRAINT identity_checks_identity_if_ip CHECK (ip_address IS NULL OR identity_id IS NOT NULL),
  CONSTRAINT identity_checks_latency CHECK (latency_ms IS NULL OR latency_ms >= 0),
  UNIQUE (run_id, local_seq)
);
CREATE INDEX identity_checks_run_idx ON ops.identity_checks (run_id, checked_at);
CREATE INDEX identity_checks_identity_idx ON ops.identity_checks (identity_id);
COMMENT ON TABLE  ops.identity_checks IS 'Every public-IP lookup: before a run and before every chunk (the hard VPN gate, G-01/G-02). A refused check means no request is sent. Replaces the warning-only checks of old 03 and Q-16 (the retry-pass check compared the IP with itself).';
COMMENT ON COLUMN ops.identity_checks.check_id    IS 'Database id.';
COMMENT ON COLUMN ops.identity_checks.run_id      IS 'Run that made the check (NULL for a check from the dashboard before starting).';
COMMENT ON COLUMN ops.identity_checks.local_seq   IS 'Row number in the run''s local buffer (idempotent upload).';
COMMENT ON COLUMN ops.identity_checks.checked_at  IS 'When the lookup was made.';
COMMENT ON COLUMN ops.identity_checks.service     IS 'Lookup service used, e.g. https://ifconfig.me/ip.';
COMMENT ON COLUMN ops.identity_checks.ip_address  IS 'IP returned (NULL if the lookup failed).';
COMMENT ON COLUMN ops.identity_checks.identity_id IS 'Identity of that IP.';
COMMENT ON COLUMN ops.identity_checks.result      IS 'ok; refused_home (home network); refused_lookup_failed; refused_changed (IP changed during a run); warn_recent_blocks (the IP was recently blocked by an outlet of the run).';
COMMENT ON COLUMN ops.identity_checks.latency_ms  IS 'Duration of the lookup in milliseconds.';
COMMENT ON COLUMN ops.identity_checks.details     IS 'Extra data as JSON (e.g. the outlets that blocked this IP recently).';
COMMENT ON COLUMN ops.identity_checks.created_at  IS 'When the row reached the database.';

-- ---------------------------------------------------------------------------
-- ops.sessions
-- ---------------------------------------------------------------------------
CREATE TABLE ops.sessions (
  session_id                bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  run_id                    bigint NOT NULL REFERENCES ops.runs,
  outlet_id                 bigint NOT NULL REFERENCES config.outlets,
  slot                      smallint NOT NULL,
  user_agent_id             bigint NOT NULL REFERENCES config.user_agents,
  browser_type              text,
  is_mobile                 boolean,
  accept                    text,
  accept_language           text,
  accept_encoding           text,
  upgrade_insecure_requests boolean,
  homepage_referer          text,
  created_at                timestamptz NOT NULL,
  killed_at                 timestamptz,
  kill_reason               text,
  requests_made             integer NOT NULL DEFAULT 0,
  legacy_session_name       text,
  updated_at                timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT sessions_slot CHECK (slot BETWEEN 1 AND 50),
  CONSTRAINT sessions_browser_valid CHECK (browser_type IS NULL OR browser_type IN ('chrome', 'firefox', 'safari', 'edge')),
  CONSTRAINT sessions_killed_with_reason CHECK ((killed_at IS NULL) = (kill_reason IS NULL)),
  CONSTRAINT sessions_killed_after_created CHECK (killed_at IS NULL OR killed_at >= created_at),
  CONSTRAINT sessions_requests_made CHECK (requests_made >= 0),
  UNIQUE (run_id, outlet_id, slot)
);
CREATE INDEX sessions_outlet_idx ON ops.sessions (outlet_id);
COMMENT ON TABLE  ops.sessions IS 'One browser session per run x outlet x slot (old session pool: 10 per outlet, A-09). Holds the header profile the session sends (A-10) and when and why it was killed (session rotation, A-18). The cookie jar itself stays in memory (A-11).';
COMMENT ON COLUMN ops.sessions.session_id                IS 'Database id.';
COMMENT ON COLUMN ops.sessions.run_id                    IS 'Run the session belongs to.';
COMMENT ON COLUMN ops.sessions.outlet_id                 IS 'Outlet the session talks to.';
COMMENT ON COLUMN ops.sessions.slot                      IS 'Position in the outlet''s pool (1-10 in the old code): the order in which sessions are used after rotations.';
COMMENT ON COLUMN ops.sessions.user_agent_id             IS 'User agent of the session.';
COMMENT ON COLUMN ops.sessions.browser_type              IS 'Browser family derived from the UA: chrome, firefox, safari, edge.';
COMMENT ON COLUMN ops.sessions.is_mobile                 IS 'True for a mobile UA.';
COMMENT ON COLUMN ops.sessions.accept                    IS 'Accept header of the session (matched to the browser).';
COMMENT ON COLUMN ops.sessions.accept_language           IS 'Accept-Language header (German first).';
COMMENT ON COLUMN ops.sessions.accept_encoding           IS 'Accept-Encoding header (brotli for Chrome/Edge).';
COMMENT ON COLUMN ops.sessions.upgrade_insecure_requests IS 'Whether Upgrade-Insecure-Requests: 1 is sent (desktop Chrome/Safari/Edge).';
COMMENT ON COLUMN ops.sessions.homepage_referer          IS 'Same-site referer used on the session''s first request.';
COMMENT ON COLUMN ops.sessions.created_at                IS 'When the session was created.';
COMMENT ON COLUMN ops.sessions.killed_at                 IS 'When the session was killed (rotation after too many consecutive errors).';
COMMENT ON COLUMN ops.sessions.kill_reason               IS 'Error that killed it, e.g. network_error x20 (required if killed).';
COMMENT ON COLUMN ops.sessions.requests_made             IS 'Requests sent with this session.';
COMMENT ON COLUMN ops.sessions.legacy_session_name       IS 'Old session id from request_log.rds (session_<domain>_<nn>...).';
COMMENT ON COLUMN ops.sessions.updated_at                IS 'When the row was last changed.';

CREATE TRIGGER sessions_set_updated_at BEFORE UPDATE ON ops.sessions
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();

-- ---------------------------------------------------------------------------
-- ops.requests
-- ---------------------------------------------------------------------------
CREATE TABLE ops.requests (
  request_id            bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  run_id                bigint NOT NULL REFERENCES ops.runs,
  local_seq             bigint NOT NULL,
  stage                 text NOT NULL,
  method                text NOT NULL DEFAULT 'GET',
  url                   text NOT NULL,
  outlet_id             bigint REFERENCES config.outlets,
  link_id               bigint,
  node_id               bigint,
  session_id            bigint REFERENCES ops.sessions,
  identity_id           bigint REFERENCES ops.identities,
  user_agent_id         bigint REFERENCES config.user_agents,
  referer               text,
  connection            text,
  sec_fetch_site        text,
  is_first_request      boolean,
  session_request_count integer,
  aggressiveness_level  smallint,
  requested_at          timestamptz NOT NULL,
  status_code           smallint,
  outcome               text NOT NULL,
  route                 text NOT NULL,
  block_category        text,
  action_taken          text,
  error_message         text,
  total_ms              integer,
  dns_ms                integer,
  connect_ms            integer,
  response_bytes        bigint,
  content_type          text,
  server                text,
  server_date           timestamptz,
  retry_after           text,
  redirect_count        smallint,
  final_url             text,
  response_headers      jsonb,
  response_snippet      text,
  legacy_chunk          text,
  legacy_request_id     integer,
  legacy_response_id    integer,
  created_at            timestamptz NOT NULL DEFAULT now(),
  UNIQUE (run_id, local_seq),
  CONSTRAINT requests_stage_valid CHECK (stage IN (
    'links', 'articles', 'discovery', 'paywall_setup', 'paperboy_fallback', 'raw_fetch', 'other')),
  CONSTRAINT requests_method_valid CHECK (method IN ('GET', 'HEAD')),
  CONSTRAINT requests_url CHECK (public.is_http_url(url)),
  CONSTRAINT requests_connection_valid CHECK (connection IS NULL OR connection IN ('keep-alive', 'close')),
  CONSTRAINT requests_aggressiveness CHECK (aggressiveness_level IS NULL OR aggressiveness_level BETWEEN 1 AND 5),
  CONSTRAINT requests_status_code CHECK (status_code IS NULL OR status_code BETWEEN 100 AND 599),
  CONSTRAINT requests_outcome_valid CHECK (
       outcome IN ('valid', 'network_error', 'invalid_response', 'bot_detected',
                   'empty_html_content', 'html_parse_failed',
                   'paywalled_content_or_missing_fields', 'parsing_failed_no_paywall',
                   'xml_parse_error', 'unsupported_root_tag', 'not_xml', 'fallback_failed',
                   'legacy_non_200')
    OR outcome ~ '^http_error_[1-5][0-9]{2}$'),
  CONSTRAINT requests_route_valid CHECK (route IN ('article', 'error', 'parse_failure', 'retry', 'crawl', 'none')),
  -- The routing table of the old code (07 + 06, A-25, A-30), enforced for the articles stage.
  CONSTRAINT requests_articles_routing CHECK (stage <> 'articles' OR
       (outcome = 'valid' AND route = 'article')
    OR (outcome = 'parsing_failed_no_paywall' AND route = 'parse_failure')
    OR (outcome IN ('http_error_404', 'http_error_410', 'empty_html_content', 'html_parse_failed',
                    'paywalled_content_or_missing_fields') AND route = 'error')
    OR (outcome IN ('network_error', 'invalid_response', 'bot_detected', 'legacy_non_200') AND route = 'retry')
    OR (outcome ~ '^http_error_[1-5][0-9]{2}$' AND outcome NOT IN ('http_error_404', 'http_error_410') AND route = 'retry')),
  CONSTRAINT requests_http_error_matches_status CHECK (
    CASE WHEN outcome ~ '^http_error_[1-5][0-9]{2}$'
         THEN status_code IS NOT DISTINCT FROM substring(outcome FROM 12)::smallint
         ELSE true END),
  CONSTRAINT requests_network_error_no_status CHECK (outcome <> 'network_error' OR status_code IS NULL),
  CONSTRAINT requests_parsed_means_200 CHECK (
    outcome NOT IN ('valid', 'bot_detected', 'empty_html_content', 'html_parse_failed',
                    'paywalled_content_or_missing_fields', 'parsing_failed_no_paywall')
    OR stage <> 'articles' OR status_code IS NOT DISTINCT FROM 200),
  CONSTRAINT requests_article_needs_link CHECK (stage <> 'articles' OR link_id IS NOT NULL),
  -- The block classification of old Phase 2 (L-23), enforced.
  CONSTRAINT requests_block_category_valid CHECK (block_category IS NULL OR
       (block_category = 'hard_block_indication' AND (status_code IS NULL OR status_code IN (401, 403, 407)))
    OR (block_category = 'soft_block_indication' AND status_code IS NOT NULL AND status_code IN (406, 408, 429, 503))
    OR (block_category = 'other_error' AND status_code IS NOT NULL
        AND status_code NOT IN (200, 401, 403, 407, 406, 408, 429, 503))),
  CONSTRAINT requests_action_valid CHECK (action_taken IS NULL OR action_taken IN ('logged', 'soft_block_handling', 'hard_block')),
  CONSTRAINT requests_timings CHECK ((total_ms IS NULL OR total_ms >= 0) AND (dns_ms IS NULL OR dns_ms >= 0)
                                     AND (connect_ms IS NULL OR connect_ms >= 0)),
  CONSTRAINT requests_bytes CHECK (response_bytes IS NULL OR response_bytes >= 0),
  CONSTRAINT requests_details_only_non_200 CHECK (
    status_code IS DISTINCT FROM 200 OR (response_headers IS NULL AND response_snippet IS NULL)),
  CONSTRAINT requests_snippet_length CHECK (response_snippet IS NULL OR char_length(response_snippet) <= 2000),
  CONSTRAINT requests_legacy_chunk CHECK (legacy_chunk IS NULL OR legacy_chunk ~ '^chunk_[0-9]{3}$')
);
CREATE INDEX requests_link_idx ON ops.requests (link_id) WHERE link_id IS NOT NULL;
CREATE INDEX requests_node_idx ON ops.requests (node_id) WHERE node_id IS NOT NULL;
CREATE INDEX requests_outlet_time_idx ON ops.requests (outlet_id, requested_at);
CREATE INDEX requests_identity_outlet_time_idx ON ops.requests (identity_id, outlet_id, requested_at);
CREATE INDEX requests_session_idx ON ops.requests (session_id) WHERE session_id IS NOT NULL;
COMMENT ON TABLE  ops.requests IS 'One row per HTTP attempt of any stage, request and response together, with the final routing decision. Replaces request_log.rds + response_log.rds + the Phase 2 response logs (A-22, A-23, A-33, L-23). Ids are generated by the database, so they are unique (old ids repeated, Q-24). Constraints enforce the old routing table (A-25, A-30) and block classification (L-23). The fastest-growing table.';
COMMENT ON COLUMN ops.requests.request_id            IS 'Database id, globally unique.';
COMMENT ON COLUMN ops.requests.run_id                IS 'Run that sent the request.';
COMMENT ON COLUMN ops.requests.local_seq             IS 'Row number in the run''s local buffer (or in the imported file); (run_id, local_seq) makes re-uploads idempotent.';
COMMENT ON COLUMN ops.requests.stage                 IS 'links (sitemaps, Wayback), articles, discovery (Phase 1 robots/sitemaps), paywall_setup, paperboy_fallback, raw_fetch, other.';
COMMENT ON COLUMN ops.requests.method                IS 'GET or HEAD.';
COMMENT ON COLUMN ops.requests.url                   IS 'URL requested.';
COMMENT ON COLUMN ops.requests.outlet_id             IS 'Outlet concerned (also for Wayback requests about its sitemap).';
COMMENT ON COLUMN ops.requests.link_id               IS 'Link fetched (articles stage; required there).';
COMMENT ON COLUMN ops.requests.node_id               IS 'Sitemap node fetched (links stage).';
COMMENT ON COLUMN ops.requests.session_id            IS 'Browser session used (articles stage).';
COMMENT ON COLUMN ops.requests.identity_id           IS 'Public IP the request went out from, measured by the latest identity check (fixes Q-25: the old log copied the start-of-run IP).';
COMMENT ON COLUMN ops.requests.user_agent_id         IS 'User agent sent.';
COMMENT ON COLUMN ops.requests.referer               IS 'Referer sent (homepage on a session''s first request, else another URL of the same outlet or the homepage, A-10).';
COMMENT ON COLUMN ops.requests.connection            IS 'Connection header sent: keep-alive, or close (5 % of requests).';
COMMENT ON COLUMN ops.requests.sec_fetch_site        IS 'Sec-Fetch-Site header sent.';
COMMENT ON COLUMN ops.requests.is_first_request      IS 'True for the first request of a session.';
COMMENT ON COLUMN ops.requests.session_request_count IS 'Number of this request within its session.';
COMMENT ON COLUMN ops.requests.aggressiveness_level  IS 'Aggressiveness level 1-5 of the run (A-17).';
COMMENT ON COLUMN ops.requests.requested_at          IS 'When the request was sent: the time of access.';
COMMENT ON COLUMN ops.requests.status_code           IS 'HTTP status (NULL if no response).';
COMMENT ON COLUMN ops.requests.outcome               IS 'Result label (old response_analysis): valid, network_error, invalid_response, bot_detected, empty_html_content, html_parse_failed, paywalled_content_or_missing_fields, parsing_failed_no_paywall, http_error_<code>; links stage also xml_parse_error, unsupported_root_tag, not_xml; legacy_non_200 for an old label without a code (Q-40).';
COMMENT ON COLUMN ops.requests.route                 IS 'Where the result went: article, error (never retried), parse_failure (HTML kept), retry (comes back in a later chunk), crawl (sitemap processed), none.';
COMMENT ON COLUMN ops.requests.block_category        IS 'Links stage: hard_block_indication (no response, 401/403/407), soft_block_indication (406/408/429/503), other_error (L-23).';
COMMENT ON COLUMN ops.requests.action_taken          IS 'Links stage: logged, soft_block_handling (slow mode after >10 soft blocks, L-22), hard_block (>10 hard/other errors).';
COMMENT ON COLUMN ops.requests.error_message         IS 'Transport error text (DNS, connection, TLS, timeout).';
COMMENT ON COLUMN ops.requests.total_ms              IS 'Total duration in milliseconds.';
COMMENT ON COLUMN ops.requests.dns_ms                IS 'DNS lookup time in milliseconds.';
COMMENT ON COLUMN ops.requests.connect_ms            IS 'Connect time in milliseconds.';
COMMENT ON COLUMN ops.requests.response_bytes        IS 'Size of the response body in bytes.';
COMMENT ON COLUMN ops.requests.content_type          IS 'Content-Type of the response.';
COMMENT ON COLUMN ops.requests.server                IS 'Server header of the response.';
COMMENT ON COLUMN ops.requests.server_date           IS 'Date header of the response.';
COMMENT ON COLUMN ops.requests.retry_after           IS 'Retry-After header as sent (seconds or a date).';
COMMENT ON COLUMN ops.requests.redirect_count        IS 'Number of redirects followed.';
COMMENT ON COLUMN ops.requests.final_url             IS 'URL after redirects, if different.';
COMMENT ON COLUMN ops.requests.response_headers      IS 'All response headers as JSON; only for non-200 responses (size).';
COMMENT ON COLUMN ops.requests.response_snippet      IS 'First 2,000 characters of the body; only for non-200 responses (L-23).';
COMMENT ON COLUMN ops.requests.legacy_chunk          IS 'Thesis chunk (from_chunk) for imported rows.';
COMMENT ON COLUMN ops.requests.legacy_request_id     IS 'Old request_id (not unique, Q-24; traceability only).';
COMMENT ON COLUMN ops.requests.legacy_response_id    IS 'Old response_id (not unique, Q-24; traceability only).';
COMMENT ON COLUMN ops.requests.created_at            IS 'When the row reached the database.';

-- ---------------------------------------------------------------------------
-- ops.raw_files
-- ---------------------------------------------------------------------------
CREATE TABLE ops.raw_files (
  file_id        bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  kind           text NOT NULL,
  run_id         bigint NOT NULL REFERENCES ops.runs,
  request_id     bigint REFERENCES ops.requests,
  rel_path       text NOT NULL UNIQUE,
  sha256         text NOT NULL UNIQUE,
  bytes          bigint NOT NULL,
  stored_bytes   bigint,
  compression    text NOT NULL DEFAULT 'gzip',
  storage        text NOT NULL DEFAULT 'local',
  created_at     timestamptz NOT NULL DEFAULT now(),
  removed_at     timestamptz,
  removed_reason text,
  CONSTRAINT raw_files_kind_valid CHECK (kind IN ('article_html', 'urlset_xml', 'paywall_sample', 'robots_txt')),
  CONSTRAINT raw_files_rel_path CHECK (rel_path !~ '^/' AND rel_path !~ '[.][.]' AND btrim(rel_path) <> ''),
  CONSTRAINT raw_files_sha256 CHECK (public.is_sha256(sha256)),
  CONSTRAINT raw_files_bytes CHECK (bytes >= 0 AND (stored_bytes IS NULL OR stored_bytes >= 0)),
  CONSTRAINT raw_files_compression_valid CHECK (compression IN ('gzip', 'none')),
  CONSTRAINT raw_files_storage_valid CHECK (storage IN ('local', 'storage_box')),
  CONSTRAINT raw_files_removed_with_reason CHECK ((removed_at IS NULL) = (removed_reason IS NULL))
);
CREATE INDEX raw_files_request_idx ON ops.raw_files (request_id);
COMMENT ON TABLE  ops.raw_files IS 'Pointer to a raw file kept outside the database (raw HTML stays out of the database, database_settings section 4): HTML of parse failures (A-32), urlset XML (L-36), paywall sample pages (A-51). Identical content is stored once (unique sha256). How much HTML is kept is ARCH-3.';
COMMENT ON COLUMN ops.raw_files.file_id        IS 'Database id.';
COMMENT ON COLUMN ops.raw_files.kind           IS 'article_html, urlset_xml, paywall_sample, robots_txt.';
COMMENT ON COLUMN ops.raw_files.run_id         IS 'Run that stored the file.';
COMMENT ON COLUMN ops.raw_files.request_id     IS 'Request whose response this is (first one, if several returned identical content).';
COMMENT ON COLUMN ops.raw_files.rel_path       IS 'Path relative to the raw-file root (default <project>/data/raw/); never absolute.';
COMMENT ON COLUMN ops.raw_files.sha256         IS 'sha256 of the uncompressed content; unique.';
COMMENT ON COLUMN ops.raw_files.bytes          IS 'Size of the uncompressed content in bytes.';
COMMENT ON COLUMN ops.raw_files.stored_bytes   IS 'Size on disk after compression.';
COMMENT ON COLUMN ops.raw_files.compression    IS 'gzip or none.';
COMMENT ON COLUMN ops.raw_files.storage        IS 'local (this machine) or storage_box (remote file storage, later).';
COMMENT ON COLUMN ops.raw_files.created_at     IS 'When the file was stored.';
COMMENT ON COLUMN ops.raw_files.removed_at     IS 'When the file was deleted from disk (retention); the row stays.';
COMMENT ON COLUMN ops.raw_files.removed_reason IS 'Why it was deleted (required if removed).';

-- ---------------------------------------------------------------------------
-- ops.blocks
-- ---------------------------------------------------------------------------
CREATE TABLE ops.blocks (
  block_id         bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  run_id           bigint NOT NULL REFERENCES ops.runs,
  local_seq        bigint,
  outlet_id        bigint NOT NULL REFERENCES config.outlets,
  identity_id      bigint REFERENCES ops.identities,
  session_id       bigint REFERENCES ops.sessions,
  detected_at      timestamptz NOT NULL,
  kind             text NOT NULL,
  evidence         jsonb NOT NULL DEFAULT '{}'::jsonb,
  first_request_id bigint REFERENCES ops.requests,
  last_request_id  bigint REFERENCES ops.requests,
  created_at       timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT blocks_kind_valid CHECK (kind IN (
    'http_403', 'http_429', 'bot_page', 'network_errors', 'session_killed', 'outlet_stopped',
    'sessions_exhausted', 'soft_block_mode', 'hard_block')),
  CONSTRAINT blocks_evidence_object CHECK (jsonb_typeof(evidence) = 'object'),
  UNIQUE (run_id, local_seq)
);
CREATE INDEX blocks_outlet_identity_idx ON ops.blocks (outlet_id, identity_id, detected_at);
CREATE INDEX blocks_identity_idx ON ops.blocks (identity_id, detected_at);
COMMENT ON TABLE  ops.blocks IS 'Every detected block: which outlet blocked which identity (VPN IP), when, and with what evidence (G-03, CORE-6). Written when a session is killed (A-18), an outlet is stopped for the chunk (A-19) or all sessions are exhausted, and in the links stage when slow mode or hard-block handling starts (L-22, L-23). Answers "was this IP blocked by this outlet recently?".';
COMMENT ON COLUMN ops.blocks.block_id         IS 'Database id.';
COMMENT ON COLUMN ops.blocks.run_id           IS 'Run in which the block was detected.';
COMMENT ON COLUMN ops.blocks.local_seq        IS 'Row number in the run''s local buffer (idempotent upload).';
COMMENT ON COLUMN ops.blocks.outlet_id        IS 'Outlet that blocked.';
COMMENT ON COLUMN ops.blocks.identity_id      IS 'Identity (IP) that was blocked.';
COMMENT ON COLUMN ops.blocks.session_id       IS 'Session concerned, if one.';
COMMENT ON COLUMN ops.blocks.detected_at      IS 'When the block was detected.';
COMMENT ON COLUMN ops.blocks.kind             IS 'http_403, http_429, bot_page, network_errors, session_killed, outlet_stopped (kill limit reached), sessions_exhausted, soft_block_mode, hard_block.';
COMMENT ON COLUMN ops.blocks.evidence         IS 'Evidence as JSON: consecutive errors, last reason, aggressiveness level, sample request ids, ...';
COMMENT ON COLUMN ops.blocks.first_request_id IS 'First request of the error run that led to the block.';
COMMENT ON COLUMN ops.blocks.last_request_id  IS 'Request at which the block was declared.';
COMMENT ON COLUMN ops.blocks.created_at       IS 'When the row reached the database.';

-- ---------------------------------------------------------------------------
-- ops.run_links (the chunk)
-- ---------------------------------------------------------------------------
CREATE TABLE ops.run_links (
  run_id        bigint NOT NULL REFERENCES ops.runs,
  link_id       bigint NOT NULL,
  position      integer NOT NULL,
  claimed_at    timestamptz NOT NULL DEFAULT now(),
  released_at   timestamptz,
  result_status text,
  PRIMARY KEY (run_id, link_id),
  UNIQUE (run_id, position),
  CONSTRAINT run_links_position CHECK (position >= 1),
  CONSTRAINT run_links_release_order CHECK (released_at IS NULL OR released_at >= claimed_at),
  CONSTRAINT run_links_result_valid CHECK (result_status IS NULL OR result_status IN (
    'pending', 'retry', 'error', 'parse_failure', 'done', 'skipped')),
  CONSTRAINT run_links_result_when_released CHECK (result_status IS NULL OR released_at IS NOT NULL)
);
-- A link can be claimed by only one unfinished run at a time (CORE-3).
CREATE UNIQUE INDEX run_links_one_open_claim ON ops.run_links (link_id) WHERE released_at IS NULL;
CREATE INDEX run_links_link_idx ON ops.run_links (link_id);
COMMENT ON TABLE  ops.run_links IS 'The chunk of an articles run: the links it claimed, in round-robin order (old chunk_NNN.rds, A-12...A-14). While released_at is NULL the link is claimed, and a unique index guarantees that no second run can claim it (CORE-3). A link skipped because its outlet was blocked is released untouched (result skipped, A-20).';
COMMENT ON COLUMN ops.run_links.run_id        IS 'Run that claimed the link.';
COMMENT ON COLUMN ops.run_links.link_id       IS 'Link claimed.';
COMMENT ON COLUMN ops.run_links.position      IS 'Position in the chunk: the order of requests (proportional per outlet, round-robin interleaved, A-13).';
COMMENT ON COLUMN ops.run_links.claimed_at    IS 'When the link was claimed.';
COMMENT ON COLUMN ops.run_links.released_at   IS 'When the claim ended (run finished, crashed run recovered). NULL = still claimed.';
COMMENT ON COLUMN ops.run_links.result_status IS 'Link status at release, or skipped if the link was not requested.';

-- ---------------------------------------------------------------------------
-- ops.alerts
-- ---------------------------------------------------------------------------
CREATE TABLE ops.alerts (
  alert_id        bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  rule            text NOT NULL,
  severity        text NOT NULL DEFAULT 'warning',
  outlet_id       bigint REFERENCES config.outlets,
  run_id          bigint REFERENCES ops.runs,
  identity_id     bigint REFERENCES ops.identities,
  raised_at       timestamptz NOT NULL DEFAULT now(),
  details         jsonb,
  acknowledged_at timestamptz,
  resolved_at     timestamptz,
  CONSTRAINT alerts_rule_format CHECK (rule ~ '^[a-z][a-z0-9_]*$'),
  CONSTRAINT alerts_severity_valid CHECK (severity IN ('info', 'warning', 'error')),
  CONSTRAINT alerts_ack_order CHECK (acknowledged_at IS NULL OR acknowledged_at >= raised_at),
  CONSTRAINT alerts_resolve_order CHECK (resolved_at IS NULL OR resolved_at >= raised_at)
);
-- One open alert per rule and subject.
CREATE UNIQUE INDEX alerts_one_open ON ops.alerts (rule, COALESCE(outlet_id, 0), COALESCE(identity_id, 0), COALESCE(run_id, 0))
  WHERE resolved_at IS NULL;
COMMENT ON TABLE  ops.alerts IS 'Alerts that were raised (APP-5). The rules themselves are views in the dashboard schema; this table records when each alert was raised, acknowledged and resolved.';
COMMENT ON COLUMN ops.alerts.alert_id        IS 'Database id.';
COMMENT ON COLUMN ops.alerts.rule            IS 'Name of the alert rule (the dashboard view), e.g. error_rate_above_baseline, parse_failure_jump, no_new_links, heartbeat_stopped.';
COMMENT ON COLUMN ops.alerts.severity        IS 'info, warning, error.';
COMMENT ON COLUMN ops.alerts.outlet_id       IS 'Outlet concerned, if any.';
COMMENT ON COLUMN ops.alerts.run_id          IS 'Run concerned, if any.';
COMMENT ON COLUMN ops.alerts.identity_id     IS 'Identity concerned, if any.';
COMMENT ON COLUMN ops.alerts.raised_at       IS 'When the alert was raised.';
COMMENT ON COLUMN ops.alerts.details         IS 'Numbers behind the alert as JSON.';
COMMENT ON COLUMN ops.alerts.acknowledged_at IS 'When it was seen in the dashboard.';
COMMENT ON COLUMN ops.alerts.resolved_at     IS 'When it was resolved; NULL = open.';

-- ---------------------------------------------------------------------------
-- ops.parser_checks
-- ---------------------------------------------------------------------------
CREATE TABLE ops.parser_checks (
  check_id        bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  run_id          bigint NOT NULL REFERENCES ops.runs,
  outlet_id       bigint NOT NULL REFERENCES config.outlets,
  checked_at      timestamptz NOT NULL,
  our_sha256      text,
  upstream_repo   text,
  upstream_commit text,
  upstream_file   text,
  upstream_sha256 text,
  status          text NOT NULL,
  notes           text,
  created_at      timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT parser_checks_status_valid CHECK (status IN (
    'up_to_date', 'changed_upstream', 'custom', 'custom_and_changed_upstream', 'missing_upstream')),
  CONSTRAINT parser_checks_sha CHECK ((our_sha256 IS NULL OR public.is_sha256(our_sha256))
                                      AND (upstream_sha256 IS NULL OR public.is_sha256(upstream_sha256))),
  UNIQUE (run_id, outlet_id)
);
COMMENT ON TABLE  ops.parser_checks IS 'Result of the paperboy upstream check per outlet (ART-6, method in docs/context/paperboy_check_2026-12-05.md). Never changes a rule; adopting an upstream repair is a decision (ART-7).';
COMMENT ON COLUMN ops.parser_checks.check_id        IS 'Database id.';
COMMENT ON COLUMN ops.parser_checks.run_id          IS 'Parser-check run.';
COMMENT ON COLUMN ops.parser_checks.outlet_id       IS 'Outlet checked.';
COMMENT ON COLUMN ops.parser_checks.checked_at      IS 'When it was checked.';
COMMENT ON COLUMN ops.parser_checks.our_sha256      IS 'sha256 of our parser file (config/parsers/<clean_name>.R).';
COMMENT ON COLUMN ops.parser_checks.upstream_repo   IS 'Upstream repository, e.g. JBGruber/paperboy.';
COMMENT ON COLUMN ops.parser_checks.upstream_commit IS 'Upstream commit compared with.';
COMMENT ON COLUMN ops.parser_checks.upstream_file   IS 'Upstream deliver script.';
COMMENT ON COLUMN ops.parser_checks.upstream_sha256 IS 'sha256 of the extracted upstream parser body.';
COMMENT ON COLUMN ops.parser_checks.status          IS 'up_to_date, changed_upstream, custom, custom_and_changed_upstream, missing_upstream.';
COMMENT ON COLUMN ops.parser_checks.notes           IS 'What changed, in words.';
COMMENT ON COLUMN ops.parser_checks.created_at      IS 'When the row reached the database.';

-- ---------------------------------------------------------------------------
-- ops.upload_batches
-- ---------------------------------------------------------------------------
CREATE TABLE ops.upload_batches (
  run_id      bigint NOT NULL REFERENCES ops.runs,
  batch_no    integer NOT NULL,
  uploaded_at timestamptz NOT NULL DEFAULT now(),
  rows        jsonb NOT NULL,
  buffer_file text,
  PRIMARY KEY (run_id, batch_no),
  CONSTRAINT upload_batches_batch_no CHECK (batch_no >= 1),
  CONSTRAINT upload_batches_rows_object CHECK (jsonb_typeof(rows) = 'object')
);
COMMENT ON TABLE  ops.upload_batches IS 'Ledger of every batch uploaded from a run''s local buffer (CORE-2). With it the end of a run can compare the counts in the buffer and in the database. Replaces the old checkpoint every 1,000 URLs (A-36) and its non-atomic whole-file rewrites (Q-31).';
COMMENT ON COLUMN ops.upload_batches.run_id      IS 'Run whose buffer was uploaded.';
COMMENT ON COLUMN ops.upload_batches.batch_no    IS 'Batch number within the run (1, 2, ...).';
COMMENT ON COLUMN ops.upload_batches.uploaded_at IS 'When the batch transaction committed.';
COMMENT ON COLUMN ops.upload_batches.rows        IS 'Rows written per table, e.g. {"ops.requests": 300, "articles.articles": 241}.';
COMMENT ON COLUMN ops.upload_batches.buffer_file IS 'Buffer file the batch came from.';
