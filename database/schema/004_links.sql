-- =============================================================================
-- 004_links.sql: stage 1, the population (pipeline/1_links)
-- =============================================================================
-- links.links is the registry of every URL ever found in a sitemap and the
-- queue to stage 2 (decision 2026-12-05: every URL found, the window is chosen
-- per run with links.population()). link_sightings keeps the dates as each
-- crawl saw them. sitemap_crawls + sitemap_nodes keep the tree each crawl
-- walked with every decision (the audit of how the population was built, and
-- what a crashed crawl resumes from). sitemap_discovery is Phase 1.
-- =============================================================================

-- ---------------------------------------------------------------------------
-- Shared rules
-- ---------------------------------------------------------------------------

-- Precedence of link statuses (old de-duplication priority, A-38:
-- final_data > parse_error > error > retry, and never attempted last).
CREATE FUNCTION links.status_rank(status text) RETURNS integer
LANGUAGE sql IMMUTABLE STRICT PARALLEL SAFE AS $$
  SELECT CASE status
    WHEN 'pending'       THEN 0
    WHEN 'retry'         THEN 1
    WHEN 'error'         THEN 2
    WHEN 'parse_failure' THEN 3
    WHEN 'done'          THEN 4
  END
$$;
COMMENT ON FUNCTION links.status_rank(text) IS
  'Rank of a link status: done 4 > parse_failure 3 > error 2 > retry 1 > pending 0 (old priority, A-38). A new outcome may only raise a link''s status.';

-- The one URL normalisation (Q-29): trim whitespace and strip one trailing
-- slash, as the old de-duplication did (A-38). Every URL stored in
-- links.links must already be normalised; the uploader calls this function.
CREATE FUNCTION links.normalize_url(url text) RETURNS text
LANGUAGE sql IMMUTABLE STRICT PARALLEL SAFE AS $$
  SELECT regexp_replace(btrim(url), '/$', '')
$$;
COMMENT ON FUNCTION links.normalize_url(text) IS
  'The single URL normalisation: trim whitespace, strip one trailing slash (old rule of func_09_clean_dupes, A-38; Q-29). links.links.url must equal normalize_url(url).';

-- ---------------------------------------------------------------------------
-- links.links
-- ---------------------------------------------------------------------------
CREATE TABLE links.links (
  link_id           bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  url               text NOT NULL UNIQUE,
  outlet_id         bigint NOT NULL REFERENCES config.outlets,
  status            text NOT NULL DEFAULT 'pending',
  status_reason     text,
  attempts          integer NOT NULL DEFAULT 0,
  last_attempt_at   timestamptz,
  last_request_id   bigint REFERENCES ops.requests,
  first_seen_run_id bigint NOT NULL REFERENCES ops.runs,
  first_seen_at     timestamptz NOT NULL,
  last_seen_run_id  bigint NOT NULL REFERENCES ops.runs,
  last_seen_at      timestamptz NOT NULL,
  publication_date  date,
  lastmod_first     date,
  lastmod_latest    date,
  legacy_input_id   integer UNIQUE,
  created_at        timestamptz NOT NULL DEFAULT now(),
  updated_at        timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT links_url_format CHECK (public.is_http_url(url)),
  CONSTRAINT links_url_normalised CHECK (url = links.normalize_url(url)),
  CONSTRAINT links_status_valid CHECK (status IN ('pending', 'retry', 'error', 'parse_failure', 'done')),
  CONSTRAINT links_attempts CHECK (attempts >= 0),
  CONSTRAINT links_attempted_unless_pending CHECK (status = 'pending' OR attempts > 0),
  CONSTRAINT links_reason_unless_pending CHECK (status = 'pending' OR status_reason IS NOT NULL),
  CONSTRAINT links_seen_order CHECK (last_seen_at >= first_seen_at)
);
CREATE INDEX links_outlet_status_idx ON links.links (outlet_id, status);
CREATE INDEX links_queue_idx ON links.links (outlet_id) WHERE status IN ('pending', 'retry');
CREATE INDEX links_last_request_idx ON links.links (last_request_id);
COMMENT ON TABLE  links.links IS 'One row per URL ever found in a sitemap: the master URL registry (G-09) and the queue between stage 1 and stage 2. Replaces input.rds and the all_links*.rds files. The status replaces the four old flags and can only rise (done > parse_failure > error > retry > pending, guard in 007), so it can never drift (A-38, A-40). Which links belong to a date window is decided by links.population().';
COMMENT ON COLUMN links.links.link_id           IS 'Database id; every article, failure and request points here.';
COMMENT ON COLUMN links.links.url               IS 'Normalised URL (links.normalize_url); unique, so a URL can never be stored twice.';
COMMENT ON COLUMN links.links.outlet_id         IS 'Outlet whose sitemap listed the URL.';
COMMENT ON COLUMN links.links.status            IS 'pending (never attempted), retry (network error, non-200 other than 404/410, bot page: comes back in a later chunk), error (404/410, empty or unparsable page, paywalled or missing fields: never retried), parse_failure (fetched, parser found no date and text; HTML kept), done (article stored, paywalled teasers included).';
COMMENT ON COLUMN links.links.status_reason     IS 'Outcome label of the attempt that set the status (e.g. http_error_404, bot_detected, valid).';
COMMENT ON COLUMN links.links.attempts          IS 'Number of requests sent for this link (the old code had no count, G-10).';
COMMENT ON COLUMN links.links.last_attempt_at   IS 'Time of the latest request.';
COMMENT ON COLUMN links.links.last_request_id   IS 'Latest request for this link (links the retry queue to the request log, A-34).';
COMMENT ON COLUMN links.links.first_seen_run_id IS 'Links run that first found the URL.';
COMMENT ON COLUMN links.links.first_seen_at     IS 'When the URL was first found.';
COMMENT ON COLUMN links.links.last_seen_run_id  IS 'Latest links run that found the URL.';
COMMENT ON COLUMN links.links.last_seen_at      IS 'When the URL was last found.';
COMMENT ON COLUMN links.links.publication_date  IS 'Latest news:publication_date seen in a sitemap (often missing: 0.5 % in the thesis).';
COMMENT ON COLUMN links.links.lastmod_first     IS 'lastmod date at the first sighting.';
COMMENT ON COLUMN links.links.lastmod_latest    IS 'lastmod date at the latest sighting.';
COMMENT ON COLUMN links.links.legacy_input_id   IS 'id in the thesis input.rds (stable id of old Phase 3, A-03).';
COMMENT ON COLUMN links.links.created_at        IS 'When the row was created.';
COMMENT ON COLUMN links.links.updated_at        IS 'When the row was last changed.';

CREATE TRIGGER links_set_updated_at BEFORE UPDATE ON links.links
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();

-- ---------------------------------------------------------------------------
-- links.sitemap_crawls
-- ---------------------------------------------------------------------------
CREATE TABLE links.sitemap_crawls (
  crawl_id              bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  run_id                bigint NOT NULL REFERENCES ops.runs,
  sitemap_id            bigint NOT NULL REFERENCES config.sitemaps,
  pass                  text NOT NULL DEFAULT 'main',
  status                text NOT NULL DEFAULT 'in_progress',
  processing_flag       text NOT NULL DEFAULT 'normal',
  request_count         integer NOT NULL DEFAULT 0,
  urlsets_kept          integer NOT NULL DEFAULT 0,
  iterations            integer NOT NULL DEFAULT 0,
  current_user_agent_id bigint REFERENCES config.user_agents,
  started_at            timestamptz NOT NULL,
  last_checked_at       timestamptz,
  finished_at           timestamptz,
  legacy_layer_1_url_id integer,
  legacy_domain_id      integer,
  created_at            timestamptz NOT NULL DEFAULT now(),
  updated_at            timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT sitemap_crawls_pass_valid CHECK (pass IN ('main', 'retry')),
  CONSTRAINT sitemap_crawls_status_valid CHECK (status IN (
    'in_progress', 'fully_processed', 'partially_processed_and_moved_to_retry', 'total_error', 'excluded_at_input')),
  CONSTRAINT sitemap_crawls_flag_valid CHECK (processing_flag IN ('normal', 'softblock', 'retry')),
  CONSTRAINT sitemap_crawls_counts CHECK (request_count >= 0 AND urlsets_kept >= 0 AND iterations >= 0),
  CONSTRAINT sitemap_crawls_finished CHECK ((status = 'in_progress') = (finished_at IS NULL)),
  CONSTRAINT sitemap_crawls_time_order CHECK (finished_at IS NULL OR finished_at >= started_at),
  UNIQUE (run_id, sitemap_id, pass)
);
-- Two runs can never crawl the same top-level sitemap at the same time.
CREATE UNIQUE INDEX sitemap_crawls_one_in_progress ON links.sitemap_crawls (sitemap_id) WHERE status = 'in_progress';
COMMENT ON TABLE  links.sitemap_crawls IS 'One row per links run x top-level sitemap x pass: the master table of old Phase 2 (global_master_dt, global_retry_master_dt). Carries the round-robin state (L-19), the request budget and slow mode (L-17, L-22), the terminal status (L-27) and the retry pass after a VPN change (L-24, L-33).';
COMMENT ON COLUMN links.sitemap_crawls.crawl_id              IS 'Database id.';
COMMENT ON COLUMN links.sitemap_crawls.run_id                IS 'Links run.';
COMMENT ON COLUMN links.sitemap_crawls.sitemap_id            IS 'Top-level sitemap crawled.';
COMMENT ON COLUMN links.sitemap_crawls.pass                  IS 'main, or retry (second pass over block-flagged requests with a new IP and new user agents, L-33).';
COMMENT ON COLUMN links.sitemap_crawls.status                IS 'in_progress; fully_processed; partially_processed_and_moved_to_retry (finished but with retry-flagged responses); total_error; excluded_at_input (the sitemap URL itself failed the string or URL-date filter, L-09).';
COMMENT ON COLUMN links.sitemap_crawls.processing_flag       IS 'normal (20 requests per pass); softblock (15 requests per pass and 3 s pauses after >10 soft blocks, L-22); retry (after hard blocks).';
COMMENT ON COLUMN links.sitemap_crawls.request_count         IS 'Requests sent for this sitemap in this pass.';
COMMENT ON COLUMN links.sitemap_crawls.urlsets_kept          IS 'Urlsets kept (in range or undated).';
COMMENT ON COLUMN links.sitemap_crawls.iterations            IS 'Round-robin passes this sitemap got.';
COMMENT ON COLUMN links.sitemap_crawls.current_user_agent_id IS 'User agent of the latest pass (rotated per pass, L-21).';
COMMENT ON COLUMN links.sitemap_crawls.started_at            IS 'When the crawl of this sitemap started.';
COMMENT ON COLUMN links.sitemap_crawls.last_checked_at       IS 'End of the latest pass.';
COMMENT ON COLUMN links.sitemap_crawls.finished_at           IS 'When it reached a final status (NULL while in progress).';
COMMENT ON COLUMN links.sitemap_crawls.legacy_layer_1_url_id IS 'Old layer_1_url_id of the thesis Phase 2 (renumbered, Q-15; traceability only).';
COMMENT ON COLUMN links.sitemap_crawls.legacy_domain_id      IS 'Old domain_id of the thesis Phase 2 (traceability only).';
COMMENT ON COLUMN links.sitemap_crawls.created_at            IS 'When the row was created.';
COMMENT ON COLUMN links.sitemap_crawls.updated_at            IS 'When the row was last changed.';

CREATE TRIGGER sitemap_crawls_set_updated_at BEFORE UPDATE ON links.sitemap_crawls
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();

-- ---------------------------------------------------------------------------
-- links.sitemap_nodes
-- ---------------------------------------------------------------------------
CREATE TABLE links.sitemap_nodes (
  node_id                 bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  crawl_id                bigint NOT NULL REFERENCES links.sitemap_crawls,
  parent_node_id          bigint REFERENCES links.sitemap_nodes,
  url                     text NOT NULL,
  root_tag                text NOT NULL DEFAULT 'unknown',
  processing_status       text NOT NULL DEFAULT 'in_progress',
  excluded_by             text,
  range_check             text,
  url_date_from           date,
  url_date_to             date,
  lastmod_min             date,
  lastmod_max             date,
  in_range_min            date,
  in_range_max            date,
  link_count              integer,
  sort_place              integer,
  pagination_group        text,
  pagination_index        integer,
  pagination_group_status text,
  source                  text NOT NULL DEFAULT 'live',
  wayback_timestamp       text,
  error_category          text,
  retry_flag              boolean NOT NULL DEFAULT false,
  last_request_id         bigint REFERENCES ops.requests,
  xml_file_id             bigint REFERENCES ops.raw_files,
  first_seen_at           timestamptz NOT NULL,
  processed_at            timestamptz,
  legacy_current_url_id   integer,
  legacy_parent_url_id    integer,
  created_at              timestamptz NOT NULL DEFAULT now(),
  updated_at              timestamptz NOT NULL DEFAULT now(),
  UNIQUE (crawl_id, url),
  CONSTRAINT sitemap_nodes_url CHECK (public.is_http_url(url)),
  CONSTRAINT sitemap_nodes_not_own_parent CHECK (parent_node_id IS NULL OR parent_node_id <> node_id),
  CONSTRAINT sitemap_nodes_root_tag_valid CHECK (root_tag IN ('unknown', 'urlset', 'sitemapindex', 'other')),
  CONSTRAINT sitemap_nodes_status_valid CHECK (processing_status IN (
    'in_progress', 'subsitemap_sorted', 'excluded_by_string', 'excluded_by_date', 'scraped',
    'all_child_links_processed', 'response_error', 'xml_error', 'unsupported_root_tag',
    'all_processed_some_errors')),
  CONSTRAINT sitemap_nodes_excluded_by_valid CHECK (excluded_by IS NULL OR excluded_by IN (
    'string', 'url_date', 'lastmod', 'pagination_abort', 'input_string', 'input_url_date')),
  -- An exclusion always says why, and only exclusions have a reason.
  CONSTRAINT sitemap_nodes_exclusion_reason CHECK (
       (processing_status = 'excluded_by_string' AND excluded_by IN ('string', 'input_string'))
    OR (processing_status = 'excluded_by_date' AND excluded_by IN ('url_date', 'lastmod', 'pagination_abort', 'input_url_date'))
    OR (processing_status NOT IN ('excluded_by_string', 'excluded_by_date') AND excluded_by IS NULL)),
  CONSTRAINT sitemap_nodes_range_check_valid CHECK (range_check IS NULL OR range_check IN (
    'yes', 'unknown', 'in_range', 'no_lastmod_found', 'out_of_range', 'no')),
  CONSTRAINT sitemap_nodes_url_date_order CHECK (url_date_from IS NULL OR url_date_to IS NULL OR url_date_from <= url_date_to),
  CONSTRAINT sitemap_nodes_lastmod_order CHECK (lastmod_min IS NULL OR lastmod_max IS NULL OR lastmod_min <= lastmod_max),
  CONSTRAINT sitemap_nodes_in_range_order CHECK (in_range_min IS NULL OR in_range_max IS NULL OR in_range_min <= in_range_max),
  CONSTRAINT sitemap_nodes_link_count CHECK (link_count IS NULL OR link_count >= 0),
  CONSTRAINT sitemap_nodes_pagination_status_valid CHECK (pagination_group_status IS NULL OR pagination_group_status IN (
    'candidate', 'valid_up', 'valid_down', 'invalid', 'invalid_urlsets', 'dissolved', 'date_before_range', 'aborted')),
  CONSTRAINT sitemap_nodes_pagination_index CHECK (pagination_index IS NULL OR (pagination_index >= 1 AND pagination_group IS NOT NULL)),
  CONSTRAINT sitemap_nodes_source_valid CHECK (source IN ('live', 'wayback_index', 'wayback_recheck', 'retry')),
  CONSTRAINT sitemap_nodes_wayback_timestamp CHECK (wayback_timestamp IS NULL OR wayback_timestamp ~ '^[0-9]{14}$'),
  CONSTRAINT sitemap_nodes_wayback_needs_timestamp CHECK (source <> 'wayback_recheck' OR wayback_timestamp IS NOT NULL),
  CONSTRAINT sitemap_nodes_error_category_valid CHECK (error_category IS NULL OR error_category IN (
    'xml_parse_error', 'unsupported_root_tag', 'response_error')),
  CONSTRAINT sitemap_nodes_error_matches_status CHECK (
       (processing_status = 'xml_error'            AND error_category = 'xml_parse_error')
    OR (processing_status = 'unsupported_root_tag' AND error_category = 'unsupported_root_tag')
    OR (processing_status = 'response_error'       AND error_category = 'response_error')
    OR (processing_status NOT IN ('xml_error', 'unsupported_root_tag', 'response_error') AND error_category IS NULL)),
  CONSTRAINT sitemap_nodes_scraped_is_urlset CHECK (processing_status <> 'scraped' OR root_tag = 'urlset'),
  CONSTRAINT sitemap_nodes_sorted_is_index CHECK (
    processing_status NOT IN ('subsitemap_sorted', 'all_child_links_processed', 'all_processed_some_errors')
    OR root_tag = 'sitemapindex')
);
CREATE INDEX sitemap_nodes_parent_idx ON links.sitemap_nodes (parent_node_id);
CREATE INDEX sitemap_nodes_open_idx ON links.sitemap_nodes (crawl_id) WHERE processing_status IN ('in_progress', 'subsitemap_sorted');
COMMENT ON TABLE  links.sitemap_nodes IS 'One row per sitemap URL a crawl saw: the tree under a top-level sitemap, with every decision (old sitemap_id_<n>_progression_dt + _output_dt metadata + global_error_dt). Keeps excluded children with their reason (L-09, L-12), the URL-date and lastmod checks (L-10, L-11), the priority order (L-13), pagination groups with validation, early abort and dissolving (L-14...L-16), structural errors (L-26), Wayback additions (L-29, L-30) and a pointer to the stored urlset XML (L-36). Lets a crashed crawl resume.';
COMMENT ON COLUMN links.sitemap_nodes.node_id                 IS 'Database id.';
COMMENT ON COLUMN links.sitemap_nodes.crawl_id                IS 'Crawl (run x top-level sitemap x pass) the node belongs to.';
COMMENT ON COLUMN links.sitemap_nodes.parent_node_id          IS 'Sitemapindex that listed this URL; NULL for the top-level sitemap itself.';
COMMENT ON COLUMN links.sitemap_nodes.url                     IS 'URL of the sitemap (index or urlset).';
COMMENT ON COLUMN links.sitemap_nodes.root_tag                IS 'unknown (not fetched yet or failed), urlset, sitemapindex, other.';
COMMENT ON COLUMN links.sitemap_nodes.processing_status       IS 'Old progression status: in_progress, subsitemap_sorted; final ok: excluded_by_string, excluded_by_date, scraped, all_child_links_processed; final error: response_error, xml_error, unsupported_root_tag, all_processed_some_errors.';
COMMENT ON COLUMN links.sitemap_nodes.excluded_by             IS 'Why it was excluded: string (global_excluded_strings), url_date (date in the URL outside the window), lastmod (all lastmods outside the window), pagination_abort (3 consecutive group members before the window, L-15), input_string / input_url_date (the top-level sitemap itself, L-09).';
COMMENT ON COLUMN links.sitemap_nodes.range_check             IS 'Date-check result: yes / unknown (URL date in range / none found) or in_range / no_lastmod_found / out_of_range / no (urlset lastmod check). Missing dates are kept (fail-open).';
COMMENT ON COLUMN links.sitemap_nodes.url_date_from           IS 'Start of the date range detected in the URL (month granularity, year-only = whole year, L-10).';
COMMENT ON COLUMN links.sitemap_nodes.url_date_to             IS 'End of the date range detected in the URL.';
COMMENT ON COLUMN links.sitemap_nodes.lastmod_min             IS 'Earliest valid lastmod in the urlset.';
COMMENT ON COLUMN links.sitemap_nodes.lastmod_max             IS 'Latest valid lastmod in the urlset.';
COMMENT ON COLUMN links.sitemap_nodes.in_range_min            IS 'Earliest lastmod inside the window (old urlset_date_range).';
COMMENT ON COLUMN links.sitemap_nodes.in_range_max            IS 'Latest lastmod inside the window.';
COMMENT ON COLUMN links.sitemap_nodes.link_count              IS 'Number of <loc> entries in the urlset (old urlset_link_count), or children of a sitemapindex.';
COMMENT ON COLUMN links.sitemap_nodes.sort_place              IS 'Fetch order among siblings: dated in-range first, then undated, then pagination groups (L-13).';
COMMENT ON COLUMN links.sitemap_nodes.pagination_group        IS 'Pagination group key (basename without the trailing -<n>), if the node is in a group of >= 5 numbered siblings (L-14).';
COMMENT ON COLUMN links.sitemap_nodes.pagination_index        IS 'Number of the node within its group.';
COMMENT ON COLUMN links.sitemap_nodes.pagination_group_status IS 'candidate, valid_up, valid_down, invalid, invalid_urlsets, dissolved; per member also date_before_range, aborted.';
COMMENT ON COLUMN links.sitemap_nodes.source                  IS 'live (found in the live sitemap), wayback_index (child found in a Wayback snapshot of a sitemapindex, L-29), wayback_recheck (urlset kept from a Wayback snapshot, L-30), retry (retry pass).';
COMMENT ON COLUMN links.sitemap_nodes.wayback_timestamp       IS 'Wayback snapshot timestamp (YYYYMMDDhhmmss) the content came from.';
COMMENT ON COLUMN links.sitemap_nodes.error_category          IS 'xml_parse_error, unsupported_root_tag, response_error (non-200): matches the error statuses.';
COMMENT ON COLUMN links.sitemap_nodes.retry_flag              IS 'True if the failure was a block-type response that the retry pass should try again (L-24).';
COMMENT ON COLUMN links.sitemap_nodes.last_request_id         IS 'Latest request for this URL.';
COMMENT ON COLUMN links.sitemap_nodes.xml_file_id             IS 'Stored XML of a kept urlset (compressed file in data/raw/, L-36), so links can be re-extracted offline.';
COMMENT ON COLUMN links.sitemap_nodes.first_seen_at           IS 'When the node was added to the tree.';
COMMENT ON COLUMN links.sitemap_nodes.processed_at            IS 'When it reached a final status.';
COMMENT ON COLUMN links.sitemap_nodes.legacy_current_url_id   IS 'Old current_url_id in the thesis progression table.';
COMMENT ON COLUMN links.sitemap_nodes.legacy_parent_url_id    IS 'Old parent_url_id in the thesis progression table.';
COMMENT ON COLUMN links.sitemap_nodes.created_at              IS 'When the row was created.';
COMMENT ON COLUMN links.sitemap_nodes.updated_at              IS 'When the row was last changed.';

CREATE TRIGGER sitemap_nodes_set_updated_at BEFORE UPDATE ON links.sitemap_nodes
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();

-- ---------------------------------------------------------------------------
-- links.link_sightings
-- ---------------------------------------------------------------------------
CREATE TABLE links.link_sightings (
  sighting_id      bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  link_id          bigint NOT NULL REFERENCES links.links,
  run_id           bigint NOT NULL REFERENCES ops.runs,
  node_id          bigint NOT NULL REFERENCES links.sitemap_nodes,
  url_as_found     text NOT NULL,
  lastmod_raw      text,
  lastmod_date     date,
  publication_raw  text,
  publication_date date,
  sitemap_date     date GENERATED ALWAYS AS (COALESCE(publication_date, lastmod_date)) STORED,
  seen_at          timestamptz NOT NULL,
  created_at       timestamptz NOT NULL DEFAULT now(),
  UNIQUE (link_id, node_id),
  CONSTRAINT link_sightings_lastmod_parsed CHECK (lastmod_date IS NULL OR lastmod_raw IS NOT NULL),
  CONSTRAINT link_sightings_publication_parsed CHECK (publication_date IS NULL OR publication_raw IS NOT NULL)
);
CREATE INDEX link_sightings_link_idx ON links.link_sightings (link_id);
CREATE INDEX link_sightings_node_idx ON links.link_sightings (node_id);
CREATE INDEX link_sightings_date_idx ON links.link_sightings (sitemap_date);
CREATE INDEX link_sightings_run_idx ON links.link_sightings (run_id);
COMMENT ON TABLE  links.link_sightings IS 'One row per link x urlset in which a crawl saw it, with the dates exactly as listed then (the thesis all_links.rds rows). The same URL often appears in several urlsets with different dates; keeping all of them lets the date rule change later (CLEAN-4) and makes late sitemap entries visible (LINKS-4). Dates are aligned per <url> element (fixes Q-12).';
COMMENT ON COLUMN links.link_sightings.sighting_id      IS 'Database id.';
COMMENT ON COLUMN links.link_sightings.link_id          IS 'Link seen.';
COMMENT ON COLUMN links.link_sightings.run_id           IS 'Links run that saw it (same as the run of the node''s crawl).';
COMMENT ON COLUMN links.link_sightings.node_id          IS 'Urlset that listed it.';
COMMENT ON COLUMN links.link_sightings.url_as_found     IS 'URL exactly as listed, before normalisation.';
COMMENT ON COLUMN links.link_sightings.lastmod_raw      IS '<lastmod> text as listed.';
COMMENT ON COLUMN links.link_sightings.lastmod_date     IS 'Date part of lastmod (text before T, as in old 03).';
COMMENT ON COLUMN links.link_sightings.publication_raw  IS '<news:publication_date> text as listed.';
COMMENT ON COLUMN links.link_sightings.publication_date IS 'Date part of the publication date.';
COMMENT ON COLUMN links.link_sightings.sitemap_date     IS 'coalesce(publication_date, lastmod_date): the date the old Phase 2 filter used (L-34). Generated.';
COMMENT ON COLUMN links.link_sightings.seen_at          IS 'When the urlset was read.';
COMMENT ON COLUMN links.link_sightings.created_at       IS 'When the row reached the database.';

-- ---------------------------------------------------------------------------
-- links.sitemap_discovery (Phase 1)
-- ---------------------------------------------------------------------------
CREATE TABLE links.sitemap_discovery (
  discovery_id    bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  run_id          bigint NOT NULL REFERENCES ops.runs,
  domain          text NOT NULL,
  outlet_id       bigint REFERENCES config.outlets,
  robots_url      text,
  robots_status   text,
  candidate_url   text,
  source          text,
  http_status     text,
  has_content     boolean,
  is_only_sitemap boolean,
  decision        text NOT NULL,
  reason          text,
  checked_at      timestamptz NOT NULL,
  created_at      timestamptz NOT NULL DEFAULT now(),
  UNIQUE NULLS NOT DISTINCT (run_id, domain, candidate_url),
  CONSTRAINT sitemap_discovery_source_valid CHECK (source IS NULL OR source IN ('robots', 'fallback_path')),
  CONSTRAINT sitemap_discovery_decision_valid CHECK (decision IN ('accepted', 'excluded', 'failed', 'no_sitemap')),
  CONSTRAINT sitemap_discovery_reason_unless_accepted CHECK (decision = 'accepted' OR reason IS NOT NULL),
  CONSTRAINT sitemap_discovery_candidate CHECK ((decision = 'no_sitemap') = (candidate_url IS NULL))
);
COMMENT ON TABLE  links.sitemap_discovery IS 'Phase 1 audit: per discovery run, every domain and every candidate sitemap with how it was found and what was decided (old p1_*.csv files, L-02...L-08). Proposes changes to config/outlets.yaml; never writes it.';
COMMENT ON COLUMN links.sitemap_discovery.discovery_id    IS 'Database id.';
COMMENT ON COLUMN links.sitemap_discovery.run_id          IS 'Discovery run.';
COMMENT ON COLUMN links.sitemap_discovery.domain          IS 'Domain checked (full domain with TLD).';
COMMENT ON COLUMN links.sitemap_discovery.outlet_id       IS 'Outlet, if the domain is already in config.outlets.';
COMMENT ON COLUMN links.sitemap_discovery.robots_url      IS 'robots.txt variant that answered 200 (http, https or https://www., L-02).';
COMMENT ON COLUMN links.sitemap_discovery.robots_status   IS 'Status of the robots.txt fetch (code or Error).';
COMMENT ON COLUMN links.sitemap_discovery.candidate_url   IS 'Candidate sitemap URL; NULL if the domain has none.';
COMMENT ON COLUMN links.sitemap_discovery.source          IS 'robots (declared) or fallback_path (one of the 42 typical paths, L-05).';
COMMENT ON COLUMN links.sitemap_discovery.http_status     IS 'Status of the sitemap download (code or Error).';
COMMENT ON COLUMN links.sitemap_discovery.has_content     IS 'Whether content was downloaded.';
COMMENT ON COLUMN links.sitemap_discovery.is_only_sitemap IS 'True if this is the domain''s only sitemap, so a failure would lose the whole domain (L-06).';
COMMENT ON COLUMN links.sitemap_discovery.decision        IS 'accepted, excluded (by one of the six filters, L-07), failed (download), no_sitemap.';
COMMENT ON COLUMN links.sitemap_discovery.reason          IS 'Why excluded or failed: media sitemap, irrelevant sitemap, HTML instead of XML, dynamic website, manually excluded, missing URL, missing content.';
COMMENT ON COLUMN links.sitemap_discovery.checked_at      IS 'When the candidate was checked.';
COMMENT ON COLUMN links.sitemap_discovery.created_at      IS 'When the row reached the database.';
