-- =============================================================================
-- 40_dashboard_integrity.sql: the double checks that constraints cannot express
-- =============================================================================
-- One row per problem found; the view must be empty. Shown in the dashboard,
-- checked by the tests and at the end of every import. Each check names the
-- old mechanism it keeps alive. It reads whole tables, so it takes a few
-- seconds on a full database: query it on demand, not on every page refresh.
-- =============================================================================

DROP VIEW IF EXISTS dashboard.integrity_checks CASCADE;

CREATE VIEW dashboard.integrity_checks AS

-- Flags can never drift from the evidence (A-40) ---------------------------
SELECT 'link_done_without_current_article'::text AS check_name, 'error'::text AS severity,
       'links.links'::text AS table_name, l.link_id AS row_id,
       'status done but no current article'::text AS details
FROM links.links l
WHERE l.status = 'done'
  AND NOT EXISTS (SELECT 1 FROM articles.articles a WHERE a.link_id = l.link_id AND a.is_current)

UNION ALL
SELECT 'current_article_on_link_not_done', 'error', 'articles.articles', a.article_id,
       'link ' || l.link_id || ' has status ' || l.status
FROM articles.articles a
JOIN links.links l ON l.link_id = a.link_id
WHERE a.is_current AND l.status <> 'done'

UNION ALL
SELECT 'link_with_articles_but_none_current', 'error', 'links.links', a.link_id,
       count(*) || ' version(s), none current'
FROM articles.articles a
GROUP BY a.link_id
HAVING NOT bool_or(a.is_current)

UNION ALL
SELECT 'link_parse_failure_without_open_failure', 'error', 'links.links', l.link_id,
       'status parse_failure but no unresolved row in articles.parse_failures'
FROM links.links l
WHERE l.status = 'parse_failure'
  AND NOT EXISTS (SELECT 1 FROM articles.parse_failures f
                  WHERE f.link_id = l.link_id AND f.resolved_article_id IS NULL)

UNION ALL
SELECT 'open_parse_failure_on_link_below_parse_failure', 'error', 'articles.parse_failures', f.failure_id,
       'link ' || l.link_id || ' has status ' || l.status
FROM articles.parse_failures f
JOIN links.links l ON l.link_id = f.link_id
WHERE f.resolved_article_id IS NULL
  AND f.reason = 'parsing_failed_no_paywall'
  AND links.status_rank(l.status) < links.status_rank('parse_failure')

UNION ALL
SELECT 'link_attempts_below_requests', 'error', 'links.links', l.link_id,
       'attempts ' || l.attempts || ' < ' || q.n || ' logged requests'
FROM links.links l
JOIN (SELECT link_id, count(*) AS n FROM ops.requests WHERE link_id IS NOT NULL GROUP BY link_id) q
  ON q.link_id = l.link_id
WHERE l.attempts < q.n

UNION ALL
SELECT 'link_status_without_request', 'warning', 'links.links', l.link_id,
       'status ' || l.status || ' but no request recorded (not a thesis import)'
FROM links.links l
WHERE l.status <> 'pending' AND l.last_request_id IS NULL AND l.legacy_input_id IS NULL

-- Pointers agree with each other ---------------------------------------------
UNION ALL
SELECT 'link_last_request_is_other_link', 'error', 'links.links', l.link_id,
       'last_request_id ' || l.last_request_id || ' belongs to link ' || coalesce(q.link_id::text, 'none')
FROM links.links l
JOIN ops.requests q ON q.request_id = l.last_request_id
WHERE q.link_id IS DISTINCT FROM l.link_id

UNION ALL
SELECT 'article_request_is_other_link', 'error', 'articles.articles', a.article_id,
       'request ' || a.request_id || ' belongs to link ' || coalesce(q.link_id::text, 'none')
FROM articles.articles a
JOIN ops.requests q ON q.request_id = a.request_id
WHERE q.link_id IS DISTINCT FROM a.link_id

UNION ALL
SELECT 'scraped_article_request_not_routed_to_article', 'error', 'articles.articles', a.article_id,
       'request ' || a.request_id || ' was routed to ' || q.route
FROM articles.articles a
JOIN ops.requests q ON q.request_id = a.request_id
WHERE a.source = 'scraper' AND q.route <> 'article'

UNION ALL
SELECT 'parse_failure_request_is_other_link', 'error', 'articles.parse_failures', f.failure_id,
       'request ' || f.request_id || ' belongs to link ' || coalesce(q.link_id::text, 'none')
FROM articles.parse_failures f
JOIN ops.requests q ON q.request_id = f.request_id
WHERE q.link_id IS DISTINCT FROM f.link_id

UNION ALL
SELECT 'parse_failure_request_not_routed_to_parse_failure', 'error', 'articles.parse_failures', f.failure_id,
       'request ' || f.request_id || ' was routed to ' || q.route
FROM articles.parse_failures f
JOIN ops.requests q ON q.request_id = f.request_id
WHERE f.reason = 'parsing_failed_no_paywall' AND q.route <> 'parse_failure'

UNION ALL
SELECT 'link_host_not_outlet_domain', 'warning', 'links.links', l.link_id,
       l.url || ' is listed under ' || o.domain
FROM links.links l
JOIN config.outlets o ON o.outlet_id = l.outlet_id
CROSS JOIN LATERAL (SELECT regexp_replace(lower(substring(l.url FROM '^https?://([^/:?#]+)')), '^www[.]', '') AS host) h
WHERE NOT EXISTS (SELECT 1 FROM unnest(o.domain || o.extra_hosts) AS ok(d)
                  WHERE h.host = ok.d OR h.host LIKE '%.' || ok.d)

UNION ALL
SELECT 'sighting_run_differs_from_crawl_run', 'error', 'links.link_sightings', s.sighting_id,
       'sighting run ' || s.run_id || ', crawl run ' || c.run_id
FROM links.link_sightings s
JOIN links.sitemap_nodes n  ON n.node_id = s.node_id
JOIN links.sitemap_crawls c ON c.crawl_id = n.crawl_id
WHERE s.run_id <> c.run_id

UNION ALL
SELECT 'sitemap_node_parent_in_other_crawl', 'error', 'links.sitemap_nodes', n.node_id,
       'parent ' || p.node_id || ' is in crawl ' || p.crawl_id
FROM links.sitemap_nodes n
JOIN links.sitemap_nodes p ON p.node_id = n.parent_node_id
WHERE p.crawl_id <> n.crawl_id

-- VPN gate (G-01) ------------------------------------------------------------
UNION ALL
SELECT 'request_from_home_network', 'error', 'ops.requests', q.request_id,
       'identity ' || i.ip_address::text || ' is the home network'
FROM ops.requests q
JOIN ops.identities i ON i.identity_id = q.identity_id
WHERE i.kind = 'home'

UNION ALL
SELECT 'request_without_identity', 'warning', 'ops.requests', q.request_id,
       'no identity recorded for a ' || q.stage || ' request'
FROM ops.requests q
JOIN ops.runs r ON r.run_id = q.run_id
WHERE q.identity_id IS NULL AND q.stage IN ('links', 'articles') AND r.started_by <> 'import'

-- Runs, claims and buffers (CORE-1...CORE-3) ---------------------------------
UNION ALL
SELECT 'claim_held_by_finished_run', 'error', 'ops.run_links', rl.link_id,
       'run ' || r.run_id || ' is ' || r.status || ' but still claims the link'
FROM ops.run_links rl
JOIN ops.runs r ON r.run_id = rl.run_id
WHERE rl.released_at IS NULL AND r.status NOT IN ('queued', 'running')

UNION ALL
SELECT 'excluded_link_claimed', 'warning', 'ops.run_links', rl.link_id,
       'run ' || rl.run_id || ' claims a link with an active exclusion label'
FROM ops.run_links rl
WHERE rl.released_at IS NULL
  AND EXISTS (SELECT 1 FROM cleaning.exclusion_labels e WHERE e.link_id = rl.link_id AND e.lifted_at IS NULL)

UNION ALL
SELECT 'crawl_in_progress_for_finished_run', 'error', 'links.sitemap_crawls', c.crawl_id,
       'run ' || r.run_id || ' is ' || r.status
FROM links.sitemap_crawls c
JOIN ops.runs r ON r.run_id = c.run_id
WHERE c.status = 'in_progress' AND r.status NOT IN ('queued', 'running')

UNION ALL
SELECT 'run_without_heartbeat', 'warning', 'ops.runs', r.run_id,
       'running, last sign of life ' || coalesce(r.heartbeat_at, r.started_at)::text
FROM ops.runs r
WHERE r.status = 'running' AND coalesce(r.heartbeat_at, r.started_at) < now() - interval '15 minutes'

UNION ALL
SELECT 'run_buffer_count_mismatch', 'error', 'ops.runs', r.run_id,
       b.key || ': buffer ' || b.value || ', database ' || coalesce(m.n::text, 'unknown table')
FROM ops.runs r
CROSS JOIN LATERAL jsonb_each_text(coalesce(r.counts -> 'buffer', '{}'::jsonb)) b
CROSS JOIN LATERAL (
  SELECT CASE b.key
    WHEN 'ops.requests'            THEN (SELECT count(*) FROM ops.requests x WHERE x.run_id = r.run_id)
    WHEN 'articles.articles'       THEN (SELECT count(*) FROM articles.articles x WHERE x.run_id = r.run_id)
    WHEN 'articles.parse_failures' THEN (SELECT count(*) FROM articles.parse_failures x WHERE x.run_id = r.run_id)
    WHEN 'links.link_sightings'    THEN (SELECT count(*) FROM links.link_sightings x WHERE x.run_id = r.run_id)
    WHEN 'ops.run_events'          THEN (SELECT count(*) FROM ops.run_events x WHERE x.run_id = r.run_id)
    WHEN 'ops.blocks'              THEN (SELECT count(*) FROM ops.blocks x WHERE x.run_id = r.run_id)
    WHEN 'ops.identity_checks'     THEN (SELECT count(*) FROM ops.identity_checks x WHERE x.run_id = r.run_id)
    WHEN 'ops.raw_files'           THEN (SELECT count(*) FROM ops.raw_files x WHERE x.run_id = r.run_id)
  END AS n
) m
WHERE r.status = 'done'
  AND b.value IS DISTINCT FROM m.n::text

-- Data plausibility ------------------------------------------------------------
UNION ALL
SELECT 'article_published_after_access', 'warning', 'articles.articles', a.article_id,
       'published ' || a.published_at::text || ', accessed ' || a.accessed_at::text
FROM articles.articles a
WHERE a.published_at > a.accessed_at + interval '1 day'

UNION ALL
SELECT 'open_parse_failure_lost_its_html', 'warning', 'articles.parse_failures', f.failure_id,
       'HTML file ' || rf.rel_path || ' was removed on ' || rf.removed_at::text
FROM articles.parse_failures f
JOIN ops.raw_files rf ON rf.file_id = f.html_file_id
WHERE f.resolved_article_id IS NULL AND rf.removed_at IS NOT NULL

-- The guards themselves are in place (A-44) ---------------------------------
UNION ALL
SELECT 'table_without_delete_guard', 'error', n.nspname || '.' || c.relname, NULL::bigint,
       'add the guard_no_delete and guard_no_truncate triggers (see 007_guards.sql)'
FROM pg_class c
JOIN pg_namespace n ON n.oid = c.relnamespace
WHERE c.relkind IN ('r', 'p')
  AND n.nspname IN ('config', 'links', 'articles', 'cleaning', 'ops', 'dashboard')
  AND (NOT EXISTS (SELECT 1 FROM pg_trigger t WHERE t.tgrelid = c.oid AND t.tgname = 'guard_no_delete')
    OR NOT EXISTS (SELECT 1 FROM pg_trigger t WHERE t.tgrelid = c.oid AND t.tgname = 'guard_no_truncate'));

COMMENT ON VIEW dashboard.integrity_checks IS
  'Double checks that constraints cannot express; one row per problem, must be empty. Covers: status vs evidence (A-40), pointers between links, requests, articles and parse failures, outlet vs URL host, sightings vs crawls, requests from the home network (G-01), claims and crawls left by finished runs (CORE-3), stalled runs, buffer vs database counts (CORE-2), plausibility, and that every table has its delete guard (A-44).';
