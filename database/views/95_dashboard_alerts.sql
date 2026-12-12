-- =============================================================================
-- 95_dashboard_alerts.sql: the alert rules of the dashboard (DB-6, APP-5)
-- =============================================================================
-- dashboard.alerts_current: one row per alert that holds right now. The
-- rules (CLAUDE.md section 2.1: "some domains have more errors than usual,
-- or there are possible parsing problems"):
--   heartbeat_stopped          a running run sent no heartbeat for 30 minutes
--   error_rate_above_baseline  an outlet's share of retry/error responses in its
--                              latest articles run (if within the last 30 days)
--                              is 20 points above its own average over the 5
--                              runs before (>= 20 requests)
--   parse_failure_jump         the same for parse failures among 200 pages
--                              (10 points): the parser may have broken
--   parser_broken_live         the latest live parser test (ART-9) fetched pages
--                              of an active outlet but none would become an article
--   no_new_links               a sitemap's latest crawl found no link while the
--                              crawl before found some (latest crawl within 30 days)
--   blocks_by_identity         outlets that blocked a VPN identity in the last 7 days
--   links_incomplete           one per links run: the newspapers whose newest run (checked in the last
--                              30 days) is failed, incomplete or unverified (LINKS-8; the reasons per
--                              newspaper are in the run report, dashboard.links_completeness)
--   wayback_due                one per links run: the newspapers for which its completeness check requires
--                              a Wayback run (reason wayback_required, WB-1/WB-7) and has done so for more
--                              than 7 days (the newest check of that run and newspaper is older); WB-5
--   + every recorded alert that is still open (ops.alerts, e.g. scheduled_run_failed)
-- dashboard.integrity_checks is not part of it (it takes seconds on the full
-- database); the dashboard checks it on demand.
-- =============================================================================

DROP VIEW IF EXISTS dashboard.alerts_current CASCADE;
DROP VIEW IF EXISTS dashboard.outlet_run_rates CASCADE;

-- Per articles run and outlet: requests, failed (retry or error), parse failures,
-- 200 pages. Imported thesis runs included, so new runs have a baseline.
CREATE VIEW dashboard.outlet_run_rates AS
SELECT q.run_id,
       q.outlet_id,
       count(*)                                          AS requests,
       count(*) FILTER (WHERE q.route IN ('retry', 'error')) AS failed,
       count(*) FILTER (WHERE q.route = 'parse_failure') AS parse_failures,
       count(*) FILTER (WHERE q.status_code = 200)       AS pages_200,
       max(q.requested_at)                               AS last_request_at
FROM ops.requests q
WHERE q.stage = 'articles' AND q.route <> 'none' AND q.outlet_id IS NOT NULL
GROUP BY q.run_id, q.outlet_id;
COMMENT ON VIEW dashboard.outlet_run_rates IS
  'Per articles run and outlet: requests (routed), failed (retry or error route), parse failures and HTTP 200 pages. Base of the error-rate and parse-failure alerts.';

CREATE VIEW dashboard.alerts_current AS
WITH rates AS (
  SELECT r.*,
         r.failed::numeric / r.requests                       AS fail_rate,
         r.parse_failures::numeric / nullif(r.pages_200, 0)    AS pf_rate,
         row_number() OVER (PARTITION BY r.outlet_id ORDER BY r.run_id DESC) AS rk
  FROM dashboard.outlet_run_rates r
  WHERE r.requests >= 20
),
recent AS (   -- only a run of the last 30 days can raise an alert; older runs are the baseline
  SELECT * FROM rates WHERE rk = 1 AND last_request_at > now() - interval '30 days'
),
baseline AS (
  SELECT outlet_id, avg(fail_rate) AS fail_base, avg(pf_rate) AS pf_base, count(*) AS runs
  FROM rates WHERE rk BETWEEN 2 AND 6
  GROUP BY outlet_id
),
crawl_links AS (
  SELECT c.crawl_id, c.sitemap_id, c.run_id, c.finished_at,
         (SELECT count(*) FROM links.sitemap_nodes n JOIN links.link_sightings s ON s.node_id = n.node_id
          WHERE n.crawl_id = c.crawl_id) AS links,
         row_number() OVER (PARTITION BY c.sitemap_id ORDER BY c.run_id DESC, c.crawl_id DESC) AS rk
  FROM links.sitemap_crawls c
  JOIN ops.runs r ON r.run_id = c.run_id
  WHERE r.kind = 'links' AND r.status = 'done' AND coalesce(r.parameters->>'pass', 'main') NOT IN ('retry', 'wayback')
),
last_live AS (
  SELECT DISTINCT ON (p.outlet_id) p.*
  FROM ops.parser_checks p
  JOIN ops.runs r ON r.run_id = p.run_id AND r.status = 'done'
  WHERE p.live_pages IS NOT NULL
  ORDER BY p.outlet_id, p.run_id DESC
)
SELECT 'heartbeat_stopped'::text AS rule, 'error'::text AS severity,
       NULL::bigint AS outlet_id, NULL::text AS domain, r.run_id, NULL::bigint AS identity_id, NULL::text AS ip_address,
       r.heartbeat_at AS detected_at,
       format('Run %s (%s) has sent no heartbeat since %s: it may have crashed or the Mac slept.',
              r.run_id, r.kind, to_char(r.heartbeat_at AT TIME ZONE 'Europe/Berlin', 'YYYY-MM-DD HH24:MI')) AS message,
       jsonb_build_object('kind', r.kind, 'pid', r.pid, 'host', r.host, 'heartbeat_at', r.heartbeat_at) AS details
FROM ops.runs r
WHERE r.status = 'running' AND coalesce(r.heartbeat_at, r.started_at) < now() - interval '30 minutes'

UNION ALL
SELECT 'error_rate_above_baseline', 'warning', o.outlet_id, o.domain, x.run_id, NULL, NULL, x.last_request_at,
       format('%s: %s%% of requests failed in run %s (usually %s%%).', o.domain,
              round(100 * x.fail_rate), x.run_id, round(100 * b.fail_base)),
       jsonb_build_object('requests', x.requests, 'failed', x.failed, 'fail_rate', round(x.fail_rate, 4),
                          'baseline', round(b.fail_base, 4), 'baseline_runs', b.runs)
FROM recent x JOIN baseline b ON b.outlet_id = x.outlet_id JOIN config.outlets o ON o.outlet_id = x.outlet_id
WHERE x.fail_rate > b.fail_base + 0.20

UNION ALL
SELECT 'parse_failure_jump', 'warning', o.outlet_id, o.domain, x.run_id, NULL, NULL, x.last_request_at,
       format('%s: the parser found no date or text on %s%% of the pages in run %s (usually %s%%). The parser may have broken.',
              o.domain, round(100 * x.pf_rate), x.run_id, round(100 * coalesce(b.pf_base, 0))),
       jsonb_build_object('pages_200', x.pages_200, 'parse_failures', x.parse_failures, 'rate', round(x.pf_rate, 4),
                          'baseline', round(coalesce(b.pf_base, 0), 4), 'baseline_runs', b.runs)
FROM recent x JOIN baseline b ON b.outlet_id = x.outlet_id JOIN config.outlets o ON o.outlet_id = x.outlet_id
WHERE x.parse_failures >= 5 AND x.pf_rate > coalesce(b.pf_base, 0) + 0.10

UNION ALL
SELECT 'parser_broken_live', CASE WHEN l.live_ok_chosen = 0 THEN 'warning' ELSE 'info' END,
       o.outlet_id, o.domain, l.run_id, NULL, NULL, l.checked_at,
       format('%s: live parser test found date and text on %s of %s fetched pages.', o.domain, l.live_ok_chosen, l.live_fetched),
       jsonb_build_object('live_pages', l.live_pages, 'live_fetched', l.live_fetched, 'live_ok_chosen', l.live_ok_chosen,
                          'live_ok_paperboy', l.live_ok_paperboy, 'live_ok_thesis', l.live_ok_thesis)
FROM last_live l JOIN config.outlets o ON o.outlet_id = l.outlet_id
WHERE o.status = 'active' AND o.scrape_articles AND l.live_fetched > 0 AND l.live_ok_chosen < l.live_fetched

UNION ALL
SELECT 'no_new_links', 'warning', o.outlet_id, o.domain, cur.run_id, NULL, NULL, cur.finished_at,
       format('%s: sitemap %s listed no link in run %s (the crawl before found %s).', o.domain, s.url, cur.run_id, prev.links),
       jsonb_build_object('sitemap_id', s.sitemap_id, 'url', s.url, 'previous_run_id', prev.run_id, 'previous_links', prev.links)
FROM crawl_links cur
JOIN crawl_links prev ON prev.sitemap_id = cur.sitemap_id AND prev.rk = 2
JOIN config.sitemaps s ON s.sitemap_id = cur.sitemap_id
JOIN config.outlets o  ON o.outlet_id = s.outlet_id
WHERE cur.rk = 1 AND cur.links = 0 AND prev.links > 0 AND cur.finished_at > now() - interval '30 days'

UNION ALL
SELECT 'blocks_by_identity', 'warning', NULL, NULL, NULL, i.identity_id, host(i.ip_address), max(b.detected_at),
       format('VPN identity %s was blocked by %s outlet(s) in the last 7 days: %s.', host(i.ip_address),
              count(DISTINCT b.outlet_id), string_agg(DISTINCT o.domain, ', ')),
       jsonb_build_object('outlets', count(DISTINCT b.outlet_id), 'blocks', count(*),
                          'kinds', jsonb_agg(DISTINCT b.kind))
FROM ops.blocks b
JOIN ops.identities i ON i.identity_id = b.identity_id
JOIN config.outlets o ON o.outlet_id = b.outlet_id
WHERE b.detected_at > now() - interval '7 days'
  AND b.kind IN ('outlet_stopped', 'sessions_exhausted', 'hard_block', 'http_403', 'http_429', 'bot_page')
GROUP BY i.identity_id, i.ip_address

UNION ALL
SELECT 'links_incomplete',
       CASE WHEN bool_or(k.verdict = 'failed') THEN 'error' WHEN bool_or(k.verdict = 'incomplete') THEN 'warning' ELSE 'info' END,
       NULL, NULL, k.run_id, NULL, NULL, max(k.checked_at),
       format('Links run %s (%s to %s): %s newspaper(s) do not count as collected (%s). Why, per newspaper: Analytics, Runs, report of run %s.',
              k.run_id, min(k.window_from), min(k.window_to), count(*),
              concat_ws(', ',
                CASE WHEN count(*) FILTER (WHERE k.verdict = 'failed') > 0 THEN
                  format('failed: %s', string_agg(k.domain, ', ' ORDER BY k.domain) FILTER (WHERE k.verdict = 'failed')) END,
                CASE WHEN count(*) FILTER (WHERE k.verdict = 'incomplete') > 0 THEN
                  format('%s incomplete', count(*) FILTER (WHERE k.verdict = 'incomplete')) END,
                CASE WHEN count(*) FILTER (WHERE k.verdict = 'unverified') > 0 THEN
                  format('%s not verified', count(*) FILTER (WHERE k.verdict = 'unverified')) END),
              k.run_id),
       jsonb_build_object('failed', count(*) FILTER (WHERE k.verdict = 'failed'),
                          'incomplete', count(*) FILTER (WHERE k.verdict = 'incomplete'),
                          'unverified', count(*) FILTER (WHERE k.verdict = 'unverified'),
                          'outlets', jsonb_agg(jsonb_build_object('domain', k.domain, 'verdict', k.verdict, 'reasons', to_jsonb(k.reasons))
                                               ORDER BY k.domain))
FROM (SELECT DISTINCT ON (c.outlet_id) c.* FROM dashboard.links_completeness c ORDER BY c.outlet_id, c.run_id DESC) k
WHERE NOT k.collected AND k.checked_at > now() - interval '30 days'
GROUP BY k.run_id

UNION ALL
SELECT 'wayback_due', 'warning', NULL, NULL, k.run_id, NULL, NULL, max(k.checked_at),
       format('Links run %s (%s to %s): a Wayback run has been due for more than 7 days for %s newspaper(s) (%s, %s lookups open). Scrape > Collect Links > Backfill from the Wayback Machine, or: Rscript jobs/run_links.R --wayback-of %s --outlets %s',
              k.run_id, min(k.window_from), min(k.window_to), count(*), string_agg(k.domain, ', ' ORDER BY k.domain),
              sum(k.wayback_failed), k.run_id, string_agg(k.domain, ',' ORDER BY k.domain)),
       jsonb_build_object('outlets', jsonb_agg(k.domain ORDER BY k.domain), 'open_lookups', sum(k.wayback_failed))
FROM dashboard.links_completeness k                -- the newest check per run and newspaper
JOIN ops.runs r ON r.run_id = k.run_id AND r.status = 'done'
WHERE 'wayback_required' = ANY (k.reasons) AND k.checked_at < now() - interval '7 days'
GROUP BY k.run_id

UNION ALL
SELECT a.rule, a.severity, a.outlet_id, o.domain, a.run_id, a.identity_id, host(i.ip_address), a.raised_at,
       CASE a.rule
         WHEN 'scheduled_run_failed' THEN format('Scheduled run "%s" failed: %s', a.details->>'schedule',
                                                 coalesce(a.details->>'error', 'exit status ' || (a.details->>'exit_status')))
         ELSE format('%s (recorded alert)', a.rule)
       END,
       a.details
FROM ops.alerts a
LEFT JOIN config.outlets o   ON o.outlet_id = a.outlet_id
LEFT JOIN ops.identities i   ON i.identity_id = a.identity_id
WHERE a.resolved_at IS NULL;
COMMENT ON VIEW dashboard.alerts_current IS
  'Alerts that hold right now (APP-5): heartbeat_stopped, error_rate_above_baseline, parse_failure_jump, parser_broken_live, no_new_links, blocks_by_identity, links_incomplete, wayback_due (WB-5), plus every open recorded alert in ops.alerts. Columns: rule, severity (info, warning, error), outlet, run, identity, detected_at, a readable message and the numbers as JSON.';
