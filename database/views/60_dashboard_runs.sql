-- =============================================================================
-- 60_dashboard_runs.sql: run history and outcome summary per run
-- =============================================================================
-- Translates func_11_compare_chunk_runs() and func_11_summarize_http_responses()
-- (A-41). The summary now covers the whole run, not only the part after the
-- last checkpoint (Q-32).
-- =============================================================================

DROP VIEW IF EXISTS dashboard.run_outcomes CASCADE;
DROP VIEW IF EXISTS dashboard.run_history CASCADE;

CREATE VIEW dashboard.run_history AS
SELECT r.run_id,
       r.kind,
       r.status,
       r.label,
       r.legacy_chunk,
       r.window_from,
       r.window_to,
       r.outlets,
       r.parameters,
       r.started_by,
       r.created_at,
       r.started_at,
       r.finished_at,
       coalesce(r.finished_at, now()) - r.started_at              AS duration,
       r.heartbeat_at,
       rl.claimed                                                  AS links_claimed,
       rl.skipped                                                  AS links_skipped,
       q.requests,
       q.to_article,
       q.to_error,
       q.to_parse_failure,
       q.to_retry,
       a.articles,
       pf.parse_failures,
       b.blocks,
       round(a.articles::numeric / nullif(rl.claimed, 0), 4)       AS chunk_success_rate,
       r.error_message
FROM ops.runs r
LEFT JOIN LATERAL (
  SELECT count(*) AS claimed, count(*) FILTER (WHERE x.result_status = 'skipped') AS skipped
  FROM ops.run_links x WHERE x.run_id = r.run_id) rl ON true
LEFT JOIN LATERAL (
  SELECT count(*)                                       AS requests,
         count(*) FILTER (WHERE x.route = 'article')       AS to_article,
         count(*) FILTER (WHERE x.route = 'error')         AS to_error,
         count(*) FILTER (WHERE x.route = 'parse_failure') AS to_parse_failure,
         count(*) FILTER (WHERE x.route = 'retry')         AS to_retry
  FROM ops.requests x WHERE x.run_id = r.run_id) q ON true
LEFT JOIN LATERAL (
  SELECT count(*) AS articles FROM articles.articles x WHERE x.run_id = r.run_id) a ON true
LEFT JOIN LATERAL (
  SELECT count(*) AS parse_failures FROM articles.parse_failures x WHERE x.run_id = r.run_id) pf ON true
LEFT JOIN LATERAL (
  SELECT count(*) AS blocks FROM ops.blocks x WHERE x.run_id = r.run_id) b ON true;
COMMENT ON VIEW dashboard.run_history IS
  'One row per run: settings, timing, claimed and skipped links, requests by route, articles, parse failures, blocks, and the chunk success rate = articles / links claimed (old func_11_compare_chunk_runs, A-41).';

CREATE VIEW dashboard.run_outcomes AS
SELECT q.run_id,
       q.stage,
       q.outcome,
       q.route,
       count(*)                                                        AS requests,
       round(count(*)::numeric / sum(count(*)) OVER (PARTITION BY q.run_id), 4) AS share
FROM ops.requests q
GROUP BY q.run_id, q.stage, q.outcome, q.route;
COMMENT ON VIEW dashboard.run_outcomes IS
  'Requests per run by outcome and route, with their share of the run (old func_11_summarize_http_responses, now for the whole run, Q-32).';
