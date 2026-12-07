-- =============================================================================
-- 80_dashboard_run_report.sql: the report of one run, per outlet (AUTO-2)
-- =============================================================================
-- dashboard.run_report(run_id): one row per outlet of the run with what the run
-- did there (requests by result, articles, paywalled teasers, parse failures,
-- blocks, links seen and new), its success rate, and the same outlet's average
-- success rate over its previous 5 runs of the same kind (the baseline), so a
-- drop is visible at once. Covers the whole run (the old summary covered only
-- the part after the last checkpoint, Q-32). Jobs print it at the end
-- (core/runs.R run_report); the dashboard shows it per run.
-- Success = request routed to article (articles stage) or crawl (links stage).
-- =============================================================================

DROP FUNCTION IF EXISTS dashboard.run_report(bigint);

CREATE FUNCTION dashboard.run_report(p_run_id bigint)
RETURNS TABLE (run_id bigint, kind text, outlet_id bigint, domain text, requests bigint, succeeded bigint,
               errors bigint, retries bigint, parse_failures bigint, no_response bigint, articles bigint,
               paywalled bigint, blocks bigint, links_seen bigint, new_links bigint, success_rate numeric,
               baseline_success_rate numeric, baseline_runs integer)
LANGUAGE sql STABLE AS $$
  WITH this AS (SELECT r.run_id, r.kind, r.started_at FROM ops.runs r WHERE r.run_id = p_run_id),
  prev AS (                                          -- the 5 previous runs of the same kind, per outlet
    SELECT q.outlet_id, q.run_id,
           row_number() OVER (PARTITION BY q.outlet_id ORDER BY ru.started_at DESC) AS k,
           count(*) FILTER (WHERE q.route IN ('article', 'crawl'))::numeric / nullif(count(*), 0) AS rate
    FROM ops.requests q
    JOIN ops.runs ru ON ru.run_id = q.run_id
    JOIN this t ON ru.kind = t.kind AND ru.started_at < t.started_at AND ru.run_id <> t.run_id
    WHERE q.outlet_id IS NOT NULL
    GROUP BY q.outlet_id, q.run_id, ru.started_at),
  base AS (SELECT p.outlet_id, round(avg(p.rate), 3) AS rate, count(*)::integer AS n FROM prev p WHERE p.k <= 5 GROUP BY p.outlet_id),
  req AS (SELECT q.outlet_id, count(*) AS requests,
                 count(*) FILTER (WHERE q.route IN ('article', 'crawl')) AS succeeded,
                 count(*) FILTER (WHERE q.route = 'error') AS errors,
                 count(*) FILTER (WHERE q.route = 'retry') AS retries,
                 count(*) FILTER (WHERE q.route = 'parse_failure') AS parse_failures,
                 count(*) FILTER (WHERE q.status_code IS NULL) AS no_response
          FROM ops.requests q WHERE q.run_id = p_run_id GROUP BY q.outlet_id),
  art AS (SELECT l.outlet_id, count(*) AS articles, count(*) FILTER (WHERE a.paywall) AS paywalled
          FROM articles.articles a JOIN links.links l ON l.link_id = a.link_id WHERE a.run_id = p_run_id GROUP BY l.outlet_id),
  blk AS (SELECT b.outlet_id, count(*) AS blocks FROM ops.blocks b WHERE b.run_id = p_run_id GROUP BY b.outlet_id),
  lnk AS (SELECT l.outlet_id, count(DISTINCT s.link_id) AS links_seen,
                 count(DISTINCT s.link_id) FILTER (WHERE l.first_seen_run_id = p_run_id) AS new_links
          FROM links.link_sightings s JOIN links.links l ON l.link_id = s.link_id WHERE s.run_id = p_run_id GROUP BY l.outlet_id),
  outlets AS (SELECT req.outlet_id FROM req UNION SELECT art.outlet_id FROM art
              UNION SELECT blk.outlet_id FROM blk UNION SELECT lnk.outlet_id FROM lnk)
  SELECT t.run_id, t.kind, o.outlet_id, c.domain,
         coalesce(req.requests, 0), coalesce(req.succeeded, 0), coalesce(req.errors, 0), coalesce(req.retries, 0),
         coalesce(req.parse_failures, 0), coalesce(req.no_response, 0), coalesce(art.articles, 0), coalesce(art.paywalled, 0),
         coalesce(blk.blocks, 0), coalesce(lnk.links_seen, 0), coalesce(lnk.new_links, 0),
         round(req.succeeded::numeric / nullif(req.requests, 0), 3),
         base.rate, coalesce(base.n, 0)
  FROM outlets o
  CROSS JOIN this t
  JOIN config.outlets c ON c.outlet_id = o.outlet_id
  LEFT JOIN req  ON req.outlet_id = o.outlet_id
  LEFT JOIN art  ON art.outlet_id = o.outlet_id
  LEFT JOIN blk  ON blk.outlet_id = o.outlet_id
  LEFT JOIN lnk  ON lnk.outlet_id = o.outlet_id
  LEFT JOIN base ON base.outlet_id = o.outlet_id
  WHERE o.outlet_id IS NOT NULL
  ORDER BY c.domain
$$;
COMMENT ON FUNCTION dashboard.run_report(bigint) IS
  'Report of one run per outlet (AUTO-2): requests by result, articles, paywalled, parse failures, blocks, links seen/new, success rate and the outlet''s baseline (average over its previous 5 runs of the same kind). Covers the whole run (Q-32).';
