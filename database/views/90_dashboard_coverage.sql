-- =============================================================================
-- 90_dashboard_coverage.sql: coverage per outlet and day, what is missing (DB-6)
-- =============================================================================
-- Read functions for the dashboard's Overview and Analytics tabs (APP-2,
-- APP-3) and the links form (APP-4/APP-7):
--   dashboard.link_day(...)              the day a link belongs to
--   dashboard.link_status_daily(from, to) links per outlet x day by status
--   dashboard.articles_daily(from, to)   current articles per outlet x day
--   dashboard.failure_reasons(from, to)  why links of a window failed
--   dashboard.missing_links(from, to, outlet_ids)  the open links, for export
--   dashboard.links_crawled_outlets      which outlet's links are complete for which window (LINKS-8)
-- A link's day is its news:publication_date, else the first lastmod a sitemap
-- gave for it (the closest to publication), in the sitemaps' own date. Links
-- without any date have no day: they are counted per window by
-- dashboard.queue_for_window() (fail-open population), not per day.
-- =============================================================================

DROP FUNCTION IF EXISTS dashboard.link_day(date, date) CASCADE;
DROP FUNCTION IF EXISTS dashboard.link_status_daily(date, date) CASCADE;
DROP FUNCTION IF EXISTS dashboard.articles_daily(date, date) CASCADE;
DROP FUNCTION IF EXISTS dashboard.failure_reasons(date, date) CASCADE;
DROP FUNCTION IF EXISTS dashboard.missing_links(date, date, bigint[]) CASCADE;
DROP VIEW IF EXISTS dashboard.links_crawled_outlets CASCADE;

CREATE FUNCTION dashboard.link_day(publication_date date, lastmod_first date) RETURNS date
LANGUAGE sql IMMUTABLE AS $$ SELECT coalesce(publication_date, lastmod_first) $$;
COMMENT ON FUNCTION dashboard.link_day(date, date) IS
  'The day a link belongs to on the dashboard: its news:publication_date, else the first lastmod a sitemap listed for it. NULL for undated links.';

CREATE FUNCTION dashboard.link_status_daily(date_from date, date_to date)
RETURNS TABLE (
  outlet_id     bigint,
  domain        text,
  day           date,
  links         bigint,
  done          bigint,
  parse_failure bigint,
  error         bigint,
  retry         bigint,
  pending       bigint,
  excluded      bigint
)
LANGUAGE sql STABLE AS $$
  WITH l AS (
    SELECT l.outlet_id, l.status, dashboard.link_day(l.publication_date, l.lastmod_first) AS day,
           EXISTS (SELECT 1 FROM cleaning.exclusion_labels e
                   WHERE e.link_id = l.link_id AND e.lifted_at IS NULL) AS is_excluded
    FROM links.links l
    WHERE dashboard.link_day(l.publication_date, l.lastmod_first) BETWEEN date_from AND date_to
  )
  SELECT o.outlet_id, o.domain, l.day,
         count(*),
         count(*) FILTER (WHERE NOT l.is_excluded AND l.status = 'done'),
         count(*) FILTER (WHERE NOT l.is_excluded AND l.status = 'parse_failure'),
         count(*) FILTER (WHERE NOT l.is_excluded AND l.status = 'error'),
         count(*) FILTER (WHERE NOT l.is_excluded AND l.status = 'retry'),
         count(*) FILTER (WHERE NOT l.is_excluded AND l.status = 'pending'),
         count(*) FILTER (WHERE l.is_excluded)
  FROM l JOIN config.outlets o ON o.outlet_id = l.outlet_id
  GROUP BY o.outlet_id, o.domain, l.day
$$;
COMMENT ON FUNCTION dashboard.link_status_daily(date, date) IS
  'Links per outlet and day (dashboard.link_day) inside [date_from, date_to], by status (done, parse_failure, error, retry, pending; excluded links counted apart). Feeds the coverage heatmap and the missing view (APP-2, APP-3).';

CREATE FUNCTION dashboard.articles_daily(date_from date, date_to date)
RETURNS TABLE (outlet_id bigint, domain text, day date, articles bigint, paywalled bigint)
LANGUAGE sql STABLE AS $$
  SELECT o.outlet_id, o.domain, a.published_date_berlin,
         count(*), count(*) FILTER (WHERE a.paywall)
  FROM articles.articles a
  JOIN links.links l    ON l.link_id = a.link_id
  JOIN config.outlets o ON o.outlet_id = l.outlet_id
  WHERE a.is_current AND a.published_date_berlin BETWEEN date_from AND date_to
  GROUP BY o.outlet_id, o.domain, a.published_date_berlin
$$;
COMMENT ON FUNCTION dashboard.articles_daily(date, date) IS
  'Current articles per outlet and publication day (Europe/Berlin) inside [date_from, date_to], with the paywalled teasers among them. Exclusion labels are not applied (the cleaned corpus is cleaning.corpus).';

CREATE FUNCTION dashboard.failure_reasons(date_from date, date_to date)
RETURNS TABLE (outlet_id bigint, domain text, status text, reason text, links bigint)
LANGUAGE sql STABLE AS $$
  SELECT o.outlet_id, o.domain, l.status, coalesce(l.status_reason, 'unknown'), count(*)
  FROM links.population(date_from, date_to) p
  JOIN links.links l    ON l.link_id = p.link_id
  JOIN config.outlets o ON o.outlet_id = l.outlet_id
  WHERE l.status IN ('error', 'retry', 'parse_failure')
    AND NOT EXISTS (SELECT 1 FROM cleaning.exclusion_labels e WHERE e.link_id = l.link_id AND e.lifted_at IS NULL)
  GROUP BY o.outlet_id, o.domain, l.status, l.status_reason
$$;
COMMENT ON FUNCTION dashboard.failure_reasons(date, date) IS
  'Why links of a window are not done: per outlet, status (error, retry, parse_failure) and the outcome label of the attempt that set it (http_error_403, bot_detected, ...). Excluded links are left out.';

CREATE FUNCTION dashboard.missing_links(date_from date, date_to date, outlet_ids bigint[] DEFAULT NULL)
RETURNS TABLE (link_id bigint, domain text, url text, day date, status text, reason text,
               attempts integer, last_attempt_at timestamptz)
LANGUAGE sql STABLE AS $$
  SELECT l.link_id, o.domain, l.url, dashboard.link_day(l.publication_date, l.lastmod_first),
         l.status, l.status_reason, l.attempts, l.last_attempt_at
  FROM links.population(date_from, date_to, outlet_ids) p
  JOIN links.links l    ON l.link_id = p.link_id
  JOIN config.outlets o ON o.outlet_id = l.outlet_id
  WHERE l.status IN ('pending', 'retry', 'error', 'parse_failure')
    AND NOT EXISTS (SELECT 1 FROM cleaning.exclusion_labels e WHERE e.link_id = l.link_id AND e.lifted_at IS NULL)
$$;
COMMENT ON FUNCTION dashboard.missing_links(date, date, bigint[]) IS
  'Every link of a window (links.population, optional outlet filter) that is not done and not excluded: never attempted (pending), in retry, in error or a parse failure, with the reason and attempts. The export of the missing view (APP-3).';

-- A domain counts as collected for a run's window only if its links are certainly
-- complete (LINKS-8, Zorbey 2026-12-10): the newest completeness check of the run
-- says complete, or Zorbey accepted it (dashboard.links_completeness). Incomplete,
-- failed and unverified domains are offered again by the links form. A run without
-- any check counts only if it is the imported thesis crawl (legacy; checked by hand
-- with the heatmaps then): there a domain counts when every crawled sitemap finished
-- or a link of it was found. Sitemaps excluded at input are not crawls of the window.
CREATE VIEW dashboard.links_crawled_outlets AS
WITH checked AS (
  SELECT k.run_id, k.outlet_id, k.collected FROM dashboard.links_completeness k
),
legacy AS (
  SELECT r.run_id, r.window_from, r.window_to, r.finished_at, s.outlet_id, c.status,
         EXISTS (SELECT 1 FROM links.sitemap_nodes n JOIN links.link_sightings ls ON ls.node_id = n.node_id
                 WHERE n.crawl_id = c.crawl_id) AS found_links
  FROM ops.runs r
  JOIN links.sitemap_crawls c ON c.run_id = r.run_id
  JOIN config.sitemaps s      ON s.sitemap_id = c.sitemap_id
  WHERE r.kind = 'links' AND r.status = 'done' AND r.window_from IS NOT NULL
    AND coalesce((r.parameters->>'legacy')::boolean, false)
    AND NOT EXISTS (SELECT 1 FROM checked x WHERE x.run_id = r.run_id)
    AND c.status <> 'excluded_at_input'
)
SELECT o.outlet_id, o.domain, k.run_id, k.window_from, k.window_to, k.finished_at
FROM legacy k
JOIN config.outlets o ON o.outlet_id = k.outlet_id
GROUP BY o.outlet_id, o.domain, k.run_id, k.window_from, k.window_to, k.finished_at
HAVING bool_and(k.status = 'fully_processed') OR bool_or(k.found_links)
UNION ALL
SELECT o.outlet_id, o.domain, r.run_id, r.window_from, r.window_to, r.finished_at
FROM checked x
JOIN ops.runs r       ON r.run_id = x.run_id
JOIN config.outlets o ON o.outlet_id = x.outlet_id
WHERE x.collected;
COMMENT ON VIEW dashboard.links_crawled_outlets IS
  'Which outlet had its links collected for which window: one row per outlet and main links run whose newest completeness check says complete or accepted (LINKS-8; a retry pass is judged with its main run). Runs without a check count only if they are the imported thesis crawl (every crawled sitemap finished or a link found). The links form uses it for "already collected" (APP-7).';
