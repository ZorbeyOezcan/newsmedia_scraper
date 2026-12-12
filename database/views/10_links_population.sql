-- =============================================================================
-- 10_links_population.sql: which links belong to a date window, which are due
-- =============================================================================
-- Repeatable view file (tools/db_migrate.R re-applies all view files when one
-- changes). These functions are the single definition of the population and
-- eligibility rules; changing them is a methodological change (CLAUDE.md
-- section 11a). The retry back-off (G-10) was decided by Zorbey on 2026-12-09,
-- the edited-later rule of links.population() on 2026-12-11 (LINKS-11).
-- =============================================================================

DROP FUNCTION IF EXISTS links.eligible_links(date, date, bigint[], boolean) CASCADE;
DROP FUNCTION IF EXISTS links.eligible_links(date, date, bigint[], boolean, integer, integer) CASCADE;
DROP FUNCTION IF EXISTS links.population(date, date, bigint[]) CASCADE;
DROP FUNCTION IF EXISTS links.in_backoff(text, integer, timestamptz, integer, integer) CASCADE;

-- The population of a window, with the old fail-open rule (L-34): a link
-- belongs to the window if any sitemap listed it with
-- coalesce(publication date, lastmod) inside the window, or with no date at
-- all. Undated links therefore belong to every window, as in the thesis.
-- Added by Zorbey on 2026-12-11 (TODO LINKS-11; CLAUDE.md section 9 item 5):
-- a link also belongs to the window if a sitemap file whose URL date range
-- overlaps the window lists it with a date after that range and after the
-- window: an article of the window that was edited later (its lastmod moved
-- on). Before, the date filter dropped it from every window it was published
-- in. Such a link can belong to two windows (where it was published and where
-- its lastmod now lies); an article is still scraped and stored only once,
-- because links.links holds each URL once and eligible_links() only hands
-- out pending and retry links (a done link never comes back).
CREATE FUNCTION links.population(
  date_from  date,
  date_to    date,
  outlet_ids bigint[] DEFAULT NULL
) RETURNS TABLE (link_id bigint)
LANGUAGE sql STABLE AS $$
  WITH window_files AS MATERIALIZED (       -- sitemap files dated (by their URL) inside the window
    SELECT n.node_id, n.url_date_to
    FROM links.sitemap_nodes n
    WHERE n.url_date_from <= date_to AND n.url_date_to >= date_from
  )
  SELECT s.link_id
  FROM links.link_sightings s
  JOIN links.links l ON l.link_id = s.link_id
  WHERE (s.sitemap_date IS NULL OR s.sitemap_date BETWEEN date_from AND date_to)
    AND (outlet_ids IS NULL OR l.outlet_id = ANY (outlet_ids))
  UNION
  SELECT s.link_id
  FROM window_files w
  JOIN links.link_sightings s ON s.node_id = w.node_id
  JOIN links.links l ON l.link_id = s.link_id
  WHERE s.sitemap_date > date_to AND s.sitemap_date > w.url_date_to
    AND (outlet_ids IS NULL OR l.outlet_id = ANY (outlet_ids))
$$;
COMMENT ON FUNCTION links.population(date, date, bigint[]) IS
  'Links of a date window. Old fail-open filter of 03_urlset_scraper_post_processing.Rmd (L-34): any sighting with coalesce(publication_date, lastmod_date) inside [date_from, date_to], or without any date. Plus (Zorbey 2026-12-11, LINKS-11): sightings in a sitemap file whose URL date range overlaps the window, dated after that range and after the window (articles of the window edited later). Optional outlet filter. For the thesis window the first rule returns the 428,571 URLs of all_links_filtered_by_date.rds; the second adds none there (the thesis crawl stored no URL dates).';

-- The retry back-off rule in one place (G-10), used by eligible_links and the
-- dashboard views: TRUE while a retry link with at least after_attempts
-- requests is inside its wait after the latest request.
CREATE FUNCTION links.in_backoff(
  status          text,
  attempts        integer,
  last_attempt_at timestamptz,
  after_attempts  integer,
  wait_days       integer
) RETURNS boolean
LANGUAGE sql STABLE AS $$
  SELECT coalesce(
    status = 'retry'
    AND after_attempts IS NOT NULL AND wait_days IS NOT NULL
    AND attempts >= after_attempts
    AND last_attempt_at > now() - make_interval(days => wait_days),
    false)
$$;
COMMENT ON FUNCTION links.in_backoff(text, integer, timestamptz, integer, integer) IS
  'Retry back-off (G-10, Zorbey 2026-12-09): TRUE for a retry link with attempts >= after_attempts whose latest request is less than wait_days old. Never gives a link up: once the wait is over it is eligible again. NULL arguments = no back-off (thesis rule).';

-- Links an articles run may claim (old chunk eligibility, A-12): in the
-- window's population; pending or retry (retry links come back
-- automatically; error links never; parse failures only if asked); outlet
-- active and scraped; no active exclusion label (the old cleaner removed
-- excluded URLs from input.rds); not claimed by an unfinished run.
-- Retry back-off (G-10, Zorbey 2026-12-09: back off, never give up): a retry
-- link with at least backoff_after_attempts requests waits backoff_wait_days
-- after its latest request before it is eligible again. NULL for either
-- (the default) = the thesis rule, every retry link comes back at once. The
-- articles job passes the values from config/settings.yaml
-- (articles.retry_backoff).
CREATE FUNCTION links.eligible_links(
  date_from              date,
  date_to                date,
  outlet_ids             bigint[] DEFAULT NULL,
  include_parse_failures boolean  DEFAULT false,
  backoff_after_attempts integer  DEFAULT NULL,
  backoff_wait_days      integer  DEFAULT NULL
) RETURNS TABLE (link_id bigint, outlet_id bigint, status text)
LANGUAGE sql STABLE AS $$
  SELECT l.link_id, l.outlet_id, l.status
  FROM links.population(date_from, date_to, outlet_ids) p
  JOIN links.links l    ON l.link_id = p.link_id
  JOIN config.outlets o ON o.outlet_id = l.outlet_id
  WHERE (l.status IN ('pending', 'retry') OR (include_parse_failures AND l.status = 'parse_failure'))
    AND o.status = 'active'
    AND o.scrape_articles
    AND NOT links.in_backoff(l.status, l.attempts, l.last_attempt_at, backoff_after_attempts, backoff_wait_days)
    AND NOT EXISTS (SELECT 1 FROM cleaning.exclusion_labels e
                    WHERE e.link_id = l.link_id AND e.lifted_at IS NULL)
    AND NOT EXISTS (SELECT 1 FROM ops.run_links r
                    WHERE r.link_id = l.link_id AND r.released_at IS NULL)
$$;
COMMENT ON FUNCTION links.eligible_links(date, date, bigint[], boolean, integer, integer) IS
  'Links an articles run may claim (old chunk eligibility, A-12): in links.population(); status pending or retry (parse_failure only if include_parse_failures); outlet active with scrape_articles; no active exclusion label; not claimed by an unfinished run; not waiting in the retry back-off (G-10: links.in_backoff, off when the back-off arguments are NULL). The stage then samples proportionally per outlet and interleaves round-robin (A-13).';
