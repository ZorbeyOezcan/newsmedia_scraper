-- =============================================================================
-- 10_links_population.sql: which links belong to a date window, which are due
-- =============================================================================
-- Repeatable view file (tools/db_migrate.R re-applies all view files when one
-- changes). These two functions are the single definition of the old rules;
-- changing them is a methodological change (CLAUDE.md section 11a).
-- =============================================================================

DROP FUNCTION IF EXISTS links.eligible_links(date, date, bigint[], boolean) CASCADE;
DROP FUNCTION IF EXISTS links.population(date, date, bigint[]) CASCADE;

-- The population of a window, with the old fail-open rule (L-34): a link
-- belongs to the window if any sitemap listed it with
-- coalesce(publication date, lastmod) inside the window, or with no date at
-- all. Undated links therefore belong to every window, as in the thesis.
CREATE FUNCTION links.population(
  date_from  date,
  date_to    date,
  outlet_ids bigint[] DEFAULT NULL
) RETURNS TABLE (link_id bigint)
LANGUAGE sql STABLE AS $$
  SELECT DISTINCT s.link_id
  FROM links.link_sightings s
  JOIN links.links l ON l.link_id = s.link_id
  WHERE (s.sitemap_date IS NULL OR s.sitemap_date BETWEEN date_from AND date_to)
    AND (outlet_ids IS NULL OR l.outlet_id = ANY (outlet_ids))
$$;
COMMENT ON FUNCTION links.population(date, date, bigint[]) IS
  'Links of a date window (old fail-open filter of 03_urlset_scraper_post_processing.Rmd, L-34): any sighting with coalesce(publication_date, lastmod_date) inside [date_from, date_to], or without any date. Optional outlet filter. For the thesis window it must return the 428,571 URLs of all_links_filtered_by_date.rds.';

-- Links an articles run may claim (old chunk eligibility, A-12): in the
-- window's population; pending or retry (retry links come back
-- automatically; error links never; parse failures only if asked); outlet
-- active and scraped; no active exclusion label (the old cleaner removed
-- excluded URLs from input.rds); not claimed by an unfinished run.
CREATE FUNCTION links.eligible_links(
  date_from              date,
  date_to                date,
  outlet_ids             bigint[] DEFAULT NULL,
  include_parse_failures boolean  DEFAULT false
) RETURNS TABLE (link_id bigint, outlet_id bigint, status text)
LANGUAGE sql STABLE AS $$
  SELECT l.link_id, l.outlet_id, l.status
  FROM links.population(date_from, date_to, outlet_ids) p
  JOIN links.links l    ON l.link_id = p.link_id
  JOIN config.outlets o ON o.outlet_id = l.outlet_id
  WHERE (l.status IN ('pending', 'retry') OR (include_parse_failures AND l.status = 'parse_failure'))
    AND o.status = 'active'
    AND o.scrape_articles
    AND NOT EXISTS (SELECT 1 FROM cleaning.exclusion_labels e
                    WHERE e.link_id = l.link_id AND e.lifted_at IS NULL)
    AND NOT EXISTS (SELECT 1 FROM ops.run_links r
                    WHERE r.link_id = l.link_id AND r.released_at IS NULL)
$$;
COMMENT ON FUNCTION links.eligible_links(date, date, bigint[], boolean) IS
  'Links an articles run may claim (old chunk eligibility, A-12): in links.population(); status pending or retry (parse_failure only if include_parse_failures); outlet active with scrape_articles; no active exclusion label; not claimed by an unfinished run. The stage then samples proportionally per outlet and interleaves round-robin (A-13).';
