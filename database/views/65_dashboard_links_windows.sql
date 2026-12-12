-- =============================================================================
-- 65_dashboard_links_windows.sql: crawled windows and late sitemap entries (LINKS-4)
-- =============================================================================
-- Every finished links run (retry passes included) with its window, how long
-- after the window's end it was crawled, and how many links it found late:
-- links first found by this run whose sitemap date lies inside the window of
-- an EARLIER finished links run that covered the same outlet. Those are the
-- entries an earlier crawl missed (listed after it, or with a lastmod that
-- moved), so the re-check lag and window overlap (pipeline/1_links/windows.R)
-- can be chosen from data.
-- =============================================================================

DROP VIEW IF EXISTS dashboard.links_windows CASCADE;

CREATE VIEW dashboard.links_windows AS
SELECT r.run_id,
       r.parent_run_id,
       r.label,
       r.window_from,
       r.window_to,
       r.outlets,
       r.started_by,
       r.started_at,
       r.finished_at,
       (r.started_at AT TIME ZONE 'Europe/Berlin')::date - r.window_to AS crawl_lag_days,
       n.new_links,
       late.late_links
FROM ops.runs r
CROSS JOIN LATERAL (
  SELECT count(*) AS new_links FROM links.links l WHERE l.first_seen_run_id = r.run_id
) n
-- driven by the earlier runs: no earlier finished links run = nothing to scan
CROSS JOIN LATERAL (
  SELECT count(DISTINCT s.link_id) AS late_links
  FROM ops.runs e
  JOIN links.link_sightings s ON s.run_id = r.run_id AND s.sitemap_date BETWEEN e.window_from AND e.window_to
  JOIN links.links l          ON l.link_id = s.link_id AND l.first_seen_run_id = r.run_id
  JOIN config.outlets o       ON o.outlet_id = l.outlet_id
  WHERE e.kind = 'links' AND e.status = 'done' AND e.run_id < r.run_id AND e.window_from IS NOT NULL
    AND (e.outlets IS NULL OR o.domain = ANY (e.outlets))
) late
WHERE r.kind = 'links' AND r.status = 'done';
COMMENT ON VIEW dashboard.links_windows IS
  'Finished links runs (LINKS-4): window, crawl lag (days between the window end and the crawl, Berlin date), new_links (first found by this run) and late_links (new links whose sitemap date is inside the window of an earlier finished links run that covered the outlet: entries that crawl missed). Used to choose the overlap and re-check lag (pipeline/1_links/windows.R).';
