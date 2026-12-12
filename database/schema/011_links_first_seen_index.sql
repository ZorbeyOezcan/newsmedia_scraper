-- =============================================================================
-- 011_links_first_seen_index.sql: find the links a run found first (LINKS-4)
-- =============================================================================
-- dashboard.links_windows counts, per links run, the links it found first and
-- how many of them an earlier crawl missed (late sitemap entries). Without an
-- index every run row would scan all links.
-- =============================================================================

CREATE INDEX links_first_seen_run_idx ON links.links (first_seen_run_id);
