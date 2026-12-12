-- =============================================================================
-- 016_links_wayback_pass.sql: a Wayback-only pass for a finished links run (TODO LINKS-18)
-- =============================================================================
-- 2026-12-12: run 166 (2025-03-01 – 2025-12-31) got 429 (too many requests)
-- from the Wayback Machine after 5.5 h of Wayback steps and left most of its
-- Wayback lookups undone, and nothing could do them later. A Wayback pass
-- (jobs/run_links.R --wayback-of <run>) is a run of its own (parent_run_id =
-- the main run, parameters.pass = 'wayback') whose crawls have pass
-- 'wayback': it looks up the files the main run left open and crawls what
-- the archived versions add, like the main run's own Wayback steps and
-- second crawl. links.completeness() counts it with the main run
-- (links.wayback_lookups(), database/views/15_links_completeness.sql).
-- Which links count does not change.
-- =============================================================================

ALTER TABLE links.sitemap_crawls
  DROP CONSTRAINT sitemap_crawls_pass_valid,
  ADD CONSTRAINT sitemap_crawls_pass_valid CHECK (pass IN ('main', 'retry', 'wayback'));

COMMENT ON COLUMN links.sitemap_crawls.pass IS 'main; retry (second pass over block-flagged requests with a new IP and new user agents, L-33); wayback (since 2026-12-12, LINKS-18: a Wayback-only pass of a finished run, --wayback-of: the Wayback lookups the main run left open, then a crawl of what they add).';
