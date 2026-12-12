-- =============================================================================
-- 014_sitemap_pages_holiday_weeks.sql: numbered sitemap pages, holiday weeks (TODO LINKS-12)
-- =============================================================================
-- Zorbey, 2026-12-11: "add paging for heise, let holiday weeks pass".
-- (a) heise.de's sitemap index answers 404 since 2025 and nothing lists its
--     section sitemaps any more, but they still exist as numbered pages
--     (/news/sitemap.xml?page=2, 3, ...; 10,000 links a page, newest first).
--     The thesis found them through the index. New column
--     config.sitemaps.pagination: the query parameter of such pages; the
--     links crawl follows page 2, 3, ... (pipeline/1_links/pages.R). Each
--     fetched page is a node of the crawl (pagination_group = the sitemap URL,
--     pagination_index = the page number); the request past the last page
--     (404/410) is recorded without a node.
-- (b) weeks with a holiday (links.completeness.holiday_weeks in
--     config/settings.yaml) are no longer judged for their volume or for days
--     without links: links.completeness() reports them as a warning
--     (holiday_weeks), database/views/15_links_completeness.sql. zero_days now
--     counts only days outside holiday weeks.
-- =============================================================================

ALTER TABLE config.sitemaps
  ADD COLUMN pagination text,
  ADD CONSTRAINT sitemaps_pagination_param CHECK (pagination IS NULL OR pagination ~ '^[A-Za-z_][A-Za-z0-9_]*$');

COMMENT ON COLUMN config.sitemaps.pagination IS 'Query parameter of numbered pages of this top-level sitemap (e.g. page: url?page=2, 3, ...), or NULL. The crawl follows the pages until one reaches past the window (pages newest or oldest first), is shorter than the first, empty or a repeat of the previous one, or answers 404/410 (the end). From config/sitemaps.yaml (pagination:); added 2026-12-11 for heise.de (TODO LINKS-12).';

COMMENT ON COLUMN links.completeness_checks.zero_days IS 'Days of the window without any link dated on that day, outside holiday weeks (since 2026-12-11; holiday weeks: links.completeness.holiday_weeks, listed in details.holiday_days_without_links).';
COMMENT ON COLUMN links.completeness_checks.low_weeks IS 'Weeks (the Monday, YYYY-MM-DD) with at least 4 days in the window and fewer than half (links.completeness.week_min_share) of the usual links for their days. Links edited later count spread evenly over the days of their sitemap file in the window. Holiday weeks are not judged (since 2026-12-11; listed in details.holiday_weeks). NULL for checks made before 2026-12-11 (migration 013).';
COMMENT ON COLUMN links.completeness_checks.warnings IS 'Codes that do not block on their own: sitemap_not_xml (a configured top-level file is not a sitemap, e.g. an RSS feed), no_reference, undated, wayback_skipped, dates_after_window (many links in sitemap files not dated inside the window carry a later date: mostly newer articles of rolling sitemaps; they belong to a later window), holiday_weeks (a holiday week had too few links or days without links; not judged, Zorbey 2026-12-11).';
COMMENT ON COLUMN links.completeness_checks.details IS 'Evidence: failed files with their outcome (failed_roots, failed_files), links per week and per month with their share of the usual volume (weeks, months; holiday weeks marked holiday), days without links, and in holiday weeks the low weeks and days without links that were not judged (holiday_weeks, holiday_days_without_links).';
