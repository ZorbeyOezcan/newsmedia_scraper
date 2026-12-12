-- =============================================================================
-- 013_links_completeness_weeks.sql: weekly volume check, links edited later (TODO LINKS-11)
-- =============================================================================
-- Zorbey, 2026-12-11, answering the LINKS-8 follow-ups:
-- (b) the volume of a newspaper is judged per week and per month (half its
--     usual volume each), no longer by the run's median month: new column
--     low_weeks next to low_months;
-- (c) links of a sitemap file whose URL date range overlaps the window, dated
--     after that range (articles of the window edited later), now belong to
--     the window (links.population(), database/views/10_links_population.sql):
--     new column links_edited. An article scraped cleanly is never scraped or
--     stored again (links.links holds each URL once; only pending and retry
--     links are handed out).
-- Existing rows keep NULL in both columns (checked before this change).
-- =============================================================================

ALTER TABLE links.completeness_checks
  ADD COLUMN low_weeks    text[],
  ADD COLUMN links_edited integer,
  ADD CONSTRAINT completeness_checks_links_edited CHECK (coalesce(links_edited, 0) >= 0);

COMMENT ON COLUMN links.completeness_checks.low_weeks     IS 'Weeks (the Monday, YYYY-MM-DD) with at least 4 days in the window and fewer than half (links.completeness.week_min_share) of the usual links for their days. Links edited later count spread evenly over the days of their sitemap file in the window. NULL for checks made before 2026-12-11 (migration 013).';
COMMENT ON COLUMN links.completeness_checks.links_edited  IS 'Of links_window, those that belong to the window only because a sitemap file dated inside it lists them with a later date (edited after the window; Zorbey 2026-12-11). NULL for checks made before 2026-12-11.';
COMMENT ON COLUMN links.completeness_checks.links_window  IS 'Unique links the run (and its retry passes) found for the window (the links.population() rule): dated inside it, undated, or (since 2026-12-11) dated after it in a sitemap file dated inside it (links_edited).';
COMMENT ON COLUMN links.completeness_checks.links_dated   IS 'Of links_window, those that can be placed in the window: by their date, or (edited later) by the date range of their sitemap file.';
COMMENT ON COLUMN links.completeness_checks.links_after   IS 'Links the run found only with a date after the window end, in sitemap files not dated inside the window (mostly newer articles in rolling sitemaps): not in the window''s population; they belong to a later window.';
COMMENT ON COLUMN links.completeness_checks.per_day       IS 'links_dated per day of the window.';
COMMENT ON COLUMN links.completeness_checks.low_months    IS 'Months (YYYY-MM) with at least 7 days in the window and fewer than half (links.completeness.month_min_share) of the usual links for their days. Before 2026-12-11 also required: below 60 % of the run''s median month.';
COMMENT ON COLUMN links.completeness_checks.zero_days     IS 'Days of the window without any link dated on that day.';
COMMENT ON COLUMN links.completeness_checks.reasons       IS 'Codes that make it incomplete or failed: no_sitemap_for_window, sitemap_unreachable (a configured top-level sitemap failed: moved, blocked), files_failed (sitemap files inside the tree failed), retry_open (blocked files not yet retried successfully), crawl_failed (a crawl ended as total_error, e.g. stopped run), wayback_failed (Wayback lookups or snapshot downloads failed or never happened), no_links, too_few_links (links per day of the whole window below half the usual volume), low_weeks and low_months (weeks or months below half the usual volume), days_without_links (days without any link for a newspaper that usually lists many a day).';
COMMENT ON COLUMN links.completeness_checks.warnings      IS 'Codes that do not block on their own: sitemap_not_xml (a configured top-level file is not a sitemap, e.g. an RSS feed), no_reference, undated, wayback_skipped, dates_after_window (many links in sitemap files not dated inside the window carry a later date: mostly newer articles of rolling sitemaps; they belong to a later window).';
COMMENT ON COLUMN links.completeness_checks.details       IS 'Evidence: failed files with their outcome (failed_roots, failed_files), links per week and per month with their share of the usual volume (weeks, months), days without links.';
