-- =============================================================================
-- 010_live_parser_check.sql: the live parser test (TODO ART-9)
-- =============================================================================
-- The offline robustness check (ART-6) only uses stored 2025 pages, so it
-- cannot tell whether a parser works on today's HTML. The live test fetches a
-- few article pages per active outlet (through the VPN gate and the normal
-- HTTP client) and runs the outlet's parser on them.
-- 1. ops.requests gets the stage parser_check. Those requests leave the link
--    queue untouched: they carry no link_id (the link is in
--    ops.parser_checks.details), so the uploader changes no status or attempt
--    count.
-- 2. ops.parser_checks gets the live counts per outlet.
-- =============================================================================

ALTER TABLE ops.requests
  DROP CONSTRAINT requests_stage_valid,
  ADD CONSTRAINT requests_stage_valid CHECK (stage IN (
    'links', 'articles', 'discovery', 'paywall_setup', 'paperboy_fallback', 'raw_fetch', 'parser_check', 'other'));
COMMENT ON COLUMN ops.requests.stage IS 'links (sitemaps, Wayback), articles, discovery (Phase 1 robots/sitemaps), parser_check (live parser test, ART-9: no link_id, the link queue stays untouched), paywall_setup, paperboy_fallback, raw_fetch, other.';

ALTER TABLE ops.parser_checks
  ADD COLUMN live_pages       integer,
  ADD COLUMN live_fetched     integer,
  ADD COLUMN live_ok_chosen   integer,
  ADD COLUMN live_ok_paperboy integer,
  ADD COLUMN live_ok_thesis   integer,
  ADD COLUMN live_same_text   integer,
  ADD CONSTRAINT parser_checks_live CHECK (
    (live_pages IS NULL OR live_pages >= 0)
    AND (live_fetched IS NULL OR live_fetched BETWEEN 0 AND live_pages)
    AND (live_ok_chosen IS NULL OR live_ok_chosen BETWEEN 0 AND live_fetched)
    AND (live_ok_paperboy IS NULL OR live_ok_paperboy BETWEEN 0 AND live_fetched)
    AND (live_ok_thesis IS NULL OR live_ok_thesis BETWEEN 0 AND live_fetched)
    AND (live_same_text IS NULL OR live_same_text BETWEEN 0 AND live_fetched));
COMMENT ON COLUMN ops.parser_checks.live_pages       IS 'Live test (ART-9): article pages requested for this outlet. NULL when the run had no live test.';
COMMENT ON COLUMN ops.parser_checks.live_fetched     IS 'Live test: pages that came back with HTTP 200 and were not a bot page.';
COMMENT ON COLUMN ops.parser_checks.live_ok_chosen   IS 'Live test: fetched pages the articles stage would store as an article (the outlet''s chosen parser found date and text).';
COMMENT ON COLUMN ops.parser_checks.live_ok_paperboy IS 'Live test: fetched pages on which today''s vendored paperboy parser found a date and a text.';
COMMENT ON COLUMN ops.parser_checks.live_ok_thesis   IS 'Live test: fetched pages on which the thesis parser found a date and a text (NULL without a thesis parser).';
COMMENT ON COLUMN ops.parser_checks.live_same_text   IS 'Live test: fetched pages on which the thesis and paperboy parsers found the identical text.';
