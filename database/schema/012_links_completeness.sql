-- =============================================================================
-- 012_links_completeness.sql: the completeness check of a links run (TODO LINKS-8)
-- =============================================================================
-- Zorbey, 2026-12-10: a newspaper must never count as collected for a window
-- unless it is certain that everything its sitemaps list for that window was
-- crawled. Run 157 had ticked off newspapers whose sitemap answered 404 (crawl
-- "fully_processed", Q-08) or that found a few links where hundreds a day are
-- usual. The old code's safeguard was a human looking at the per-domain
-- overview and the daily heatmap with zero-link days in red (L-35); this
-- table stores the same judgement made by the code: one row per newspaper
-- and check of a main links run, written when the run (or one of its retry
-- passes) ends, by links.completeness() (database/views/15_links_completeness.sql).
-- A row is never changed: a later check (after a retry pass) or Zorbey's
-- acceptance (tools/links_accept.R) adds a row, and the newest row of a
-- (run, outlet) is the one that counts (dashboard.links_completeness).
-- =============================================================================

CREATE TABLE links.completeness_checks (
  check_id            bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  run_id              bigint NOT NULL REFERENCES ops.runs (run_id),
  outlet_id           bigint NOT NULL REFERENCES config.outlets (outlet_id),
  checked_at          timestamptz NOT NULL DEFAULT now(),
  checked_by_run_id   bigint REFERENCES ops.runs (run_id),
  verdict             text NOT NULL,
  reasons             text[] NOT NULL DEFAULT '{}',
  warnings            text[] NOT NULL DEFAULT '{}',
  window_from         date NOT NULL,
  window_to           date NOT NULL,
  sitemaps            integer,
  sitemaps_ok         integer,
  sitemaps_retry      integer,
  sitemaps_failed     integer,
  roots_failed        integer,
  files_failed        integer,
  wayback_lookups     integer,
  wayback_failed      integer,
  links_window        integer,
  links_dated         integer,
  links_undated       integer,
  links_after         integer,
  per_day             numeric,
  expected_per_day    numeric,
  reference_days      integer,
  reference_from      date,
  reference_to        date,
  share               numeric,
  zero_days           integer,
  low_months          text[],
  details             jsonb,
  settings            jsonb,
  note                text,
  created_at          timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT completeness_checks_verdict_valid CHECK (verdict IN ('complete', 'incomplete', 'failed', 'unverified', 'accepted')),
  CONSTRAINT completeness_checks_window CHECK (window_from <= window_to),
  CONSTRAINT completeness_checks_counts CHECK (
    coalesce(sitemaps, 0) >= 0 AND coalesce(sitemaps_ok, 0) >= 0 AND coalesce(sitemaps_retry, 0) >= 0
    AND coalesce(sitemaps_failed, 0) >= 0 AND coalesce(roots_failed, 0) >= 0 AND coalesce(files_failed, 0) >= 0
    AND coalesce(wayback_lookups, 0) >= 0 AND coalesce(wayback_failed, 0) BETWEEN 0 AND coalesce(wayback_lookups, 0)
    AND coalesce(links_window, 0) >= 0 AND coalesce(links_dated, 0) >= 0 AND coalesce(links_undated, 0) >= 0
    AND coalesce(links_after, 0) >= 0 AND coalesce(zero_days, 0) >= 0 AND coalesce(reference_days, 0) >= 0),
  CONSTRAINT completeness_checks_complete_has_no_reasons CHECK (verdict NOT IN ('complete', 'unverified') OR cardinality(reasons) = 0),
  CONSTRAINT completeness_checks_problem_has_reasons CHECK (verdict NOT IN ('incomplete', 'failed') OR cardinality(reasons) > 0),
  CONSTRAINT completeness_checks_accepted_has_note CHECK (verdict <> 'accepted' OR (note IS NOT NULL AND btrim(note) <> ''))
);
CREATE INDEX completeness_checks_run_outlet_idx ON links.completeness_checks (run_id, outlet_id, check_id DESC);
CREATE INDEX completeness_checks_outlet_idx ON links.completeness_checks (outlet_id, check_id DESC);

COMMENT ON TABLE  links.completeness_checks IS 'Completeness check of a main links run per newspaper (LINKS-8, Zorbey 2026-12-10; replaces looking at the old overview and zero-day heatmap, L-35). Written by links.completeness() when the run or a retry pass of it ends, or by tools/links_accept.R. Never changed: the newest row of a (run, outlet) counts. Only complete and accepted newspapers count as collected (dashboard.links_crawled_outlets).';
COMMENT ON COLUMN links.completeness_checks.check_id          IS 'Database id; the newest check of a (run, outlet) is the one that counts.';
COMMENT ON COLUMN links.completeness_checks.run_id            IS 'The main links run judged (a retry pass is judged together with its main run).';
COMMENT ON COLUMN links.completeness_checks.outlet_id         IS 'The newspaper judged.';
COMMENT ON COLUMN links.completeness_checks.checked_at        IS 'When the check was made.';
COMMENT ON COLUMN links.completeness_checks.checked_by_run_id IS 'The run whose end triggered the check (the main run or one of its retry passes); NULL when a tool wrote it (tools/links_check.R, tools/links_accept.R).';
COMMENT ON COLUMN links.completeness_checks.verdict           IS 'complete (no reason found); incomplete (at least one reason); failed (nothing usable: no link at all, or every sitemap failed); unverified (no technical problem, but the volume cannot be compared: no earlier window as reference, an undated newspaper, or a run without the Wayback steps); accepted (Zorbey accepted the newspaper despite the reasons, see note). Only complete and accepted count as collected.';
COMMENT ON COLUMN links.completeness_checks.reasons           IS 'Codes that make it incomplete or failed: no_sitemap_for_window, sitemap_unreachable (a configured top-level sitemap failed: moved, blocked), files_failed (sitemap files inside the tree failed), retry_open (blocked files not yet retried successfully), crawl_failed (a crawl ended as total_error, e.g. stopped run), wayback_failed (Wayback lookups or snapshot downloads failed or never happened), no_links, too_few_links (links per day below the share of the usual volume), low_months (months far below the usual volume and the run''s other months), days_without_links (days without any link for a newspaper that usually lists many a day).';
COMMENT ON COLUMN links.completeness_checks.warnings          IS 'Codes that do not block on their own: sitemap_not_xml (a configured top-level file is not a sitemap, e.g. an RSS feed), no_reference, undated, wayback_skipped, dates_after_window (many links of the window''s sitemap files carry a later date, probably edited after the window: the population rule leaves them out).';
COMMENT ON COLUMN links.completeness_checks.window_from       IS 'Window of the run (copied).';
COMMENT ON COLUMN links.completeness_checks.window_to         IS 'Window of the run (copied).';
COMMENT ON COLUMN links.completeness_checks.sitemaps          IS 'Top-level sitemaps crawled for the newspaper (excluded at input not counted).';
COMMENT ON COLUMN links.completeness_checks.sitemaps_ok       IS 'Of those, crawls fully processed (after the retry passes).';
COMMENT ON COLUMN links.completeness_checks.sitemaps_retry    IS 'Of those, crawls still moved to retry (no successful retry pass).';
COMMENT ON COLUMN links.completeness_checks.sitemaps_failed   IS 'Of those, crawls that ended as total_error.';
COMMENT ON COLUMN links.completeness_checks.roots_failed      IS 'Top-level sitemap files that could not be fetched or read (404, 403, network, XML error), not repaired by a retry pass.';
COMMENT ON COLUMN links.completeness_checks.files_failed      IS 'Sitemap files inside the tree that could not be fetched or read (or were not a sitemap), not repaired by a retry pass.';
COMMENT ON COLUMN links.completeness_checks.wayback_lookups   IS 'Wayback lookups the run had to make for the newspaper: its live sitemap indexes (backfill, L-29) and live urlsets dated outside the window (re-check, L-30). NULL for a run without the Wayback steps.';
COMMENT ON COLUMN links.completeness_checks.wayback_failed    IS 'Of those, lookups without a successful CDX answer, or with a snapshot download that failed for a transport reason (network, 429, 5xx).';
COMMENT ON COLUMN links.completeness_checks.links_window      IS 'Unique links the run (and its retry passes) found for the window: dated inside it or undated (the links.population() rule).';
COMMENT ON COLUMN links.completeness_checks.links_dated       IS 'Of links_window, those dated inside the window.';
COMMENT ON COLUMN links.completeness_checks.links_undated     IS 'Of links_window, those without any date.';
COMMENT ON COLUMN links.completeness_checks.links_after       IS 'Links the run found only with a date after the window end (in sitemap files it kept): not in the window''s population.';
COMMENT ON COLUMN links.completeness_checks.per_day           IS 'links_dated per day of the window.';
COMMENT ON COLUMN links.completeness_checks.expected_per_day  IS 'Usual links per day: median of the daily dated links over the reference days (earlier windows in which the newspaper was complete, accepted, or the thesis). NULL without reference.';
COMMENT ON COLUMN links.completeness_checks.reference_days    IS 'Number of reference days behind expected_per_day.';
COMMENT ON COLUMN links.completeness_checks.reference_from    IS 'First reference day.';
COMMENT ON COLUMN links.completeness_checks.reference_to      IS 'Last reference day.';
COMMENT ON COLUMN links.completeness_checks.share             IS 'per_day / expected_per_day.';
COMMENT ON COLUMN links.completeness_checks.zero_days         IS 'Days of the window without any dated link.';
COMMENT ON COLUMN links.completeness_checks.low_months        IS 'Months (YYYY-MM) far below the usual volume and below the run''s other months.';
COMMENT ON COLUMN links.completeness_checks.details           IS 'Evidence: failed files with their outcome (failed_roots, failed_files), links per month, days without links, the thresholds used.';
COMMENT ON COLUMN links.completeness_checks.settings          IS 'Thresholds the check used (links.completeness in config/settings.yaml).';
COMMENT ON COLUMN links.completeness_checks.note              IS 'Why Zorbey accepted it (required for verdict accepted).';
COMMENT ON COLUMN links.completeness_checks.created_at        IS 'Row creation time.';

CREATE TRIGGER guard_no_delete BEFORE DELETE ON links.completeness_checks FOR EACH ROW EXECUTE FUNCTION ops.guard_no_delete();
CREATE TRIGGER guard_no_truncate BEFORE TRUNCATE ON links.completeness_checks FOR EACH STATEMENT EXECUTE FUNCTION ops.guard_no_truncate();
CREATE TRIGGER guard_content BEFORE UPDATE ON links.completeness_checks FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow');
