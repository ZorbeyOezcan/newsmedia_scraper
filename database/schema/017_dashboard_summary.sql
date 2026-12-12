-- =============================================================================
-- 017_dashboard_summary.sql: stored counts for the Overview tab (TODO APP-14)
-- =============================================================================
-- 2026-12-12, Zorbey: changing the Overview's date window took about 20 s,
-- because every change counted the raw rows again (measured on main:
-- dashboard.queue_for_window() 20 s for a year, link_status_daily() 3.6 s,
-- articles_daily() 1 s, the key figures 1 s). The counts are now kept in
-- three summary tables, refreshed when a run ends (core/summary.R, called by
-- run_finish() and run_recover() in core/runs.R; by hand:
-- tools/summary_refresh.R). The dashboard reads them through the functions in
-- database/views/92_dashboard_summary.sql, which return the same columns and
-- numbers as the live functions (checked by tools/summary_refresh.R --check).
--
--   summary_link_days     links per outlet, day (dashboard.link_day), status
--                           and exclusion: the coverage heatmap, key figures
--   summary_article_days  current articles per outlet and publication day
--   summary_link_windows   the links of any date window (links.population)
--                           per outlet, status and exclusion, from a link's
--                           date intervals (see the table comment)
--   summary_refreshes       one row per refresh: when, which outlets, which run
--
-- Rows are never deleted (delete guard, as everywhere): a refresh writes the
-- new counts of the outlets it covers and sets the counts it no longer finds
-- to 0. The writer login may insert and update these tables (jobs refresh them
-- at the end of a run); it still cannot delete.
-- =============================================================================

COMMENT ON SCHEMA dashboard IS 'What the dashboard and the alerts read: views and read functions (queues, runs, integrity checks, codebook, sizes), and since APP-14 (2026-12-12) the summary tables summary_* that runs refresh when they end.';

CREATE TABLE dashboard.summary_refreshes (
  refresh_id   bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  run_id       bigint REFERENCES ops.runs (run_id),
  outlet_ids   bigint[],
  started_at   timestamptz NOT NULL,
  finished_at  timestamptz NOT NULL,
  rows_changed bigint NOT NULL,
  refreshed_by text NOT NULL DEFAULT current_user,
  created_at   timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT summary_refreshes_order CHECK (finished_at >= started_at),
  CONSTRAINT summary_refreshes_rows_nonneg CHECK (rows_changed >= 0)
);
COMMENT ON TABLE dashboard.summary_refreshes IS
  'One row per refresh of the summary tables (dashboard.summary_refresh()): which outlets it recounted, after which run, and when. The counts of an outlet are as of the newest refresh that covered it. dashboard.summary_uncounted_runs lists runs that ended after it.';
COMMENT ON COLUMN dashboard.summary_refreshes.refresh_id   IS 'Database id of the refresh.';
COMMENT ON COLUMN dashboard.summary_refreshes.run_id       IS 'The run whose end started the refresh (run_finish(), or run_recover() for a crashed run); NULL when started by hand (tools/summary_refresh.R).';
COMMENT ON COLUMN dashboard.summary_refreshes.outlet_ids   IS 'Outlets whose counts were recounted (config.outlets.outlet_id); NULL = all outlets.';
COMMENT ON COLUMN dashboard.summary_refreshes.started_at   IS 'When the recount started: it counts the database as it was at this moment.';
COMMENT ON COLUMN dashboard.summary_refreshes.finished_at  IS 'When the recount finished.';
COMMENT ON COLUMN dashboard.summary_refreshes.rows_changed IS 'Summary rows written or set to 0 (rows whose count did not change are not touched).';
COMMENT ON COLUMN dashboard.summary_refreshes.refreshed_by IS 'Database login that ran the refresh (newsmedia_writer for jobs, newsmedia_owner for tools).';
COMMENT ON COLUMN dashboard.summary_refreshes.created_at   IS 'When the row was written.';

CREATE TABLE dashboard.summary_link_days (
  outlet_id  bigint NOT NULL REFERENCES config.outlets (outlet_id),
  day        date,
  status     text NOT NULL,
  excluded   boolean NOT NULL,
  links      bigint NOT NULL,
  refresh_id bigint NOT NULL REFERENCES dashboard.summary_refreshes (refresh_id),
  updated_at timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT summary_link_days_key UNIQUE NULLS NOT DISTINCT (outlet_id, day, status, excluded),
  CONSTRAINT summary_link_days_links_nonneg CHECK (links >= 0)
);
COMMENT ON TABLE dashboard.summary_link_days IS
  'Links per outlet, day, status and exclusion, counted from links.links by dashboard.summary_refresh(). The day is dashboard.link_day() (publication date, else the first lastmod); NULL = undated. Read through dashboard.summary_link_status_daily() and dashboard.summary_totals. Rows are never deleted: a count that disappears is set to 0.';
COMMENT ON COLUMN dashboard.summary_link_days.outlet_id  IS 'Outlet of the links (config.outlets).';
COMMENT ON COLUMN dashboard.summary_link_days.day        IS 'dashboard.link_day(publication_date, lastmod_first); NULL for links without any date.';
COMMENT ON COLUMN dashboard.summary_link_days.status     IS 'links.links.status of the counted links (pending, retry, done, error, parse_failure).';
COMMENT ON COLUMN dashboard.summary_link_days.excluded   IS 'TRUE for links with an active exclusion label (cleaning.exclusion_labels, lifted_at NULL).';
COMMENT ON COLUMN dashboard.summary_link_days.links      IS 'Number of links; 0 when none are left (rows are kept).';
COMMENT ON COLUMN dashboard.summary_link_days.refresh_id IS 'The refresh that last changed this count.';
COMMENT ON COLUMN dashboard.summary_link_days.updated_at IS 'When this count last changed.';

CREATE TABLE dashboard.summary_article_days (
  outlet_id  bigint NOT NULL REFERENCES config.outlets (outlet_id),
  day        date,
  articles        bigint NOT NULL,
  paywalled       bigint NOT NULL,
  clean           bigint NOT NULL,
  clean_paywalled bigint NOT NULL,
  refresh_id      bigint NOT NULL REFERENCES dashboard.summary_refreshes (refresh_id),
  updated_at      timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT summary_article_days_key UNIQUE NULLS NOT DISTINCT (outlet_id, day),
  CONSTRAINT summary_article_days_counts_valid CHECK (
    articles >= 0 AND paywalled >= 0 AND paywalled <= articles
    AND clean >= 0 AND clean <= articles AND clean_paywalled >= 0 AND clean_paywalled <= clean
    AND clean_paywalled <= paywalled)
);
COMMENT ON TABLE dashboard.summary_article_days IS
  'Current articles (articles.articles, is_current) per outlet and publication day (published_date_berlin), with the paywalled teasers among them, and the same for the clean corpus (cleaning.corpus: link without an active exclusion label), counted by dashboard.summary_refresh(). Read through dashboard.summary_articles_daily() and dashboard.summary_totals. Rows are never deleted: a count that disappears is set to 0.';
COMMENT ON COLUMN dashboard.summary_article_days.outlet_id       IS 'Outlet of the articles (through links.links).';
COMMENT ON COLUMN dashboard.summary_article_days.day             IS 'articles.articles.published_date_berlin; NULL for articles without a publication date.';
COMMENT ON COLUMN dashboard.summary_article_days.articles        IS 'Number of current articles; 0 when none are left (rows are kept).';
COMMENT ON COLUMN dashboard.summary_article_days.paywalled       IS 'Of them, articles with paywall = TRUE (teasers).';
COMMENT ON COLUMN dashboard.summary_article_days.clean           IS 'Of them, articles in cleaning.corpus: their link has no active exclusion label (duplicate-text labels are not applied, as in cleaning.corpus).';
COMMENT ON COLUMN dashboard.summary_article_days.clean_paywalled IS 'Of the clean articles, those with paywall = TRUE.';
COMMENT ON COLUMN dashboard.summary_article_days.refresh_id IS 'The refresh that last changed this count.';
COMMENT ON COLUMN dashboard.summary_article_days.updated_at IS 'When this count last changed.';

CREATE TABLE dashboard.summary_link_windows (
  outlet_id  bigint NOT NULL REFERENCES config.outlets (outlet_id),
  status     text NOT NULL,
  excluded   boolean NOT NULL,
  lo         date NOT NULL,
  hi         date NOT NULL,
  links      bigint NOT NULL,
  refresh_id bigint NOT NULL REFERENCES dashboard.summary_refreshes (refresh_id),
  updated_at timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT summary_link_windows_key UNIQUE (outlet_id, status, excluded, lo, hi)
);
COMMENT ON TABLE dashboard.summary_link_windows IS
  'The links of any date window per outlet, status and exclusion, without reading the sightings again. A link belongs to the window [from, to] of links.population() exactly when the window touches one of its date intervals: each sighting gives its sitemap date (undated: -infinity to infinity), plus the URL date range of its sitemap file when the sighting is dated after that range (LINKS-11). A link''s intervals are merged into separate islands. Each island is stored with +1 (lo, hi = its first and last day) and each gap between two neighbouring islands with -1 (lo = first day of the later island, hi = last day of the earlier one). Then for any window, sum(links) over the rows with lo <= to AND hi >= from counts each link of the window once (the islands it touches form a run; the gaps inside that run cancel all but one). Read through dashboard.summary_queue_for_window(). Rows are never deleted: a count that disappears is set to 0.';
COMMENT ON COLUMN dashboard.summary_link_windows.outlet_id  IS 'Outlet of the links (config.outlets).';
COMMENT ON COLUMN dashboard.summary_link_windows.status     IS 'links.links.status of the counted links.';
COMMENT ON COLUMN dashboard.summary_link_windows.excluded   IS 'TRUE for links with an active exclusion label (cleaning.exclusion_labels, lifted_at NULL).';
COMMENT ON COLUMN dashboard.summary_link_windows.lo         IS 'Island: its first day (-infinity for undated links). Gap: the first day of the later island.';
COMMENT ON COLUMN dashboard.summary_link_windows.hi         IS 'Island: its last day (infinity for undated links). Gap: the last day of the earlier island (so lo > hi).';
COMMENT ON COLUMN dashboard.summary_link_windows.links      IS 'Signed count: + the links with this island, - the links with this gap; 0 when none are left (rows are kept).';
COMMENT ON COLUMN dashboard.summary_link_windows.refresh_id IS 'The refresh that last changed this count.';
COMMENT ON COLUMN dashboard.summary_link_windows.updated_at IS 'When this count last changed.';

CREATE INDEX summary_link_days_day_idx ON dashboard.summary_link_days (day);
CREATE INDEX summary_article_days_day_idx ON dashboard.summary_article_days (day);
CREATE INDEX summary_refreshes_run_idx ON dashboard.summary_refreshes (run_id);

-- Nothing is deleted or emptied (007_guards.sql).
DO $$
DECLARE
  t text;
BEGIN
  FOREACH t IN ARRAY ARRAY['summary_refreshes', 'summary_link_days', 'summary_article_days', 'summary_link_windows']
  LOOP
    EXECUTE format('CREATE TRIGGER guard_no_delete BEFORE DELETE ON dashboard.%I FOR EACH ROW EXECUTE FUNCTION ops.guard_no_delete()', t);
    EXECUTE format('CREATE TRIGGER guard_no_truncate BEFORE TRUNCATE ON dashboard.%I FOR EACH STATEMENT EXECUTE FUNCTION ops.guard_no_truncate()', t);
  END LOOP;
END;
$$;

-- Jobs refresh the counts when a run ends; the dashboard schema is otherwise read-only for them.
GRANT INSERT, UPDATE ON dashboard.summary_refreshes, dashboard.summary_link_days,
                        dashboard.summary_article_days, dashboard.summary_link_windows TO newsmedia_writer;
