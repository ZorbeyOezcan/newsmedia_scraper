-- =============================================================================
-- 92_dashboard_summary.sql: the Overview's stored counts (APP-14)
-- =============================================================================
-- Refresh and read functions for the summary tables of migration 017
-- (dashboard.summary_link_days, summary_article_days, summary_link_windows,
-- summary_refreshes). The Overview tab reads these instead of counting raw
-- rows on every change of its date window (Zorbey 2026-12-12: ~20 s before).
--
--   dashboard.summary_run_kinds()            run kinds whose end changes the counts
--   dashboard.summary_refresh(outlets, run)  recount some or all outlets
--   dashboard.summary_refresh_for_run(run)   recount what a run touched (or nothing)
--   dashboard.summary_link_status_daily(from, to)   = link_status_daily(), stored
--   dashboard.summary_articles_daily(from, to)      = articles_daily(), stored
--   dashboard.summary_queue_for_window(from, to)    = queue_for_window(), stored
--   dashboard.summary_totals                 the Overview's key figures
--   dashboard.summary_uncounted_runs         runs whose data the counts lack
--
-- The read functions return the same columns and numbers as the live
-- functions in 90_dashboard_coverage.sql and 50_dashboard_queues.sql as of the
-- last refresh (tests/testthat/test-summary.R; on a real database
-- tools/summary_refresh.R --check). If the live definitions change (a link's
-- day, links.population(), what counts as excluded), change the refresh here
-- the same way and recount everything: Rscript tools/summary_refresh.R.
-- =============================================================================

DROP VIEW IF EXISTS dashboard.summary_uncounted_runs CASCADE;
DROP VIEW IF EXISTS dashboard.summary_totals CASCADE;
DROP FUNCTION IF EXISTS dashboard.summary_queue_for_window(date, date) CASCADE;
DROP FUNCTION IF EXISTS dashboard.summary_articles_daily(date, date) CASCADE;
DROP FUNCTION IF EXISTS dashboard.summary_link_status_daily(date, date) CASCADE;
DROP FUNCTION IF EXISTS dashboard.summary_refresh_for_run(bigint) CASCADE;
DROP FUNCTION IF EXISTS dashboard.summary_refresh(bigint[], bigint) CASCADE;
DROP FUNCTION IF EXISTS dashboard.summary_run_kinds() CASCADE;

CREATE FUNCTION dashboard.summary_run_kinds() RETURNS text[]
LANGUAGE sql IMMUTABLE AS $$
  SELECT ARRAY['links', 'articles', 'cleaning', 'reparse', 'import', 'paperboy_fallback', 'maintenance']
$$;
COMMENT ON FUNCTION dashboard.summary_run_kinds() IS
  'Run kinds whose end recounts the summary tables: they add links or sightings, change a link''s status, add articles or change exclusion labels. Discovery, parser checks, paywall learning and backups change none of the counts.';

-- Recount the summary tables for some outlets (NULL = all). One refresh at a
-- time: a second one waits for the first, then counts the newer state. Rows
-- are never deleted: counts that are no longer found are set to 0, and rows
-- whose count did not change are not written.
CREATE FUNCTION dashboard.summary_refresh(p_outlet_ids bigint[] DEFAULT NULL, p_run_id bigint DEFAULT NULL)
RETURNS bigint
LANGUAGE plpgsql AS $$
DECLARE
  v_id      bigint;
  v_started timestamptz;
  v_changed bigint := 0;
  v_n       bigint;
BEGIN
  PERFORM pg_advisory_xact_lock(hashtext('dashboard.summary_refresh'));
  v_started := clock_timestamp();
  INSERT INTO dashboard.summary_refreshes (run_id, outlet_ids, started_at, finished_at, rows_changed)
  VALUES (p_run_id, p_outlet_ids, v_started, v_started, 0)
  RETURNING refresh_id INTO v_id;

  -- The links to count, once: outlet, status, day, and whether an exclusion label holds.
  DROP TABLE IF EXISTS pg_temp.summary_scope;
  CREATE TEMP TABLE summary_scope ON COMMIT DROP AS
  SELECT l.link_id, l.outlet_id, l.status,
         dashboard.link_day(l.publication_date, l.lastmod_first) AS day,
         EXISTS (SELECT 1 FROM cleaning.exclusion_labels e
                 WHERE e.link_id = l.link_id AND e.lifted_at IS NULL) AS excluded
  FROM links.links l
  WHERE p_outlet_ids IS NULL OR l.outlet_id = ANY (p_outlet_ids);
  CREATE INDEX ON summary_scope (link_id);
  ANALYZE summary_scope;

  -- 1. Links per outlet, day, status and exclusion (dashboard.link_status_daily()).
  WITH fresh AS (
    SELECT outlet_id, day, status, excluded, count(*) AS links
    FROM summary_scope GROUP BY outlet_id, day, status, excluded
  ),
  up AS (
    INSERT INTO dashboard.summary_link_days AS t (outlet_id, day, status, excluded, links, refresh_id, updated_at)
    SELECT outlet_id, day, status, excluded, links, v_id, v_started FROM fresh
    ON CONFLICT ON CONSTRAINT summary_link_days_key DO UPDATE
      SET links = EXCLUDED.links, refresh_id = EXCLUDED.refresh_id, updated_at = EXCLUDED.updated_at
      WHERE t.links IS DISTINCT FROM EXCLUDED.links
    RETURNING 1
  ),
  gone AS (
    UPDATE dashboard.summary_link_days t SET links = 0, refresh_id = v_id, updated_at = v_started
    WHERE t.links <> 0 AND (p_outlet_ids IS NULL OR t.outlet_id = ANY (p_outlet_ids))
      AND NOT EXISTS (SELECT 1 FROM fresh f
                      WHERE f.outlet_id = t.outlet_id AND f.day IS NOT DISTINCT FROM t.day
                        AND f.status = t.status AND f.excluded = t.excluded)
    RETURNING 1
  )
  SELECT (SELECT count(*) FROM up) + (SELECT count(*) FROM gone) INTO v_n;
  v_changed := v_changed + v_n;

  -- 2. Current articles per outlet and publication day (dashboard.articles_daily()).
  WITH fresh AS (
    SELECT c.outlet_id, a.published_date_berlin AS day, count(*) AS articles,
           count(*) FILTER (WHERE a.paywall) AS paywalled,
           count(*) FILTER (WHERE NOT c.excluded) AS clean,                  -- cleaning.corpus
           count(*) FILTER (WHERE NOT c.excluded AND a.paywall) AS clean_paywalled
    FROM articles.articles a
    JOIN summary_scope c ON c.link_id = a.link_id
    WHERE a.is_current
    GROUP BY c.outlet_id, a.published_date_berlin
  ),
  up AS (
    INSERT INTO dashboard.summary_article_days AS t (outlet_id, day, articles, paywalled, clean, clean_paywalled,
                                                     refresh_id, updated_at)
    SELECT outlet_id, day, articles, paywalled, clean, clean_paywalled, v_id, v_started FROM fresh
    ON CONFLICT ON CONSTRAINT summary_article_days_key DO UPDATE
      SET articles = EXCLUDED.articles, paywalled = EXCLUDED.paywalled, clean = EXCLUDED.clean,
          clean_paywalled = EXCLUDED.clean_paywalled, refresh_id = EXCLUDED.refresh_id, updated_at = EXCLUDED.updated_at
      WHERE (t.articles, t.paywalled, t.clean, t.clean_paywalled)
            IS DISTINCT FROM (EXCLUDED.articles, EXCLUDED.paywalled, EXCLUDED.clean, EXCLUDED.clean_paywalled)
    RETURNING 1
  ),
  gone AS (
    UPDATE dashboard.summary_article_days t
    SET articles = 0, paywalled = 0, clean = 0, clean_paywalled = 0, refresh_id = v_id, updated_at = v_started
    WHERE t.articles <> 0 AND (p_outlet_ids IS NULL OR t.outlet_id = ANY (p_outlet_ids))
      AND NOT EXISTS (SELECT 1 FROM fresh f WHERE f.outlet_id = t.outlet_id AND f.day IS NOT DISTINCT FROM t.day)
    RETURNING 1
  )
  SELECT (SELECT count(*) FROM up) + (SELECT count(*) FROM gone) INTO v_n;
  v_changed := v_changed + v_n;

  -- 3. Date intervals of every link, as links.population() reads them:
  --    a sighting's sitemap date (undated: every day), plus the URL date range of
  --    its sitemap file when the sighting is dated after that range (LINKS-11).
  --    Merged per link into islands (+1) with the gaps between them (-1); see the
  --    comment on dashboard.summary_link_windows.
  WITH iv AS (
    SELECT s.link_id, coalesce(s.sitemap_date, '-infinity'::date) AS lo, coalesce(s.sitemap_date, 'infinity'::date) AS hi
    FROM summary_scope c JOIN links.link_sightings s ON s.link_id = c.link_id
    UNION
    SELECT s.link_id, n.url_date_from, n.url_date_to
    FROM summary_scope c
    JOIN links.link_sightings s ON s.link_id = c.link_id
    JOIN links.sitemap_nodes n  ON n.node_id = s.node_id
    WHERE n.url_date_from IS NOT NULL AND s.sitemap_date > n.url_date_to
  ),
  ordered AS (
    SELECT link_id, lo, hi,
           max(hi) OVER (PARTITION BY link_id ORDER BY lo, hi ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING) AS prev_hi
    FROM iv
  ),
  flagged AS (
    SELECT link_id, lo, hi,
           count(*) FILTER (WHERE prev_hi IS NULL OR lo > prev_hi + 1)
             OVER (PARTITION BY link_id ORDER BY lo, hi ROWS UNBOUNDED PRECEDING) AS island
    FROM ordered
  ),
  islands AS (
    SELECT link_id, island, min(lo) AS lo, max(hi) AS hi FROM flagged GROUP BY link_id, island
  ),
  signed AS (
    SELECT link_id, lo, hi, 1 AS n FROM islands
    UNION ALL
    SELECT link_id, next_lo, hi, -1
    FROM (SELECT link_id, hi, lead(lo) OVER (PARTITION BY link_id ORDER BY island) AS next_lo FROM islands) g
    WHERE next_lo IS NOT NULL
  ),
  fresh AS (
    SELECT c.outlet_id, c.status, c.excluded, x.lo, x.hi, sum(x.n) AS links
    FROM signed x JOIN summary_scope c ON c.link_id = x.link_id
    GROUP BY c.outlet_id, c.status, c.excluded, x.lo, x.hi
    HAVING sum(x.n) <> 0
  ),
  up AS (
    INSERT INTO dashboard.summary_link_windows AS t (outlet_id, status, excluded, lo, hi, links, refresh_id, updated_at)
    SELECT outlet_id, status, excluded, lo, hi, links, v_id, v_started FROM fresh
    ON CONFLICT ON CONSTRAINT summary_link_windows_key DO UPDATE
      SET links = EXCLUDED.links, refresh_id = EXCLUDED.refresh_id, updated_at = EXCLUDED.updated_at
      WHERE t.links IS DISTINCT FROM EXCLUDED.links
    RETURNING 1
  ),
  gone AS (
    UPDATE dashboard.summary_link_windows t SET links = 0, refresh_id = v_id, updated_at = v_started
    WHERE t.links <> 0 AND (p_outlet_ids IS NULL OR t.outlet_id = ANY (p_outlet_ids))
      AND NOT EXISTS (SELECT 1 FROM fresh f
                      WHERE f.outlet_id = t.outlet_id AND f.status = t.status AND f.excluded = t.excluded
                        AND f.lo = t.lo AND f.hi = t.hi)
    RETURNING 1
  )
  SELECT (SELECT count(*) FROM up) + (SELECT count(*) FROM gone) INTO v_n;
  v_changed := v_changed + v_n;

  DROP TABLE IF EXISTS pg_temp.summary_scope;
  UPDATE dashboard.summary_refreshes SET finished_at = clock_timestamp(), rows_changed = v_changed
  WHERE refresh_id = v_id;
  RETURN v_id;
END;
$$;
COMMENT ON FUNCTION dashboard.summary_refresh(bigint[], bigint) IS
  'Recounts the summary tables (dashboard.summary_link_days, summary_article_days, summary_link_windows) for the given outlets (NULL = all) and records the refresh in dashboard.summary_refreshes (run_id = the run that asked for it, NULL by hand). Returns the refresh_id. Needs the writer or owner login. About 25 s for all outlets on the full database (3.3 million links, 2026-12-12).';

CREATE FUNCTION dashboard.summary_refresh_for_run(p_run_id bigint)
RETURNS bigint
LANGUAGE plpgsql AS $$
DECLARE
  v_kind    text;
  v_outlets text[];
  v_ids     bigint[];
BEGIN
  SELECT kind, outlets INTO v_kind, v_outlets FROM ops.runs WHERE run_id = p_run_id;
  IF NOT FOUND THEN
    RAISE EXCEPTION 'Run % does not exist.', p_run_id;
  END IF;
  IF NOT (v_kind = ANY (dashboard.summary_run_kinds())) THEN
    RETURN NULL;
  END IF;
  IF v_outlets IS NOT NULL AND cardinality(v_outlets) > 0 THEN
    SELECT array_agg(o.outlet_id ORDER BY o.outlet_id) INTO v_ids
    FROM config.outlets o WHERE o.domain = ANY (v_outlets);
    IF coalesce(cardinality(v_ids), 0) < cardinality(v_outlets) THEN
      v_ids := NULL;                                  -- a domain we cannot match: recount everything
    END IF;
  END IF;
  RETURN dashboard.summary_refresh(v_ids, p_run_id);
END;
$$;
COMMENT ON FUNCTION dashboard.summary_refresh_for_run(bigint) IS
  'Recounts the summary tables after a run: only for kinds in dashboard.summary_run_kinds() (else returns NULL and does nothing), only for the run''s outlets (ops.runs.outlets; NULL = all). Called by run_finish() and run_recover() (core/summary.R). Returns the refresh_id.';

CREATE FUNCTION dashboard.summary_link_status_daily(date_from date, date_to date)
RETURNS TABLE (
  outlet_id     bigint,
  domain        text,
  day           date,
  links         bigint,
  done          bigint,
  parse_failure bigint,
  error         bigint,
  retry         bigint,
  pending       bigint,
  excluded      bigint
)
LANGUAGE sql STABLE AS $$
  SELECT o.outlet_id, o.domain, s.day,
         sum(s.links)::bigint,
         coalesce(sum(s.links) FILTER (WHERE NOT s.excluded AND s.status = 'done'), 0)::bigint,
         coalesce(sum(s.links) FILTER (WHERE NOT s.excluded AND s.status = 'parse_failure'), 0)::bigint,
         coalesce(sum(s.links) FILTER (WHERE NOT s.excluded AND s.status = 'error'), 0)::bigint,
         coalesce(sum(s.links) FILTER (WHERE NOT s.excluded AND s.status = 'retry'), 0)::bigint,
         coalesce(sum(s.links) FILTER (WHERE NOT s.excluded AND s.status = 'pending'), 0)::bigint,
         coalesce(sum(s.links) FILTER (WHERE s.excluded), 0)::bigint
  FROM dashboard.summary_link_days s
  JOIN config.outlets o ON o.outlet_id = s.outlet_id
  WHERE s.day BETWEEN date_from AND date_to AND s.links > 0
  GROUP BY o.outlet_id, o.domain, s.day
$$;
COMMENT ON FUNCTION dashboard.summary_link_status_daily(date, date) IS
  'dashboard.link_status_daily() from the summary table (as of the last refresh, dashboard.summary_refreshes): links per outlet and day by status, excluded links apart. Feeds the Overview heatmap (APP-14).';

CREATE FUNCTION dashboard.summary_articles_daily(date_from date, date_to date)
RETURNS TABLE (outlet_id bigint, domain text, day date, articles bigint, paywalled bigint,
               clean bigint, clean_paywalled bigint)
LANGUAGE sql STABLE AS $$
  SELECT o.outlet_id, o.domain, s.day, s.articles, s.paywalled, s.clean, s.clean_paywalled
  FROM dashboard.summary_article_days s
  JOIN config.outlets o ON o.outlet_id = s.outlet_id
  WHERE s.day BETWEEN date_from AND date_to AND s.articles > 0
$$;
COMMENT ON FUNCTION dashboard.summary_articles_daily(date, date) IS
  'dashboard.articles_daily() from the summary table (as of the last refresh): current articles per outlet and publication day, with the paywalled teasers; plus clean and clean_paywalled = the same for cleaning.corpus (link not excluded). Feeds the Overview heatmap (APP-14).';

CREATE FUNCTION dashboard.summary_queue_for_window(date_from date DEFAULT NULL, date_to date DEFAULT NULL)
RETURNS TABLE (
  outlet_id      bigint,
  domain         text,
  outlet_status  text,
  links          bigint,
  excluded       bigint,
  done           bigint,
  error          bigint,
  parse_failure  bigint,
  retry          bigint,
  pending        bigint,
  remaining      bigint,
  progress_rate  numeric
)
LANGUAGE sql STABLE AS $$
  WITH c AS (
    SELECT w.outlet_id, w.status, w.excluded, sum(w.links) AS n
    FROM dashboard.summary_link_windows w
    WHERE w.links <> 0
      AND w.lo <= coalesce(date_to, 'infinity'::date)
      AND w.hi >= coalesce(date_from, '-infinity'::date)
    GROUP BY w.outlet_id, w.status, w.excluded
  )
  SELECT o.outlet_id, o.domain, o.status,
         sum(c.n)::bigint,
         coalesce(sum(c.n) FILTER (WHERE c.excluded), 0)::bigint,
         coalesce(sum(c.n) FILTER (WHERE NOT c.excluded AND c.status = 'done'), 0)::bigint,
         coalesce(sum(c.n) FILTER (WHERE NOT c.excluded AND c.status = 'error'), 0)::bigint,
         coalesce(sum(c.n) FILTER (WHERE NOT c.excluded AND c.status = 'parse_failure'), 0)::bigint,
         coalesce(sum(c.n) FILTER (WHERE NOT c.excluded AND c.status = 'retry'), 0)::bigint,
         coalesce(sum(c.n) FILTER (WHERE NOT c.excluded AND c.status = 'pending'), 0)::bigint,
         coalesce(sum(c.n) FILTER (WHERE NOT c.excluded AND c.status IN ('retry', 'pending')), 0)::bigint,
         round(coalesce(sum(c.n) FILTER (WHERE NOT c.excluded AND c.status IN ('done', 'error')), 0)::numeric
               / nullif(coalesce(sum(c.n) FILTER (WHERE NOT c.excluded), 0), 0), 4)
  FROM config.outlets o
  JOIN c ON c.outlet_id = o.outlet_id
  GROUP BY o.outlet_id, o.domain, o.status
  HAVING sum(c.n) > 0
$$;
COMMENT ON FUNCTION dashboard.summary_queue_for_window(date, date) IS
  'dashboard.queue_for_window() from the summary table (as of the last refresh): progress per outlet for the links of a window (links.population()), or for every link with a sighting when called without dates. Same columns. Feeds the Overview''s progress table and the Analytics missing view (APP-14).';

CREATE VIEW dashboard.summary_totals AS
SELECT (SELECT coalesce(sum(links), 0) FROM dashboard.summary_link_days)::bigint AS links,
       (SELECT coalesce(sum(links), 0) FROM dashboard.summary_link_days WHERE status = 'done')::bigint AS links_done,
       (SELECT coalesce(sum(links), 0) FROM dashboard.summary_link_days WHERE status IN ('pending', 'retry'))::bigint AS links_open,
       (SELECT coalesce(sum(articles), 0) FROM dashboard.summary_article_days)::bigint AS articles,
       (SELECT coalesce(sum(paywalled), 0) FROM dashboard.summary_article_days)::bigint AS teasers,
       (SELECT coalesce(sum(clean), 0) FROM dashboard.summary_article_days)::bigint AS articles_clean,
       (SELECT max(finished_at) FROM dashboard.summary_refreshes) AS refreshed_at;
COMMENT ON VIEW dashboard.summary_totals IS
  'Key figures of the Overview from the summary tables (as of refreshed_at): all links, links done, links waiting (pending or retry), current articles, the paywalled teasers among them, and the articles of the clean corpus (cleaning.corpus).';

CREATE VIEW dashboard.summary_uncounted_runs AS
SELECT r.run_id, r.kind, r.status, r.started_at, r.finished_at,
       CASE WHEN r.finished_at IS NULL THEN 'running' ELSE 'ended_after_refresh' END AS reason
FROM ops.runs r
WHERE r.kind = ANY (dashboard.summary_run_kinds())
  AND (r.finished_at IS NULL
       OR NOT EXISTS (
         SELECT 1 FROM dashboard.summary_refreshes f
         WHERE f.started_at >= r.finished_at
           AND (f.outlet_ids IS NULL
                OR (r.outlets IS NOT NULL AND cardinality(r.outlets) > 0
                    AND NOT EXISTS (SELECT 1 FROM unnest(r.outlets) d(domain)
                                    LEFT JOIN config.outlets o ON o.domain = d.domain
                                    WHERE o.outlet_id IS NULL OR NOT (o.outlet_id = ANY (f.outlet_ids)))))));
COMMENT ON VIEW dashboard.summary_uncounted_runs IS
  'Runs whose links or articles the summary tables may not include yet: runs still going (reason running: counted when they end) and finished runs with no refresh of all their outlets after they ended (reason ended_after_refresh: the refresh at their end failed; recount with tools/summary_refresh.R). Empty = the Overview''s counts are complete.';
