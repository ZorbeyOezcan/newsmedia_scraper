-- =============================================================================
-- 15_links_completeness.sql: is a newspaper's link set of a run complete? (LINKS-8)
-- =============================================================================
-- links.completeness(run_id, thresholds...): the judgement per newspaper of a
-- main links run, together with its retry passes and its Wayback passes
-- (LINKS-18: --wayback-of <run> does the Wayback lookups a finished run left
-- out; links.wayback_lookups(run_id) says which are done). It is written to
-- links.completeness_checks when the run, a retry pass or a Wayback pass ends
-- (pipeline/1_links/completeness.R); thresholds come from links.completeness
-- in config/settings.yaml. The old code's safeguards were the per-domain
-- overview (links, errors before and after retry) and the daily heatmap with
-- zero-link days in red (03_urlset_scraper_post_processing.Rmd Steps 7-8,
-- L-35), read by a human. Here the same evidence is judged:
--   technical   a configured top-level sitemap that could not be read
--               (moved: 404; blocked: 403), sitemap files inside the tree that
--               failed, crawls still moved to retry or ended as total_error,
--               Wayback lookups that failed or never ran (L-29, L-30);
--   volume      the newspaper's usual volume (median of its daily links over
--               up to 60 reference days of earlier windows in which it was
--               complete, accepted or the thesis) against the whole window,
--               every week and every month (Zorbey 2026-12-11: per week and
--               per month, half the usual volume each), and days without any
--               link for a newspaper that usually lists many a day (the red
--               heatmap tiles).
-- Volume counts follow the population rule (links.population()): a link
-- counts for the window if a sitemap of the run dated it inside the window or
-- not at all, or (Zorbey 2026-12-11, LINKS-11) if a sitemap file dated inside
-- the window lists it with a later date (edited later). Weeks and months place
-- a link on its date; a link whose date lies after its sitemap file's own
-- date range (edited later) is spread evenly over the days of that file in
-- the window instead, so a month or week does not look empty because its
-- articles were edited later.
-- Holiday weeks (Zorbey 2026-12-11, LINKS-12): a week (Monday to Sunday)
-- that contains one of p_holidays (links.completeness.holiday_weeks: 24-26
-- Dec, 31 Dec, 1 Jan, Good Friday, Easter Monday, computed in
-- pipeline/1_links/completeness.R) is not judged for its volume or for days
-- without links; a low holiday week or such a day is a warning (holiday_weeks).
-- dashboard.links_completeness: the newest check per (run, outlet) with a
-- readable explanation; dashboard.links_crawled_outlets (90) and the alerts
-- (95) read it.
-- =============================================================================

DROP VIEW IF EXISTS dashboard.links_completeness CASCADE;
DROP FUNCTION IF EXISTS links.completeness_explain(links.completeness_checks) CASCADE;
DROP FUNCTION IF EXISTS links.wayback_lookups(bigint) CASCADE;
DROP FUNCTION IF EXISTS links.wayback_lookups(bigint, boolean) CASCADE;

-- The Wayback lookups of a main links run (L-29 backfill: every sitemapindex;
-- L-30 re-check: every urlset whose lastmods all lie outside the window), one
-- row per file, and whether one of the runs did it: the run itself or one of
-- its retry or Wayback passes (LINKS-18). A run did a lookup when its CDX call
-- got a valid answer and none of the archived versions it fetched failed (no
-- answer, 429 or 5xx); a version fetched again after a 429 was waited out
-- counts by its last answer. The Wayback pass reads the open ones
-- (pipeline/1_links/wayback_pass.R), the completeness check counts them.
-- p_all_files (recovery, LINKS-19): every urlset of the run, also those inside
-- the window; only a Wayback pass with --all-files asks for them.
CREATE FUNCTION links.wayback_lookups(p_run_id bigint, p_all_files boolean DEFAULT false)
RETURNS TABLE (outlet_id bigint, sitemap_id bigint, url text, done boolean)
LANGUAGE sql STABLE AS $$
WITH runs_in AS (
  SELECT p_run_id AS run_id
  UNION
  SELECT r.run_id FROM ops.runs r
  WHERE r.parent_run_id = p_run_id AND r.kind = 'links' AND r.parameters->>'pass' IN ('retry', 'wayback')
),
nodes AS (
  SELECT s.outlet_id, c.sitemap_id, n.url
  FROM links.sitemap_nodes n
  JOIN links.sitemap_crawls c ON c.crawl_id = n.crawl_id
  JOIN config.sitemaps s      ON s.sitemap_id = c.sitemap_id
  WHERE c.run_id = p_run_id AND c.status <> 'excluded_at_input' AND n.source = 'live'
    AND (n.root_tag = 'sitemapindex' OR (n.root_tag = 'urlset' AND (n.range_check = 'out_of_range' OR p_all_files)))
),
q AS (
  SELECT c.sitemap_id, n.url AS node_url, r.run_id, r.url,
         r.url LIKE '%/cdx/search/cdx?%' AS is_cdx,
         r.outcome = 'valid' AS valid,
         (r.status_code IS NULL OR r.status_code = 429 OR r.status_code >= 500) AS bad
  FROM ops.requests r
  JOIN links.sitemap_nodes n  ON n.node_id = r.node_id
  JOIN links.sitemap_crawls c ON c.crawl_id = n.crawl_id
  WHERE r.run_id IN (SELECT run_id FROM runs_in)
    AND (r.url LIKE '%/cdx/search/cdx?%' OR r.url ~ '/web/[0-9]{14}id_/')
),
snap AS (
  SELECT x.sitemap_id, x.node_url, x.run_id, x.url, bool_and(x.bad) AS failed
  FROM q x WHERE NOT x.is_cdx
  GROUP BY x.sitemap_id, x.node_url, x.run_id, x.url
),
done AS (
  SELECT x.sitemap_id, x.node_url
  FROM q x
  WHERE x.is_cdx
  GROUP BY x.sitemap_id, x.node_url, x.run_id
  HAVING bool_or(x.valid)
     AND NOT EXISTS (SELECT 1 FROM snap s WHERE s.sitemap_id = x.sitemap_id AND s.node_url = x.node_url
                                              AND s.run_id = x.run_id AND s.failed)
)
SELECT n.outlet_id, n.sitemap_id, n.url,
       EXISTS (SELECT 1 FROM done d WHERE d.sitemap_id = n.sitemap_id AND d.node_url = n.url) AS done
FROM nodes n
$$;
COMMENT ON FUNCTION links.wayback_lookups(bigint, boolean) IS
  'The Wayback lookups (L-29, L-30) a main links run had to do, one row per sitemap file, and whether the run or one of its retry or Wayback passes did it (LINKS-18); with p_all_files also every urlset inside the window (recovery, LINKS-19).';
DROP FUNCTION IF EXISTS links.completeness(bigint, numeric, numeric, numeric, numeric, integer, integer, numeric) CASCADE;
DROP FUNCTION IF EXISTS links.completeness(bigint, numeric, numeric, numeric, numeric, integer, integer, numeric, date[]) CASCADE;

CREATE FUNCTION links.completeness(
  p_run_id                bigint,
  p_min_share             numeric DEFAULT 0.5,
  p_week_min_share        numeric DEFAULT 0.5,
  p_month_min_share       numeric DEFAULT 0.5,
  p_zero_day_min_expected numeric DEFAULT 20,
  p_reference_days        integer DEFAULT 60,
  p_min_reference_days    integer DEFAULT 14,
  p_dates_after_share     numeric DEFAULT 0.25,
  p_holidays              date[]  DEFAULT '{}'
) RETURNS TABLE (
  outlet_id        bigint,
  verdict          text,
  reasons          text[],
  warnings         text[],
  window_from      date,
  window_to        date,
  sitemaps         integer,
  sitemaps_ok      integer,
  sitemaps_retry   integer,
  sitemaps_failed  integer,
  roots_failed     integer,
  files_failed     integer,
  wayback_lookups  integer,
  wayback_failed   integer,
  links_window     integer,
  links_dated      integer,
  links_undated    integer,
  links_after      integer,
  links_edited     integer,
  per_day          numeric,
  expected_per_day numeric,
  reference_days   integer,
  reference_from   date,
  reference_to     date,
  share            numeric,
  zero_days        integer,
  low_weeks        text[],
  low_months       text[],
  details          jsonb
)
LANGUAGE sql STABLE AS $$
WITH run AS (
  SELECT r.run_id, r.window_from AS wf, r.window_to AS wt, (r.window_to - r.window_from + 1) AS ndays,
         coalesce((r.parameters->>'wayback')::boolean, false)
           OR EXISTS (SELECT 1 FROM ops.runs w WHERE w.parent_run_id = r.run_id AND w.kind = 'links'
                                                AND w.parameters->>'pass' = 'wayback') AS wayback
  FROM ops.runs r
  WHERE r.run_id = p_run_id AND r.kind = 'links' AND r.window_from IS NOT NULL
    AND coalesce(r.parameters->>'pass', 'main') NOT IN ('retry', 'wayback')
),
runs_in AS (                     -- the run, its retry passes and its Wayback passes (LINKS-18)
  SELECT run_id FROM run
  UNION
  SELECT r.run_id FROM ops.runs r
  WHERE r.parent_run_id = p_run_id AND r.kind = 'links' AND r.parameters->>'pass' IN ('retry', 'wayback')
),
crawls AS (
  SELECT c.crawl_id, c.sitemap_id, s.outlet_id, c.status, c.pass, c.run_id = p_run_id AS is_main
  FROM links.sitemap_crawls c JOIN config.sitemaps s ON s.sitemap_id = c.sitemap_id
  WHERE c.run_id IN (SELECT run_id FROM runs_in)
),
outs AS (SELECT DISTINCT k.outlet_id FROM crawls k WHERE k.is_main),
retry_last AS (                  -- the latest retry crawl of a sitemap decides about its retry status
  SELECT DISTINCT ON (k.sitemap_id) k.sitemap_id, k.status
  FROM crawls k WHERE NOT k.is_main AND k.pass = 'retry' ORDER BY k.sitemap_id, k.crawl_id DESC
),
crawl_final AS (
  SELECT m.outlet_id, m.sitemap_id,
         CASE WHEN m.status = 'partially_processed_and_moved_to_retry' AND rl.status IS NOT NULL THEN rl.status
              ELSE m.status END AS status
  FROM crawls m LEFT JOIN retry_last rl ON rl.sitemap_id = m.sitemap_id
  WHERE m.is_main AND m.status <> 'excluded_at_input'
),
cr AS (
  SELECT o.outlet_id,
         count(cf.sitemap_id) AS sitemaps,
         count(cf.sitemap_id) FILTER (WHERE cf.status = 'fully_processed') AS sitemaps_ok,
         count(cf.sitemap_id) FILTER (WHERE cf.status = 'partially_processed_and_moved_to_retry') AS sitemaps_retry,
         count(cf.sitemap_id) FILTER (WHERE cf.status IN ('total_error', 'in_progress')) AS sitemaps_failed
  FROM outs o LEFT JOIN crawl_final cf ON cf.outlet_id = o.outlet_id
  GROUP BY o.outlet_id
),
file_state AS (                  -- every sitemap file once; repaired if any crawl of the run read it
  SELECT k.outlet_id, k.sitemap_id, n.url,
         bool_or(k.is_main AND n.parent_node_id IS NULL AND n.source = 'live') AS is_root,
         bool_or(n.root_tag IN ('urlset', 'sitemapindex')) AS ok,
         bool_or(n.processing_status IN ('response_error', 'xml_error', 'unsupported_root_tag')) AS failed,
         bool_or(n.processing_status = 'unsupported_root_tag') AS not_xml,
         max(n.last_request_id) AS last_request_id
  FROM links.sitemap_nodes n JOIN crawls k ON k.crawl_id = n.crawl_id
  WHERE k.status <> 'excluded_at_input'
  GROUP BY k.outlet_id, k.sitemap_id, n.url
),
bad AS (
  SELECT f.outlet_id, f.url, f.is_root, f.not_xml,
         coalesce(q.outcome, 'not_fetched') AS outcome
  FROM file_state f LEFT JOIN ops.requests q ON q.request_id = f.last_request_id
  WHERE f.failed AND NOT f.ok
),
fs AS (
  SELECT o.outlet_id,
         count(b.url) FILTER (WHERE b.is_root AND NOT b.not_xml) AS roots_failed,
         count(b.url) FILTER (WHERE b.is_root AND b.not_xml)     AS roots_not_xml,
         count(b.url) FILTER (WHERE NOT b.is_root)                AS files_failed,
         to_jsonb((array_agg(jsonb_build_object('url', b.url, 'outcome', b.outcome) ORDER BY b.url)
                   FILTER (WHERE b.is_root))[1:10]) AS failed_roots,
         to_jsonb((array_agg(jsonb_build_object('url', b.url, 'outcome', b.outcome) ORDER BY b.url)
                   FILTER (WHERE NOT b.is_root))[1:10]) AS failed_files
  FROM outs o LEFT JOIN bad b ON b.outlet_id = o.outlet_id
  GROUP BY o.outlet_id
),
wb AS (                          -- Wayback lookups (L-29 backfill, L-30 re-check), done by the run or its passes
  SELECT w.outlet_id, count(*) AS lookups, count(*) FILTER (WHERE NOT w.done) AS failed
  FROM links.wayback_lookups(p_run_id) w
  GROUP BY w.outlet_id
),
sight AS (                       -- per link: how it belongs to the window and where it is placed in it
  SELECT l.outlet_id, s.link_id,
         -- dated inside the window (any sighting): the days without links (heatmap)
         min(s.sitemap_date) FILTER (WHERE s.sitemap_date BETWEEN run.wf AND run.wt) AS d_in,
         -- dated inside the window and not after its file's own date range: placed on that day
         min(s.sitemap_date) FILTER (WHERE s.sitemap_date BETWEEN run.wf AND run.wt
                                       AND (n.url_date_to IS NULL OR s.sitemap_date <= n.url_date_to)) AS d_ok,
         -- dated after its file's own range, the file dated inside the window: edited later,
         -- spread over the file's days in the window (the earliest such file)
         (array_agg(greatest(n.url_date_from, run.wf) ORDER BY n.url_date_from) FILTER (
            WHERE s.sitemap_date > n.url_date_to AND n.url_date_from <= run.wt AND n.url_date_to >= run.wf))[1] AS e_from,
         (array_agg(least(n.url_date_to, run.wt) ORDER BY n.url_date_from) FILTER (
            WHERE s.sitemap_date > n.url_date_to AND n.url_date_from <= run.wt AND n.url_date_to >= run.wf))[1] AS e_to,
         bool_or(s.sitemap_date IS NULL) AS undated,
         bool_or(s.sitemap_date > run.wt) AS after
  FROM links.link_sightings s
  JOIN links.links l ON l.link_id = s.link_id
  JOIN links.sitemap_nodes n ON n.node_id = s.node_id
  CROSS JOIN run
  WHERE s.run_id IN (SELECT run_id FROM runs_in)
  GROUP BY l.outlet_id, s.link_id
),
placed AS (                      -- a day, or a range of days to spread over
  SELECT x.outlet_id, x.link_id, x.d_in, x.undated, x.after, x.e_from,
         CASE WHEN x.d_ok IS NOT NULL THEN x.d_ok WHEN x.e_from IS NULL THEN x.d_in END AS day,
         CASE WHEN x.d_ok IS NULL THEN x.e_from END AS spread_from,
         CASE WHEN x.d_ok IS NULL THEN x.e_to END   AS spread_to
  FROM sight x
),
vol AS (
  SELECT o.outlet_id,
         count(p.link_id) FILTER (WHERE p.day IS NOT NULL OR p.spread_from IS NOT NULL OR p.undated) AS links_window,
         count(p.link_id) FILTER (WHERE p.day IS NOT NULL OR p.spread_from IS NOT NULL)              AS links_dated,
         count(p.link_id) FILTER (WHERE p.day IS NULL AND p.spread_from IS NULL AND p.undated)        AS links_undated,
         count(p.link_id) FILTER (WHERE p.day IS NULL AND p.spread_from IS NULL AND NOT p.undated AND p.after) AS links_after,
         count(p.link_id) FILTER (WHERE p.d_in IS NULL AND p.e_from IS NOT NULL)                     AS links_edited
  FROM outs o LEFT JOIN placed p ON p.outlet_id = o.outlet_id
  GROUP BY o.outlet_id
),
hol AS (                         -- the Mondays of holiday weeks (LINKS-12)
  SELECT DISTINCT date_trunc('week', h)::date AS start FROM unnest(coalesce(p_holidays, '{}'::date[])) h
),
days AS (
  SELECT o.outlet_id, g::date AS day, (date_trunc('week', g)::date IN (SELECT hol.start FROM hol)) AS holiday
  FROM outs o CROSS JOIN run CROSS JOIN LATERAL generate_series(run.wf, run.wt, interval '1 day') g
),
spread AS (
  SELECT p.outlet_id, p.spread_from, p.spread_to, count(*) AS n
  FROM placed p WHERE p.spread_from IS NOT NULL GROUP BY 1, 2, 3
),
daily AS (                       -- links per day, edited-later links spread over their file's days
  SELECT z.outlet_id, z.day, sum(z.w) AS n
  FROM (
    SELECT p.outlet_id, p.day, 1::numeric AS w FROM placed p WHERE p.day IS NOT NULL
    UNION ALL
    SELECT sp.outlet_id, g::date, sp.n::numeric / (sp.spread_to - sp.spread_from + 1)
    FROM spread sp CROSS JOIN LATERAL generate_series(sp.spread_from, sp.spread_to, interval '1 day') g
  ) z
  GROUP BY z.outlet_id, z.day
),
dated_days AS (SELECT p.outlet_id, p.d_in AS day FROM placed p WHERE p.d_in IS NOT NULL GROUP BY 1, 2),
zero AS (                        -- days without links; those in holiday weeks are not judged
  SELECT d.outlet_id, count(*) FILTER (WHERE dd.day IS NULL AND NOT d.holiday) AS zero_days,
         (array_agg(d.day ORDER BY d.day) FILTER (WHERE dd.day IS NULL AND NOT d.holiday))[1:31] AS zero_list,
         (array_agg(d.day ORDER BY d.day) FILTER (WHERE dd.day IS NULL AND d.holiday))[1:31] AS zero_holiday
  FROM days d LEFT JOIN dated_days dd ON dd.outlet_id = d.outlet_id AND dd.day = d.day
  GROUP BY d.outlet_id
),
ref_runs AS (                    -- earlier windows in which the newspaper counts as complete
  SELECT DISTINCT r.run_id, r.window_from, r.window_to, s.outlet_id
  FROM ops.runs r
  JOIN links.sitemap_crawls c ON c.run_id = r.run_id
  JOIN config.sitemaps s      ON s.sitemap_id = c.sitemap_id
  WHERE r.kind = 'links' AND r.run_id <> p_run_id AND r.window_from IS NOT NULL
    AND coalesce(r.parameters->>'pass', 'main') NOT IN ('retry', 'wayback')
    AND c.status <> 'excluded_at_input'
    AND s.outlet_id IN (SELECT o.outlet_id FROM outs o)
    AND (coalesce((r.parameters->>'legacy')::boolean, false)
         OR (SELECT k.verdict FROM links.completeness_checks k
             WHERE k.run_id = r.run_id AND k.outlet_id = s.outlet_id
             ORDER BY k.check_id DESC LIMIT 1) IN ('complete', 'accepted'))
),
ref_cand AS (
  SELECT DISTINCT rr.outlet_id, g::date AS day
  FROM ref_runs rr CROSS JOIN LATERAL generate_series(rr.window_from, rr.window_to, interval '1 day') g
),
ref_days AS (                    -- the closest days before the window first, then after it
  SELECT z.outlet_id, z.day
  FROM (
    SELECT c.outlet_id, c.day,
           row_number() OVER (PARTITION BY c.outlet_id
                              ORDER BY (c.day > run.wt), CASE WHEN c.day < run.wf THEN run.wf - c.day ELSE c.day - run.wt END) AS rk
    FROM ref_cand c CROSS JOIN run
    WHERE c.day < run.wf OR c.day > run.wt
  ) z
  WHERE z.rk <= p_reference_days
),
ref_counts AS (
  SELECT l.outlet_id, s.sitemap_date AS day, count(DISTINCT s.link_id) AS n
  FROM links.link_sightings s JOIN links.links l ON l.link_id = s.link_id
  WHERE s.sitemap_date IN (SELECT DISTINCT rd.day FROM ref_days rd)
    AND l.outlet_id IN (SELECT o.outlet_id FROM outs o)
  GROUP BY l.outlet_id, s.sitemap_date
),
ref AS (
  SELECT rd.outlet_id, count(*) AS ndays, min(rd.day) AS ref_from, max(rd.day) AS ref_to,
         (percentile_cont(0.5) WITHIN GROUP (ORDER BY coalesce(rc.n, 0)))::numeric AS expected
  FROM ref_days rd LEFT JOIN ref_counts rc ON rc.outlet_id = rd.outlet_id AND rc.day = rd.day
  GROUP BY rd.outlet_id
  HAVING count(*) >= p_min_reference_days
),
periods AS (                     -- every week (from its Monday) and month of the window, with its days and links
  SELECT d.outlet_id, k.kind, k.start, count(*) AS days_in, coalesce(sum(dl.n), 0) AS n
  FROM days d
  LEFT JOIN daily dl ON dl.outlet_id = d.outlet_id AND dl.day = d.day
  CROSS JOIN LATERAL (VALUES ('week', date_trunc('week', d.day)::date), ('month', date_trunc('month', d.day)::date)) k(kind, start)
  GROUP BY d.outlet_id, k.kind, k.start
),
period_share AS (
  SELECT pe.outlet_id, pe.kind, pe.start, pe.days_in, pe.n,
         pe.n / nullif(r.expected * pe.days_in, 0) AS share,
         pe.days_in >= CASE pe.kind WHEN 'week' THEN 4 ELSE 7 END AS judged,
         (pe.kind = 'week' AND pe.start IN (SELECT hol.start FROM hol)) AS holiday,
         CASE pe.kind WHEN 'week' THEN p_week_min_share ELSE p_month_min_share END AS min_share
  FROM periods pe LEFT JOIN ref r ON r.outlet_id = pe.outlet_id
),
period_eval AS (
  SELECT ps.outlet_id,
         array_agg(to_char(ps.start, 'YYYY-MM-DD') ORDER BY ps.start) FILTER (
           WHERE ps.kind = 'week' AND ps.judged AND NOT ps.holiday AND ps.share < ps.min_share) AS low_weeks,
         array_agg(to_char(ps.start, 'YYYY-MM-DD') ORDER BY ps.start) FILTER (
           WHERE ps.kind = 'week' AND ps.judged AND ps.holiday AND ps.share < ps.min_share) AS holiday_low,
         array_agg(to_char(ps.start, 'YYYY-MM') ORDER BY ps.start) FILTER (
           WHERE ps.kind = 'month' AND ps.judged AND ps.share < ps.min_share) AS low_months,
         jsonb_object_agg(to_char(ps.start, 'YYYY-MM-DD'),
                          jsonb_build_object('links', round(ps.n), 'days', ps.days_in, 'share', round(ps.share, 3),
                                             'holiday', CASE WHEN ps.holiday THEN true END))
           FILTER (WHERE ps.kind = 'week') AS weeks,
         jsonb_object_agg(to_char(ps.start, 'YYYY-MM'),
                          jsonb_build_object('links', round(ps.n), 'days', ps.days_in, 'share', round(ps.share, 3)))
           FILTER (WHERE ps.kind = 'month') AS months
  FROM period_share ps
  GROUP BY ps.outlet_id
),
base AS (
  SELECT o.outlet_id, run.wf, run.wt, run.ndays, run.wayback,
         cr.sitemaps, cr.sitemaps_ok, cr.sitemaps_retry, cr.sitemaps_failed,
         fs.roots_failed, fs.roots_not_xml, fs.files_failed, fs.failed_roots, fs.failed_files,
         CASE WHEN run.wayback THEN coalesce(wb.lookups, 0) END AS wayback_lookups,
         CASE WHEN run.wayback THEN coalesce(wb.failed, 0) END  AS wayback_failed,
         v.links_window, v.links_dated, v.links_undated, v.links_after, v.links_edited,
         round(v.links_dated::numeric / run.ndays, 2) AS per_day,
         r.expected, r.ndays AS ref_ndays, r.ref_from, r.ref_to,
         z.zero_days, z.zero_list, z.zero_holiday,
         coalesce(pv.low_weeks, '{}') AS low_weeks, coalesce(pv.low_months, '{}') AS low_months,
         coalesce(pv.holiday_low, '{}') AS holiday_low,
         pv.weeks, pv.months
  FROM outs o CROSS JOIN run
  JOIN cr   ON cr.outlet_id = o.outlet_id
  JOIN fs   ON fs.outlet_id = o.outlet_id
  JOIN vol v ON v.outlet_id = o.outlet_id
  JOIN zero z ON z.outlet_id = o.outlet_id
  LEFT JOIN wb ON wb.outlet_id = o.outlet_id
  LEFT JOIN ref r ON r.outlet_id = o.outlet_id
  LEFT JOIN period_eval pv ON pv.outlet_id = o.outlet_id
),
judged AS (
  SELECT b.*,
         array_remove(ARRAY[
           CASE WHEN b.sitemaps = 0 THEN 'no_sitemap_for_window' END,
           CASE WHEN b.roots_failed > 0 THEN 'sitemap_unreachable' END,
           CASE WHEN b.files_failed > 0 THEN 'files_failed' END,
           CASE WHEN b.sitemaps_retry > 0 THEN 'retry_open' END,
           CASE WHEN b.sitemaps_failed > 0 THEN 'crawl_failed' END,
           CASE WHEN b.wayback_failed > 0 THEN 'wayback_failed' END,
           CASE WHEN b.links_window = 0 AND coalesce(b.expected * b.ndays, 1) >= 1 THEN 'no_links' END,
           CASE WHEN b.links_window > 0 AND b.expected > 0 AND b.expected * b.ndays >= 20
                     AND b.per_day < p_min_share * b.expected THEN 'too_few_links' END,
           CASE WHEN b.links_window > 0 AND cardinality(b.low_weeks) > 0 THEN 'low_weeks' END,
           CASE WHEN b.links_window > 0 AND cardinality(b.low_months) > 0 THEN 'low_months' END,
           CASE WHEN b.links_window > 0 AND b.expected >= p_zero_day_min_expected AND b.zero_days > 0 THEN 'days_without_links' END
         ], NULL) AS reasons,
         array_remove(ARRAY[
           CASE WHEN b.roots_not_xml > 0 THEN 'sitemap_not_xml' END,
           CASE WHEN coalesce(b.expected, 0) = 0 AND NOT (b.links_dated = 0 AND b.links_undated > 0) THEN 'no_reference' END,
           CASE WHEN b.links_dated = 0 AND b.links_undated > 0 THEN 'undated' END,
           CASE WHEN NOT b.wayback THEN 'wayback_skipped' END,
           CASE WHEN b.links_after > 0 AND b.links_after > p_dates_after_share * (b.links_dated + b.links_after)
                THEN 'dates_after_window' END,
           CASE WHEN b.links_window > 0 AND (cardinality(b.holiday_low) > 0
                     OR (b.expected >= p_zero_day_min_expected AND cardinality(b.zero_holiday) > 0)) THEN 'holiday_weeks' END
         ], NULL) AS warnings
  FROM base b
)
SELECT j.outlet_id,
       CASE
         WHEN cardinality(j.reasons) > 0
              AND (j.sitemaps = 0 OR j.links_window = 0 OR j.sitemaps_failed >= j.sitemaps
                   OR j.roots_failed + j.roots_not_xml >= j.sitemaps) THEN 'failed'
         WHEN cardinality(j.reasons) > 0 THEN 'incomplete'
         WHEN coalesce(j.expected, 0) = 0 OR (j.links_dated = 0 AND j.links_undated > 0) OR NOT j.wayback THEN 'unverified'
         ELSE 'complete'
       END,
       j.reasons, j.warnings, j.wf, j.wt,
       j.sitemaps::integer, j.sitemaps_ok::integer, j.sitemaps_retry::integer, j.sitemaps_failed::integer,
       j.roots_failed::integer, j.files_failed::integer, j.wayback_lookups::integer, j.wayback_failed::integer,
       j.links_window::integer, j.links_dated::integer, j.links_undated::integer, j.links_after::integer,
       j.links_edited::integer,
       j.per_day, round(j.expected, 2), j.ref_ndays::integer, j.ref_from, j.ref_to,
       round(j.per_day / nullif(j.expected, 0), 3),
       j.zero_days::integer, j.low_weeks, j.low_months,
       jsonb_strip_nulls(jsonb_build_object(
         'failed_roots', j.failed_roots, 'failed_files', j.failed_files, 'weeks', j.weeks, 'months', j.months,
         'days_without_links', to_jsonb(j.zero_list),
         'holiday_weeks', CASE WHEN cardinality(j.holiday_low) > 0 THEN to_jsonb(j.holiday_low) END,
         'holiday_days_without_links', CASE WHEN j.expected >= p_zero_day_min_expected THEN to_jsonb(j.zero_holiday) END))
FROM judged j
ORDER BY j.outlet_id
$$;
COMMENT ON FUNCTION links.completeness(bigint, numeric, numeric, numeric, numeric, integer, integer, numeric, date[]) IS
  'Completeness judgement per newspaper of a main links run and its retry passes (LINKS-8, LINKS-11): technical reasons (unreadable top-level sitemaps, failed sitemap files, open retries, failed crawls, failed or missing Wayback lookups) and volume reasons (links per day of the whole window below p_min_share of the usual volume; weeks with 4+ days below p_week_min_share and months with 7+ days below p_month_min_share of it; days without links). Usual volume = median daily dated links over up to p_reference_days days of earlier windows in which the newspaper was complete, accepted or the thesis. Links edited later (dated after their sitemap file''s own date range) count spread over that file''s days. Weeks containing one of p_holidays are not judged for volume or days without links (warning holiday_weeks; Zorbey 2026-12-11). Thresholds and holidays: links.completeness in config/settings.yaml. Read-only; pipeline/1_links/completeness.R stores the result in links.completeness_checks.';

-- Readable explanation of one check (dashboard, job report)
CREATE FUNCTION links.completeness_explain(k links.completeness_checks) RETURNS text
LANGUAGE sql STABLE AS $$
  SELECT nullif(concat_ws('; ',
    CASE WHEN k.verdict = 'accepted' THEN format('accepted by hand: %s', k.note) END,
    CASE WHEN 'no_sitemap_for_window' = ANY (k.reasons) THEN 'no top-level sitemap of this newspaper covers the window' END,
    CASE WHEN 'sitemap_unreachable' = ANY (k.reasons) THEN
      format('%s top-level sitemap(s) could not be read (%s): moved or blocked? A 404 means the sitemap moved: run the sitemap discovery',
             k.roots_failed,
             (SELECT string_agg(format('%s: %s', e->>'url', e->>'outcome'), ', ') FROM jsonb_array_elements(k.details->'failed_roots') e
              WHERE e->>'outcome' IS NOT NULL)) END,
    CASE WHEN 'files_failed' = ANY (k.reasons) THEN
      format('%s sitemap file(s) inside the tree failed (e.g. %s)', k.files_failed,
             (SELECT format('%s: %s', e->>'url', e->>'outcome') FROM jsonb_array_elements(k.details->'failed_files') e LIMIT 1)) END,
    CASE WHEN 'retry_open' = ANY (k.reasons) THEN
      format('%s sitemap(s) were blocked: switch the VPN server and run the retry pass', k.sitemaps_retry) END,
    CASE WHEN 'crawl_failed' = ANY (k.reasons) THEN format('%s crawl(s) ended with an error (e.g. the run stopped)', k.sitemaps_failed) END,
    CASE WHEN 'wayback_failed' = ANY (k.reasons) THEN
      format('%s of %s Wayback Machine lookups failed or never ran: finish them with a Wayback pass (jobs/run_links.R --wayback-of %s)',
             k.wayback_failed, k.wayback_lookups, k.run_id) END,
    CASE WHEN 'no_links' = ANY (k.reasons) THEN 'not a single link found for the window' END,
    CASE WHEN 'too_few_links' = ANY (k.reasons) THEN
      format('%s links a day, usually %s (%s %%)', round(k.per_day), round(k.expected_per_day), round(100 * k.share)) END,
    CASE WHEN 'low_weeks' = ANY (k.reasons) THEN
      format('%s week(s) with too few links: %s%s', cardinality(k.low_weeks),
             (SELECT string_agg(format('week of %s (%s %% of usual)', w, round(100 * (k.details->'weeks'->w->>'share')::numeric)), ', ')
              FROM (SELECT w FROM unnest(k.low_weeks) w LIMIT 5) z),
             CASE WHEN cardinality(k.low_weeks) > 5 THEN ', ...' ELSE '' END) END,
    CASE WHEN 'low_months' = ANY (k.reasons) THEN
      format('months with too few links: %s',
             (SELECT string_agg(format('%s (%s %% of usual)', m, round(100 * (k.details->'months'->m->>'share')::numeric)), ', ')
              FROM unnest(k.low_months) m)) END,
    CASE WHEN 'days_without_links' = ANY (k.reasons) THEN
      format('%s day(s) without any link (%s%s)', k.zero_days,
             (SELECT string_agg(d, ', ') FROM (SELECT jsonb_array_elements_text(k.details->'days_without_links') d LIMIT 5) z),
             CASE WHEN k.zero_days > 5 THEN ', ...' ELSE '' END) END,
    CASE WHEN 'no_reference' = ANY (k.warnings) THEN 'no earlier complete window to compare the number of links with' END,
    CASE WHEN 'undated' = ANY (k.warnings) THEN 'its sitemaps give no dates, so the number of links per day cannot be checked' END,
    CASE WHEN 'wayback_skipped' = ANY (k.warnings) THEN 'run without the Wayback steps' END,
    CASE WHEN 'dates_after_window' = ANY (k.warnings) THEN
      format('%s links in sitemap files without a date of the window are dated after it (mostly newer articles); they count for a later window', k.links_after) END,
    CASE WHEN coalesce(k.links_edited, 0) > 0 THEN
      format('%s links were edited after the window and count for it through the date of their sitemap file', k.links_edited) END,
    CASE WHEN 'sitemap_not_xml' = ANY (k.warnings) THEN 'a configured top-level file is not a sitemap (e.g. an RSS feed)' END,
    CASE WHEN 'holiday_weeks' = ANY (k.warnings) THEN
      concat('holiday weeks, not judged: ', concat_ws('; ',
        (SELECT string_agg(format('week of %s (%s %% of usual)', w, round(100 * (k.details->'weeks'->w->>'share')::numeric)), ', ')
         FROM jsonb_array_elements_text(k.details->'holiday_weeks') w),
        (SELECT 'no link on ' || string_agg(d, ', ') FROM jsonb_array_elements_text(k.details->'holiday_days_without_links') d))) END
  ), '')
$$;
COMMENT ON FUNCTION links.completeness_explain(links.completeness_checks) IS
  'One readable sentence list for a completeness check: why it is not complete, with the evidence (failed sitemaps and their outcome, links per day against the usual volume, low weeks and months, days without links), the warnings (incl. holiday weeks that were not judged) and how many links were edited later.';

CREATE VIEW dashboard.links_completeness AS
SELECT DISTINCT ON (k.run_id, k.outlet_id)
       k.check_id, k.run_id, k.outlet_id, o.domain, k.checked_at, k.checked_by_run_id,
       k.verdict, k.verdict IN ('complete', 'accepted') AS collected,
       k.reasons, k.warnings, k.window_from, k.window_to,
       k.sitemaps, k.sitemaps_ok, k.sitemaps_retry, k.sitemaps_failed, k.roots_failed, k.files_failed,
       k.wayback_lookups, k.wayback_failed,
       k.links_window, k.links_dated, k.links_undated, k.links_after, k.links_edited,
       k.per_day, k.expected_per_day, k.share, k.reference_days, k.reference_from, k.reference_to,
       k.zero_days, k.low_weeks, k.low_months, k.details, k.note,
       links.completeness_explain(k) AS explanation
FROM links.completeness_checks k
JOIN config.outlets o ON o.outlet_id = k.outlet_id
ORDER BY k.run_id, k.outlet_id, k.check_id DESC;
COMMENT ON VIEW dashboard.links_completeness IS
  'The newest completeness check per links run and newspaper (LINKS-8), with collected = complete or accepted and a readable explanation. Only collected newspapers count for a window in dashboard.links_crawled_outlets.';
