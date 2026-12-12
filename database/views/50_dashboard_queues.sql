-- =============================================================================
-- 50_dashboard_queues.sql: progress per outlet (the old progress report)
-- =============================================================================
-- Translates func_11_generate_progress_report() (A-41): per outlet the links,
-- how many are done, in error, parse failures, waiting for a retry or never
-- attempted, and the progress rate (done + error) / links. Excluded links are
-- counted separately and left out of the rate, as the old cleaner removed
-- them from input.rds.
-- =============================================================================

DROP VIEW IF EXISTS dashboard.queue_by_outlet CASCADE;
DROP FUNCTION IF EXISTS dashboard.queue_for_window(date, date) CASCADE;

CREATE FUNCTION dashboard.queue_for_window(date_from date DEFAULT NULL, date_to date DEFAULT NULL)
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
  -- Two branches instead of "date_from IS NULL OR link_id IN (population)": the OR
  -- made the planner re-run the population for every link (minutes on the full
  -- database); this way the population is computed once (about a second).
  WITH pop AS MATERIALIZED (
    SELECT p.link_id FROM links.population(date_from, date_to) p WHERE date_from IS NOT NULL
  ),
  scoped AS (
    SELECT l.link_id, l.outlet_id, l.status FROM links.links l WHERE date_from IS NULL
    UNION ALL
    SELECT l.link_id, l.outlet_id, l.status FROM pop JOIN links.links l ON l.link_id = pop.link_id
  ),
  scope AS (
    SELECT s.link_id, s.outlet_id, s.status,
           EXISTS (SELECT 1 FROM cleaning.exclusion_labels e
                   WHERE e.link_id = s.link_id AND e.lifted_at IS NULL) AS is_excluded
    FROM scoped s
  )
  SELECT o.outlet_id,
         o.domain,
         o.status,
         count(s.link_id),
         count(*) FILTER (WHERE s.is_excluded),
         count(*) FILTER (WHERE NOT s.is_excluded AND s.status = 'done'),
         count(*) FILTER (WHERE NOT s.is_excluded AND s.status = 'error'),
         count(*) FILTER (WHERE NOT s.is_excluded AND s.status = 'parse_failure'),
         count(*) FILTER (WHERE NOT s.is_excluded AND s.status = 'retry'),
         count(*) FILTER (WHERE NOT s.is_excluded AND s.status = 'pending'),
         count(*) FILTER (WHERE NOT s.is_excluded AND s.status IN ('retry', 'pending')),
         round(
           (count(*) FILTER (WHERE NOT s.is_excluded AND s.status IN ('done', 'error')))::numeric
           / nullif(count(*) FILTER (WHERE NOT s.is_excluded), 0), 4)
  FROM config.outlets o
  JOIN scope s ON s.outlet_id = o.outlet_id
  GROUP BY o.outlet_id, o.domain, o.status
$$;
COMMENT ON FUNCTION dashboard.queue_for_window(date, date) IS
  'Progress per outlet for a date window (links.population), or for all links when called without dates. Columns as the old progress report (A-41): links, excluded, done, error, parse_failure, retry, pending, remaining = retry + pending, progress_rate = (done + error) / not excluded.';

CREATE VIEW dashboard.queue_by_outlet AS
SELECT * FROM dashboard.queue_for_window(NULL, NULL);
COMMENT ON VIEW dashboard.queue_by_outlet IS
  'Progress per outlet over every link ever found (all windows). For one window use dashboard.queue_for_window(date_from, date_to).';
