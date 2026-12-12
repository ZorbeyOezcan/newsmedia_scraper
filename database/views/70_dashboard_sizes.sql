-- =============================================================================
-- 70_dashboard_sizes.sql: how big the database and every table are
-- =============================================================================
-- For the budget (database_settings.md section 10): ops.requests grows fastest.
-- =============================================================================

DROP VIEW IF EXISTS dashboard.table_sizes CASCADE;

CREATE VIEW dashboard.table_sizes AS
SELECT n.nspname                                      AS schema_name,
       c.relname                                      AS table_name,
       CASE WHEN c.reltuples < 0 THEN NULL ELSE c.reltuples::bigint END AS estimated_rows,
       pg_total_relation_size(c.oid)                  AS total_bytes,
       pg_relation_size(c.oid)                        AS table_bytes,
       pg_indexes_size(c.oid)                         AS index_bytes,
       pg_size_pretty(pg_total_relation_size(c.oid))  AS total_size,
       pg_size_pretty(pg_database_size(current_database())) AS database_size
FROM pg_class c
JOIN pg_namespace n ON n.oid = c.relnamespace
WHERE c.relkind IN ('r', 'p')
  AND n.nspname IN ('config', 'links', 'articles', 'cleaning', 'ops', 'dashboard', 'public');
COMMENT ON VIEW dashboard.table_sizes IS
  'Size of every project table (data, indexes, TOAST) and of the whole database. estimated_rows comes from the planner statistics (NULL before the first ANALYZE).';
