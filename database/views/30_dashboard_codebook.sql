-- =============================================================================
-- 30_dashboard_codebook.sql: the codebook, generated from the database itself
-- =============================================================================
-- Replaces codebook.xlsx (A-02): every column with its type, whether it may be
-- NULL, its default or generation rule and its comment; every constraint with
-- its rule (the allowed values). Always matches the real schema.
-- =============================================================================

DROP VIEW IF EXISTS dashboard.codebook_constraints CASCADE;
DROP VIEW IF EXISTS dashboard.codebook CASCADE;

CREATE VIEW dashboard.codebook AS
SELECT n.nspname                                  AS schema_name,
       c.relname                                  AS table_name,
       obj_description(c.oid, 'pg_class')         AS table_comment,
       a.attnum                                   AS position,
       a.attname                                  AS column_name,
       format_type(a.atttypid, a.atttypmod)       AS data_type,
       NOT a.attnotnull                           AS nullable,
       a.attgenerated <> ''                       AS generated,
       a.attidentity <> ''                        AS identity,
       pg_get_expr(d.adbin, d.adrelid)            AS default_or_expression,
       col_description(c.oid, a.attnum)           AS column_comment
FROM pg_class c
JOIN pg_namespace n ON n.oid = c.relnamespace
JOIN pg_attribute a ON a.attrelid = c.oid AND a.attnum > 0 AND NOT a.attisdropped
LEFT JOIN pg_attrdef d ON d.adrelid = c.oid AND d.adnum = a.attnum
WHERE c.relkind IN ('r', 'p')
  AND n.nspname IN ('config', 'links', 'articles', 'cleaning', 'ops', 'dashboard', 'public');
COMMENT ON VIEW dashboard.codebook IS
  'Every column of every table: type, nullability, default or generation rule, comment (replaces codebook.xlsx, A-02). Sort by schema_name, table_name, position.';

CREATE VIEW dashboard.codebook_constraints AS
SELECT n.nspname                     AS schema_name,
       c.relname                     AS table_name,
       con.conname                   AS constraint_name,
       CASE con.contype
         WHEN 'c' THEN 'check'
         WHEN 'f' THEN 'foreign key'
         WHEN 'p' THEN 'primary key'
         WHEN 'u' THEN 'unique'
         WHEN 'x' THEN 'exclusion'
         ELSE con.contype::text
       END                           AS constraint_type,
       pg_get_constraintdef(con.oid) AS definition
FROM pg_constraint con
JOIN pg_class c     ON c.oid = con.conrelid
JOIN pg_namespace n ON n.oid = c.relnamespace
WHERE n.nspname IN ('config', 'links', 'articles', 'cleaning', 'ops', 'dashboard', 'public')
UNION ALL
SELECT n.nspname, c.relname, i.relname, 'unique index', pg_get_indexdef(i.oid)
FROM pg_index x
JOIN pg_class i     ON i.oid = x.indexrelid
JOIN pg_class c     ON c.oid = x.indrelid
JOIN pg_namespace n ON n.oid = c.relnamespace
WHERE x.indisunique
  AND NOT EXISTS (SELECT 1 FROM pg_constraint con WHERE con.conindid = i.oid)
  AND n.nspname IN ('config', 'links', 'articles', 'cleaning', 'ops', 'dashboard', 'public');
COMMENT ON VIEW dashboard.codebook_constraints IS
  'Every constraint and unique index with its rule: the allowed values (CHECK), the keys and the references. Together with dashboard.codebook it replaces codebook.xlsx.';
