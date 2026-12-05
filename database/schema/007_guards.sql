-- =============================================================================
-- 007_guards.sql: the database enforces the old double checks
-- =============================================================================
-- 1. Foreign keys from ops.* to links.* (links.* is created after ops.*).
-- 2. Nothing is deleted or emptied (old rule A-44; cleaning labels instead).
-- 3. Stored content is not changed: a new version is stored instead.
-- 4. A link's status only rises (old priority A-38; flags cannot drift, A-40).
-- 5. A finished run stays finished.
-- A deliberate tool can pass guards 2-5 for one transaction by setting
-- newsmedia.override_reason (core/db.R: db_with_override()); every such
-- override is recorded in ops.overrides, deleted rows in full.
-- New tables in later migrations must get the delete guard too:
-- dashboard.integrity_checks lists every table that lacks it.
-- =============================================================================

-- ---------------------------------------------------------------------------
-- 1. Foreign keys into links.*
-- ---------------------------------------------------------------------------
ALTER TABLE ops.requests  ADD CONSTRAINT requests_link_fk  FOREIGN KEY (link_id) REFERENCES links.links;
ALTER TABLE ops.requests  ADD CONSTRAINT requests_node_fk  FOREIGN KEY (node_id) REFERENCES links.sitemap_nodes;
ALTER TABLE ops.run_links ADD CONSTRAINT run_links_link_fk FOREIGN KEY (link_id) REFERENCES links.links;

-- ---------------------------------------------------------------------------
-- Override support
-- ---------------------------------------------------------------------------
CREATE FUNCTION ops.override_reason() RETURNS text
LANGUAGE sql STABLE AS $$
  SELECT nullif(btrim(current_setting('newsmedia.override_reason', true)), '')
$$;
COMMENT ON FUNCTION ops.override_reason() IS
  'The override reason set for the current transaction (SET LOCAL newsmedia.override_reason), or NULL. Guards pass only when it is set.';

-- ---------------------------------------------------------------------------
-- 2. Nothing is deleted or emptied
-- ---------------------------------------------------------------------------
CREATE FUNCTION ops.guard_no_delete() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE
  reason text := ops.override_reason();
BEGIN
  IF reason IS NULL THEN
    RAISE EXCEPTION 'Rows of %.% are never deleted (database guard).', TG_TABLE_SCHEMA, TG_TABLE_NAME
      USING HINT = 'Label or update the row instead. A deliberate tool can delete with db_with_override(); the row is then kept in ops.overrides.';
  END IF;
  INSERT INTO ops.overrides (table_name, operation, reason, old_row)
  VALUES (TG_TABLE_SCHEMA || '.' || TG_TABLE_NAME, 'DELETE', reason, to_jsonb(OLD));
  RETURN OLD;
END;
$$;
COMMENT ON FUNCTION ops.guard_no_delete() IS
  'Trigger: refuses DELETE unless an override reason is set; records every overridden delete with the full row in ops.overrides (A-44).';

CREATE FUNCTION ops.guard_no_truncate() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE
  reason text := ops.override_reason();
BEGIN
  IF reason IS NULL THEN
    RAISE EXCEPTION '%.% is never emptied (database guard).', TG_TABLE_SCHEMA, TG_TABLE_NAME
      USING HINT = 'A deliberate tool can do it with db_with_override().';
  END IF;
  INSERT INTO ops.overrides (table_name, operation, reason)
  VALUES (TG_TABLE_SCHEMA || '.' || TG_TABLE_NAME, 'TRUNCATE', reason);
  RETURN NULL;
END;
$$;
COMMENT ON FUNCTION ops.guard_no_truncate() IS
  'Trigger: refuses TRUNCATE unless an override reason is set; records it in ops.overrides.';

DO $$
DECLARE
  t record;
BEGIN
  FOR t IN
    SELECT n.nspname AS schema_name, c.relname AS table_name
    FROM pg_class c
    JOIN pg_namespace n ON n.oid = c.relnamespace
    WHERE c.relkind IN ('r', 'p')
      AND n.nspname IN ('config', 'links', 'articles', 'cleaning', 'ops')
  LOOP
    EXECUTE format('CREATE TRIGGER guard_no_delete BEFORE DELETE ON %I.%I FOR EACH ROW EXECUTE FUNCTION ops.guard_no_delete()',
                   t.schema_name, t.table_name);
    EXECUTE format('CREATE TRIGGER guard_no_truncate BEFORE TRUNCATE ON %I.%I FOR EACH STATEMENT EXECUTE FUNCTION ops.guard_no_truncate()',
                   t.schema_name, t.table_name);
  END LOOP;
END;
$$;

-- ---------------------------------------------------------------------------
-- 3. Stored content is not changed
-- ---------------------------------------------------------------------------
-- Arguments: 'allow', col, col, ...  -> only these columns may change
--            'protect', col, col, ... -> these columns may not change
-- updated_at and generated columns are always ignored (generated columns are
-- computed after BEFORE triggers, so they are compared through their inputs).
CREATE FUNCTION ops.guard_content() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE
  mode      text   := TG_ARGV[0];
  listed    text[] := TG_ARGV[1:];
  generated text[];
  ignored   text[];
  old_j     jsonb;
  new_j     jsonb;
  reason    text;
BEGIN
  SELECT coalesce(array_agg(a.attname::text), ARRAY[]::text[]) INTO generated
  FROM pg_attribute a
  WHERE a.attrelid = TG_RELID AND a.attnum > 0 AND NOT a.attisdropped AND a.attgenerated <> '';
  ignored := generated || ARRAY['updated_at'];

  IF mode = 'allow' THEN
    old_j := to_jsonb(OLD) - (ignored || listed);
    new_j := to_jsonb(NEW) - (ignored || listed);
  ELSIF mode = 'protect' THEN
    SELECT coalesce(jsonb_object_agg(k, v), '{}'::jsonb) INTO old_j
    FROM jsonb_each(to_jsonb(OLD)) AS e(k, v) WHERE k = ANY (listed);
    SELECT coalesce(jsonb_object_agg(k, v), '{}'::jsonb) INTO new_j
    FROM jsonb_each(to_jsonb(NEW)) AS e(k, v) WHERE k = ANY (listed);
  ELSE
    RAISE EXCEPTION 'ops.guard_content: first argument must be allow or protect, got %', mode;
  END IF;

  IF old_j IS DISTINCT FROM new_j THEN
    reason := ops.override_reason();
    IF reason IS NULL THEN
      RAISE EXCEPTION 'Stored content of %.% cannot be changed (database guard).', TG_TABLE_SCHEMA, TG_TABLE_NAME
        USING DETAIL = CASE WHEN mode = 'allow'
                            THEN 'Only these columns may change: ' || coalesce(array_to_string(listed, ', '), '(none)')
                            ELSE 'These columns may not change: ' || array_to_string(listed, ', ') END,
              HINT = 'Store a new row or version instead. A deliberate tool can change it with db_with_override().';
    END IF;
    INSERT INTO ops.overrides (table_name, operation, reason, old_row, new_row)
    VALUES (TG_TABLE_SCHEMA || '.' || TG_TABLE_NAME, 'UPDATE', reason, to_jsonb(OLD), to_jsonb(NEW));
  END IF;
  RETURN NEW;
END;
$$;
COMMENT ON FUNCTION ops.guard_content() IS
  'Trigger: refuses changes to stored content unless an override reason is set. Argument allow = only the listed columns may change; protect = the listed columns may not change.';

-- Fully immutable once written (only an override can change them).
CREATE TRIGGER guard_content BEFORE UPDATE ON links.link_sightings     FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow');
CREATE TRIGGER guard_content BEFORE UPDATE ON links.sitemap_discovery  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.requests             FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.run_events           FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.identity_checks      FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.blocks               FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.overrides            FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.upload_batches       FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.parser_checks        FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow');
CREATE TRIGGER guard_content BEFORE UPDATE ON config.rule_versions     FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow');

-- Content fixed, a few bookkeeping columns may change.
CREATE TRIGGER guard_content BEFORE UPDATE ON articles.articles
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow', 'is_current');
CREATE TRIGGER guard_content BEFORE UPDATE ON articles.parse_failures
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow', 'resolved_article_id', 'resolved_at');
CREATE TRIGGER guard_content BEFORE UPDATE ON cleaning.exclusion_labels
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow', 'lifted_at', 'lifted_by_run_id', 'lift_reason');
CREATE TRIGGER guard_content BEFORE UPDATE ON cleaning.article_labels
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow', 'lifted_at', 'lifted_by_run_id');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.raw_files
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow', 'removed_at', 'removed_reason', 'storage', 'stored_bytes');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.sessions
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow', 'killed_at', 'kill_reason', 'requests_made');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.run_links
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow', 'released_at', 'result_status');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.alerts
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('allow', 'acknowledged_at', 'resolved_at');

-- Mostly mutable rows whose identity must not change.
CREATE TRIGGER guard_content BEFORE UPDATE ON links.links
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('protect', 'url', 'outlet_id', 'first_seen_run_id', 'first_seen_at', 'legacy_input_id');
CREATE TRIGGER guard_content BEFORE UPDATE ON links.sitemap_nodes
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('protect', 'crawl_id', 'url', 'first_seen_at', 'legacy_current_url_id');
CREATE TRIGGER guard_content BEFORE UPDATE ON links.sitemap_crawls
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('protect', 'run_id', 'sitemap_id', 'pass', 'started_at');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.runs
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('protect', 'kind', 'created_at', 'started_by', 'legacy_chunk');
CREATE TRIGGER guard_content BEFORE UPDATE ON ops.identities
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('protect', 'ip_address', 'first_seen_at', 'legacy_vpn_log_id');
CREATE TRIGGER guard_content BEFORE UPDATE ON config.outlets
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('protect', 'domain');
CREATE TRIGGER guard_content BEFORE UPDATE ON config.sitemaps
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('protect', 'url', 'outlet_id');
CREATE TRIGGER guard_content BEFORE UPDATE ON config.user_agents
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('protect', 'pool', 'pool_index', 'user_agent');

-- ---------------------------------------------------------------------------
-- 4. A link's status only rises; attempts only grow
-- ---------------------------------------------------------------------------
CREATE FUNCTION links.guard_status() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE
  reason text;
BEGIN
  IF links.status_rank(NEW.status) < links.status_rank(OLD.status) OR NEW.attempts < OLD.attempts THEN
    reason := ops.override_reason();
    IF reason IS NULL THEN
      RAISE EXCEPTION 'Link % cannot go from status % (% attempts) back to % (% attempts) (database guard).',
        OLD.link_id, OLD.status, OLD.attempts, NEW.status, NEW.attempts
        USING DETAIL = 'Status precedence: done > parse_failure > error > retry > pending; a new outcome never lowers it.',
              HINT = 'A deliberate tool (e.g. a re-parse) can lower it with db_with_override().';
    END IF;
    INSERT INTO ops.overrides (table_name, operation, reason, old_row, new_row)
    VALUES ('links.links', 'STATUS_DOWNGRADE', reason, to_jsonb(OLD), to_jsonb(NEW));
  END IF;
  RETURN NEW;
END;
$$;
COMMENT ON FUNCTION links.guard_status() IS
  'Trigger: a link''s status may only rise (done > parse_failure > error > retry > pending, A-38) and attempts may only grow, unless an override reason is set.';

CREATE TRIGGER guard_status BEFORE UPDATE OF status, attempts ON links.links
  FOR EACH ROW EXECUTE FUNCTION links.guard_status();

-- ---------------------------------------------------------------------------
-- 5. Run status moves forward only
-- ---------------------------------------------------------------------------
CREATE FUNCTION ops.guard_run_status() RETURNS trigger
LANGUAGE plpgsql AS $$
DECLARE
  reason text;
BEGIN
  IF NEW.status IS DISTINCT FROM OLD.status AND NOT (
       (OLD.status = 'queued'  AND NEW.status IN ('running', 'cancelled'))
    OR (OLD.status = 'running' AND NEW.status IN ('done', 'failed', 'crashed', 'cancelled'))) THEN
    reason := ops.override_reason();
    IF reason IS NULL THEN
      RAISE EXCEPTION 'Run % cannot go from status % to % (database guard).', OLD.run_id, OLD.status, NEW.status
        USING DETAIL = 'Allowed: queued -> running | cancelled; running -> done | failed | crashed | cancelled. Final states stay final.';
    END IF;
    INSERT INTO ops.overrides (table_name, operation, reason, old_row, new_row)
    VALUES ('ops.runs', 'RUN_REOPEN', reason, to_jsonb(OLD), to_jsonb(NEW));
  END IF;
  RETURN NEW;
END;
$$;
COMMENT ON FUNCTION ops.guard_run_status() IS
  'Trigger: run status moves forward only (queued -> running -> final); final states stay final unless an override reason is set.';

CREATE TRIGGER guard_run_status BEFORE UPDATE OF status ON ops.runs
  FOR EACH ROW EXECUTE FUNCTION ops.guard_run_status();
