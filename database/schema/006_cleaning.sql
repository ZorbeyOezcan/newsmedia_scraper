-- =============================================================================
-- 006_cleaning.sql: stage 3, labels (pipeline/3_cleaning)
-- =============================================================================
-- Cleaning labels rows and never deletes them. Exclusion rules match URLs, so
-- exclusion labels attach to links (24,536 of the 62,632 discarded thesis rows
-- never became articles). Algorithmic labels attach to articles. Window
-- membership (in_window) is not stored: it is computed from
-- articles.published_date_berlin in the views, so it can never drift.
-- =============================================================================

-- ---------------------------------------------------------------------------
-- cleaning.exclusion_labels
-- ---------------------------------------------------------------------------
CREATE TABLE cleaning.exclusion_labels (
  label_id           bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  link_id            bigint NOT NULL REFERENCES links.links,
  rule_kind          text NOT NULL,
  rule_key           text NOT NULL,
  rule_version_id    bigint REFERENCES config.rule_versions,
  run_id             bigint NOT NULL REFERENCES ops.runs,
  labeled_at         timestamptz NOT NULL,
  legacy_source_file text,
  legacy_reason      text,
  legacy_deleted_at  timestamptz,
  lifted_at          timestamptz,
  lifted_by_run_id   bigint REFERENCES ops.runs,
  lift_reason        text,
  created_at         timestamptz NOT NULL DEFAULT now(),
  updated_at         timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT exclusion_labels_kind_valid CHECK (rule_kind IN (
    'exact_url', 'path_rule', 'special_rule', 'http_410', 'outlet_removed', 'legacy_unrecorded')),
  CONSTRAINT exclusion_labels_key_not_empty CHECK (btrim(rule_key) <> ''),
  CONSTRAINT exclusion_labels_version_unless_legacy CHECK (
    rule_version_id IS NOT NULL OR legacy_source_file IS NOT NULL OR rule_kind IN ('outlet_removed', 'legacy_unrecorded')),
  CONSTRAINT exclusion_labels_legacy_source_valid CHECK (legacy_source_file IS NULL OR legacy_source_file IN (
    'final_data', 'input', 'retry', 'error', 'parse_error', 'input_final_augmented')),
  CONSTRAINT exclusion_labels_lift_complete CHECK (
    (lifted_at IS NULL AND lifted_by_run_id IS NULL AND lift_reason IS NULL)
    OR (lifted_at IS NOT NULL AND lifted_by_run_id IS NOT NULL AND lift_reason IS NOT NULL)),
  CONSTRAINT exclusion_labels_lift_order CHECK (lifted_at IS NULL OR lifted_at >= labeled_at)
);
-- A rule version labels a link once; every old source file keeps its own label (Q-36).
CREATE UNIQUE INDEX exclusion_labels_unique ON cleaning.exclusion_labels
  (link_id, rule_kind, rule_key, COALESCE(rule_version_id, 0), COALESCE(legacy_source_file, ''));
CREATE INDEX exclusion_labels_active_idx ON cleaning.exclusion_labels (link_id) WHERE lifted_at IS NULL;
COMMENT ON TABLE  cleaning.exclusion_labels IS 'One row per exclusion rule that hit a link (old 12_data_cleaner.R and discarded.rds, A-42...A-46). The link and its articles stay in the database; an active label (lifted_at NULL) keeps the link out of the queue and the corpus. Every hit is kept, not only the first (Q-36). When a rule is fixed (CLEAN-3), labels it no longer justifies are lifted, not deleted.';
COMMENT ON COLUMN cleaning.exclusion_labels.label_id           IS 'Database id.';
COMMENT ON COLUMN cleaning.exclusion_labels.link_id            IS 'Link excluded.';
COMMENT ON COLUMN cleaning.exclusion_labels.rule_kind          IS 'exact_url (the 1,567 hand-collected URLs), path_rule (per-outlet path fragments), special_rule (mdr, rp-online, taz, br, newsflash24/rtl, tag24 regexes), http_410 (the page returned 410 Gone), outlet_removed (the outlet was dropped, e.g. faz.net), legacy_unrecorded (thesis removal without a recorded reason).';
COMMENT ON COLUMN cleaning.exclusion_labels.rule_key           IS 'Which rule within its kind, e.g. bild.de:regional/, special:rp-online_bid, the URL itself for exact_url.';
COMMENT ON COLUMN cleaning.exclusion_labels.rule_version_id    IS 'Version of config/rules/exclusions.yaml that produced the label (NULL for thesis labels).';
COMMENT ON COLUMN cleaning.exclusion_labels.run_id             IS 'Cleaning run (or the import run) that wrote the label.';
COMMENT ON COLUMN cleaning.exclusion_labels.labeled_at         IS 'When the rule was applied (for thesis rows: when the row was deleted).';
COMMENT ON COLUMN cleaning.exclusion_labels.legacy_source_file IS 'Thesis file the row was removed from: final_data, input, retry, error, parse_error, input_final_augmented.';
COMMENT ON COLUMN cleaning.exclusion_labels.legacy_reason      IS 'reason column of discarded.rds (exact_match, path_rule, special_rule or NA).';
COMMENT ON COLUMN cleaning.exclusion_labels.legacy_deleted_at  IS 'deleted_at column of discarded.rds.';
COMMENT ON COLUMN cleaning.exclusion_labels.lifted_at          IS 'When the label stopped applying (a rule fix); NULL = active.';
COMMENT ON COLUMN cleaning.exclusion_labels.lifted_by_run_id   IS 'Run that lifted it.';
COMMENT ON COLUMN cleaning.exclusion_labels.lift_reason        IS 'Why it was lifted.';
COMMENT ON COLUMN cleaning.exclusion_labels.created_at         IS 'When the row reached the database.';
COMMENT ON COLUMN cleaning.exclusion_labels.updated_at         IS 'When the row was last changed.';

CREATE TRIGGER exclusion_labels_set_updated_at BEFORE UPDATE ON cleaning.exclusion_labels
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();

-- ---------------------------------------------------------------------------
-- cleaning.article_labels
-- ---------------------------------------------------------------------------
CREATE TABLE cleaning.article_labels (
  label_id           bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  article_id         bigint NOT NULL REFERENCES articles.articles,
  label              text NOT NULL,
  related_article_id bigint REFERENCES articles.articles,
  method_version     text NOT NULL,
  run_id             bigint NOT NULL REFERENCES ops.runs,
  labeled_at         timestamptz NOT NULL,
  details            jsonb,
  lifted_at          timestamptz,
  lifted_by_run_id   bigint REFERENCES ops.runs,
  created_at         timestamptz NOT NULL DEFAULT now(),
  updated_at         timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT article_labels_label_valid CHECK (label IN ('duplicate_text')),
  CONSTRAINT article_labels_duplicate_needs_original CHECK (label <> 'duplicate_text' OR related_article_id IS NOT NULL),
  CONSTRAINT article_labels_not_self CHECK (related_article_id IS NULL OR related_article_id <> article_id),
  CONSTRAINT article_labels_lift_together CHECK ((lifted_at IS NULL) = (lifted_by_run_id IS NULL)),
  UNIQUE (article_id, label, method_version)
);
CREATE INDEX article_labels_active_idx ON cleaning.article_labels (article_id) WHERE lifted_at IS NULL;
COMMENT ON TABLE  cleaning.article_labels IS 'Labels that a cleaning method puts on an article (CLEAN-2). For now: duplicate_text, an article whose text is identical to an earlier article under another URL. New labels come with a migration.';
COMMENT ON COLUMN cleaning.article_labels.label_id           IS 'Database id.';
COMMENT ON COLUMN cleaning.article_labels.article_id         IS 'Article labelled.';
COMMENT ON COLUMN cleaning.article_labels.label              IS 'duplicate_text.';
COMMENT ON COLUMN cleaning.article_labels.related_article_id IS 'For duplicate_text: the earlier article it duplicates.';
COMMENT ON COLUMN cleaning.article_labels.method_version     IS 'Method that produced the label, e.g. exact_text_sha256_v1.';
COMMENT ON COLUMN cleaning.article_labels.run_id             IS 'Cleaning run.';
COMMENT ON COLUMN cleaning.article_labels.labeled_at         IS 'When the label was set.';
COMMENT ON COLUMN cleaning.article_labels.details            IS 'Extra data as JSON.';
COMMENT ON COLUMN cleaning.article_labels.lifted_at          IS 'When the label stopped applying; NULL = active.';
COMMENT ON COLUMN cleaning.article_labels.lifted_by_run_id   IS 'Run that lifted it.';
COMMENT ON COLUMN cleaning.article_labels.created_at         IS 'When the row reached the database.';
COMMENT ON COLUMN cleaning.article_labels.updated_at         IS 'When the row was last changed.';

CREATE TRIGGER article_labels_set_updated_at BEFORE UPDATE ON cleaning.article_labels
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();
