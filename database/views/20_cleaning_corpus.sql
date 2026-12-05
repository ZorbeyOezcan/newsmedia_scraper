-- =============================================================================
-- 20_cleaning_corpus.sql: the analysable corpus and window membership
-- =============================================================================
-- Repeatable view file. Window membership (in_window, G-08) is computed here
-- from articles.published_date_berlin, never stored, so it cannot drift.
-- =============================================================================

DROP VIEW IF EXISTS cleaning.article_windows CASCADE;
DROP VIEW IF EXISTS cleaning.corpus CASCADE;
DROP VIEW IF EXISTS cleaning.active_exclusions CASCADE;

CREATE VIEW cleaning.active_exclusions AS
SELECT e.label_id, e.link_id, l.url, l.outlet_id, e.rule_kind, e.rule_key, e.rule_version_id,
       e.run_id, e.labeled_at, e.legacy_source_file, e.legacy_reason
FROM cleaning.exclusion_labels e
JOIN links.links l ON l.link_id = e.link_id
WHERE e.lifted_at IS NULL;
COMMENT ON VIEW cleaning.active_exclusions IS
  'Exclusion labels that currently apply (not lifted), with the URL. A link with at least one is out of the queue and out of the corpus.';

CREATE VIEW cleaning.corpus AS
SELECT a.article_id,
       a.link_id,
       l.url,
       o.outlet_id,
       o.domain,
       a.run_id,
       a.accessed_at,
       a.published_at,
       a.published_date_berlin,
       a.headline,
       a.author,
       a.text,
       a.paywall,
       a.paywall_source,
       a.text_bytes,
       a.text_sha256,
       a.source,
       EXISTS (SELECT 1 FROM cleaning.article_labels al
               WHERE al.article_id = a.article_id AND al.label = 'duplicate_text'
                 AND al.lifted_at IS NULL) AS is_duplicate_text
FROM articles.articles a
JOIN links.links l    ON l.link_id = a.link_id
JOIN config.outlets o ON o.outlet_id = l.outlet_id
WHERE a.is_current
  AND NOT EXISTS (SELECT 1 FROM cleaning.exclusion_labels e
                  WHERE e.link_id = a.link_id AND e.lifted_at IS NULL);
COMMENT ON VIEW cleaning.corpus IS
  'The analysable corpus: the current version of every article whose link has no active exclusion label. Paywalled teasers are included (paywall = TRUE); filter on paywall and published_date_berlin as needed. Never shown publicly (no republishing, CLAUDE.md section 1).';

CREATE VIEW cleaning.article_windows AS
SELECT DISTINCT
       a.article_id,
       r.run_id AS links_run_id,
       r.window_from,
       r.window_to,
       a.published_date_berlin BETWEEN r.window_from AND r.window_to AS in_window
FROM articles.articles a
JOIN links.link_sightings s ON s.link_id = a.link_id
JOIN ops.runs r             ON r.run_id = s.run_id
WHERE a.is_current
  AND r.kind = 'links'
  AND r.window_from IS NOT NULL;
COMMENT ON VIEW cleaning.article_windows IS
  'For every current article and every links run (date window) whose sitemaps listed it: whether its publication date lies inside that window (in_window, G-08, CLEAN-2). Undated sitemap entries bring out-of-window articles (thesis: 13,548 rows, e.g. t3n.de).';

REVOKE INSERT, UPDATE, DELETE ON cleaning.active_exclusions, cleaning.corpus, cleaning.article_windows FROM newsmedia_writer;
