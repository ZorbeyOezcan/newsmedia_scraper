-- =============================================================================
-- 005_articles.sql: stage 2, the content (pipeline/2_articles)
-- =============================================================================
-- Decision 2026-12-05: every scraped version of an article is kept; exactly
-- one version per link is current. Nothing is overwritten: content columns
-- are immutable (guard in 007_guards.sql).
-- =============================================================================

-- ---------------------------------------------------------------------------
-- articles.articles
-- ---------------------------------------------------------------------------
CREATE TABLE articles.articles (
  article_id              bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  link_id                 bigint NOT NULL REFERENCES links.links,
  run_id                  bigint NOT NULL REFERENCES ops.runs,
  request_id              bigint UNIQUE REFERENCES ops.requests,
  accessed_at             timestamptz NOT NULL,
  published_at            timestamptz NOT NULL,
  published_date_berlin   date GENERATED ALWAYS AS ((published_at AT TIME ZONE 'Europe/Berlin')::date) STORED,
  headline                text,
  author                  text,
  text                    text NOT NULL,
  paywall                 boolean,
  paywall_source          text NOT NULL,
  text_bytes              integer GENERATED ALWAYS AS (octet_length(text)) STORED,
  text_sha256             text GENERATED ALWAYS AS (public.sha256_hex(text)) STORED,
  parser_version_id       bigint REFERENCES config.rule_versions,
  paywall_rule_version_id bigint REFERENCES config.rule_versions,
  source                  text NOT NULL,
  is_current              boolean NOT NULL DEFAULT true,
  legacy_id               integer,
  legacy_row              integer,
  created_at              timestamptz NOT NULL DEFAULT now(),
  UNIQUE (link_id, run_id),
  -- The old routing rule (A-30): a page becomes an article only with a date and a text.
  CONSTRAINT articles_text_not_empty CHECK (btrim(text) <> ''),
  -- Empty strings were turned into NA by the old parser (A-28); keep that.
  CONSTRAINT articles_headline_not_empty CHECK (headline IS NULL OR btrim(headline) <> ''),
  CONSTRAINT articles_author_not_empty CHECK (author IS NULL OR btrim(author) <> ''),
  CONSTRAINT articles_paywall_source_valid CHECK (paywall_source IN ('rule', 'assumed_false_paperboy', 'import')),
  CONSTRAINT articles_assumed_false CHECK (paywall_source <> 'assumed_false_paperboy' OR paywall IS FALSE),
  CONSTRAINT articles_source_valid CHECK (source IN ('scraper', 'offline_reparse', 'paperboy_fallback', 'thesis_import')),
  CONSTRAINT articles_scraper_has_request CHECK (source <> 'scraper' OR request_id IS NOT NULL)
);
-- Exactly one current version per link at most (the old final_data de-duplication by URL, A-38).
CREATE UNIQUE INDEX articles_one_current_per_link ON articles.articles (link_id) WHERE is_current;
CREATE INDEX articles_link_idx ON articles.articles (link_id);
CREATE INDEX articles_run_idx ON articles.articles (run_id);
CREATE INDEX articles_published_idx ON articles.articles (published_date_berlin);
CREATE INDEX articles_text_sha256_idx ON articles.articles (text_sha256);
COMMENT ON TABLE  articles.articles IS 'One row per scraped version of an article (old final_data.rds). Every version is kept; exactly one per link is current (unique index), so the corpus has no duplicate URLs (the thesis file had 38). Content never changes after insert (guard in 007): a re-scrape or a re-parse is a new version. Paywalled teasers are kept with paywall = TRUE (A-30).';
COMMENT ON COLUMN articles.articles.article_id              IS 'Database id.';
COMMENT ON COLUMN articles.articles.link_id                 IS 'Link (URL) of the article.';
COMMENT ON COLUMN articles.articles.run_id                  IS 'Run that produced this version.';
COMMENT ON COLUMN articles.articles.request_id              IS 'Request whose response was parsed (NULL only for imports without a log row and for some fallbacks).';
COMMENT ON COLUMN articles.articles.accessed_at             IS 'Time of access (old timestamp_scraped): when the page was requested.';
COMMENT ON COLUMN articles.articles.published_at            IS 'Publication time parsed from the page (old date_time).';
COMMENT ON COLUMN articles.articles.published_date_berlin   IS 'Publication date in Europe/Berlin; window membership (in_window) is computed from it, never stored (G-08). Generated.';
COMMENT ON COLUMN articles.articles.headline                IS 'Headline (NULL if not found).';
COMMENT ON COLUMN articles.articles.author                  IS 'Author (NULL if not found).';
COMMENT ON COLUMN articles.articles.text                    IS 'Article text, or the free teaser if paywalled. Never empty.';
COMMENT ON COLUMN articles.articles.paywall                 IS 'TRUE = paywalled teaser, FALSE = full text, NULL = unknown.';
COMMENT ON COLUMN articles.articles.paywall_source          IS 'rule (paywall rules of config/rules/), assumed_false_paperboy (old 14_try_paperboy.R set FALSE for every row, Q-38), import (thesis value).';
COMMENT ON COLUMN articles.articles.text_bytes              IS 'Length of the text in bytes. Generated.';
COMMENT ON COLUMN articles.articles.text_sha256             IS 'sha256 of the text, for finding identical texts under different URLs. Generated.';
COMMENT ON COLUMN articles.articles.parser_version_id       IS 'Exact parser version that produced the fields (NULL for thesis imports: the parsers changed during the thesis scraping).';
COMMENT ON COLUMN articles.articles.paywall_rule_version_id IS 'Exact paywall rule version used.';
COMMENT ON COLUMN articles.articles.source                  IS 'scraper (normal run), offline_reparse (parser fix applied to stored HTML), paperboy_fallback, thesis_import.';
COMMENT ON COLUMN articles.articles.is_current              IS 'True for the one version per link that the corpus uses.';
COMMENT ON COLUMN articles.articles.legacy_id               IS 'id in the thesis final_data.rds (= the old input id).';
COMMENT ON COLUMN articles.articles.legacy_row              IS 'Row number in the thesis file (or in discarded.rds), for traceability.';
COMMENT ON COLUMN articles.articles.created_at              IS 'When the row reached the database.';

-- ---------------------------------------------------------------------------
-- articles.parse_failures
-- ---------------------------------------------------------------------------
CREATE TABLE articles.parse_failures (
  failure_id          bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  link_id             bigint NOT NULL REFERENCES links.links,
  run_id              bigint NOT NULL REFERENCES ops.runs,
  request_id          bigint UNIQUE REFERENCES ops.requests,
  reason              text NOT NULL,
  published_at        timestamptz,
  headline            text,
  author              text,
  text                text,
  paywall             boolean,
  missing_fields      text[] GENERATED ALWAYS AS (array_remove(ARRAY[
                        CASE WHEN published_at IS NULL THEN 'published_at' END,
                        CASE WHEN headline     IS NULL THEN 'headline' END,
                        CASE WHEN author       IS NULL THEN 'author' END,
                        CASE WHEN text         IS NULL THEN 'text' END], NULL)) STORED,
  html_file_id        bigint NOT NULL REFERENCES ops.raw_files,
  parser_version_id   bigint REFERENCES config.rule_versions,
  resolved_article_id bigint REFERENCES articles.articles,
  resolved_at         timestamptz,
  legacy_source_file  text,
  created_at          timestamptz NOT NULL DEFAULT now(),
  updated_at          timestamptz NOT NULL DEFAULT now(),
  UNIQUE (link_id, run_id),
  CONSTRAINT parse_failures_reason_valid CHECK (reason IN ('parsing_failed_no_paywall', 'raw_fetch_unparsed')),
  -- With both a date and a text it would have been an article (routing rule A-30).
  CONSTRAINT parse_failures_really_failed CHECK (published_at IS NULL OR text IS NULL),
  -- Paywalled or unknown pages with missing fields go to error, not here (A-30).
  CONSTRAINT parse_failures_not_paywalled CHECK (reason <> 'parsing_failed_no_paywall' OR paywall IS FALSE),
  CONSTRAINT parse_failures_resolved_together CHECK ((resolved_article_id IS NULL) = (resolved_at IS NULL)),
  CONSTRAINT parse_failures_text_not_empty CHECK (text IS NULL OR btrim(text) <> '')
);
CREATE INDEX parse_failures_link_idx ON articles.parse_failures (link_id);
CREATE INDEX parse_failures_open_idx ON articles.parse_failures (link_id) WHERE resolved_article_id IS NULL;
COMMENT ON TABLE  articles.parse_failures IS 'One row per fetched page whose parser found no date or no text while the page was not paywalled (old parse_error.rds and <domain>_parse_error.rds, A-39). The full HTML is always kept as a file (A-32), so parsers can be repaired offline without new requests; a successful re-parse sets resolved_article_id (old fill_results, A-48).';
COMMENT ON COLUMN articles.parse_failures.failure_id          IS 'Database id.';
COMMENT ON COLUMN articles.parse_failures.link_id             IS 'Link of the page.';
COMMENT ON COLUMN articles.parse_failures.run_id              IS 'Run that fetched it.';
COMMENT ON COLUMN articles.parse_failures.request_id          IS 'Request whose response failed to parse.';
COMMENT ON COLUMN articles.parse_failures.reason              IS 'parsing_failed_no_paywall (parser found no date or text on a free page); raw_fetch_unparsed (page stored by a raw-HTML debug run without parsing, old 15_scrape_raw.R, A-49). A later decision may add no_parser_rule (Q-28).';
COMMENT ON COLUMN articles.parse_failures.published_at        IS 'Publication time, if the parser found one.';
COMMENT ON COLUMN articles.parse_failures.headline            IS 'Headline, if found.';
COMMENT ON COLUMN articles.parse_failures.author              IS 'Author, if found.';
COMMENT ON COLUMN articles.parse_failures.text                IS 'Text, if found.';
COMMENT ON COLUMN articles.parse_failures.paywall             IS 'FALSE for parsing_failed_no_paywall (only free pages become parse failures); NULL for raw_fetch_unparsed.';
COMMENT ON COLUMN articles.parse_failures.missing_fields      IS 'Fields the parser did not find (old analyze_parse_error). Generated.';
COMMENT ON COLUMN articles.parse_failures.html_file_id        IS 'Stored HTML of the page (required, A-32).';
COMMENT ON COLUMN articles.parse_failures.parser_version_id   IS 'Parser version that failed.';
COMMENT ON COLUMN articles.parse_failures.resolved_article_id IS 'Article created from the stored HTML by a later parser fix.';
COMMENT ON COLUMN articles.parse_failures.resolved_at         IS 'When it was resolved.';
COMMENT ON COLUMN articles.parse_failures.legacy_source_file  IS 'Thesis file the row came from (e.g. businessinsider.de_parse_error.rds).';
COMMENT ON COLUMN articles.parse_failures.created_at          IS 'When the row reached the database.';
COMMENT ON COLUMN articles.parse_failures.updated_at          IS 'When the row was last changed.';

CREATE TRIGGER parse_failures_set_updated_at BEFORE UPDATE ON articles.parse_failures
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();
