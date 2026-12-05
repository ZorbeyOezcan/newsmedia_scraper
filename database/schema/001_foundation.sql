-- =============================================================================
-- 001_foundation.sql: schemas, permissions and shared helper functions
-- =============================================================================
-- One schema per part of the project (database/database_settings.md, section 5):
--   config     copy of the hand-written rules in git config/ (synced, never edited here)
--   links      stage 1: every URL found in sitemaps, and how it was found
--   articles   stage 2: scraped articles and parse failures
--   cleaning   stage 3: labels on links and articles (never deletes)
--   ops        operations: runs, requests, identities, sessions, blocks, alerts, files
--   dashboard  views only, read by the dashboard
-- Logins (created by database/admin/bootstrap.sql):
--   newsmedia_owner  owns everything; migrations and deliberate tools
--   newsmedia_writer jobs: SELECT, INSERT, UPDATE; never DELETE or TRUNCATE
--   newsmedia_reader dashboard: SELECT only
-- Applied by tools/db_migrate.R as newsmedia_owner, in one transaction.
-- =============================================================================

CREATE SCHEMA config;
CREATE SCHEMA links;
CREATE SCHEMA articles;
CREATE SCHEMA cleaning;
CREATE SCHEMA ops;
CREATE SCHEMA dashboard;

COMMENT ON SCHEMA config    IS 'Copy of the hand-written rules in git config/ (outlets, sitemaps, user agents, rule-file versions). Synced at every job start; never edit in the database.';
COMMENT ON SCHEMA links     IS 'Stage 1 (pipeline/1_links): every URL ever found in a sitemap, where and when it was seen, and the sitemap tree each crawl walked.';
COMMENT ON SCHEMA articles  IS 'Stage 2 (pipeline/2_articles): scraped articles (every version, one current per link) and parse failures with a pointer to their HTML.';
COMMENT ON SCHEMA cleaning  IS 'Stage 3 (pipeline/3_cleaning): exclusion labels on links and labels on articles. Cleaning labels rows and never deletes them.';
COMMENT ON SCHEMA ops       IS 'Operations of every stage: runs, chunks, HTTP requests, VPN identities and checks, sessions, blocks, alerts, pointers to raw files, upload ledger, guard overrides.';
COMMENT ON SCHEMA dashboard IS 'Views only: what the dashboard and the alerts read (queues, runs, integrity checks, codebook, sizes).';

-- ---------------------------------------------------------------------------
-- Permissions
-- ---------------------------------------------------------------------------
-- Reader: may look at everything (public keeps its default USAGE for all).
GRANT USAGE ON SCHEMA config, links, articles, cleaning, ops, dashboard TO newsmedia_reader;
ALTER DEFAULT PRIVILEGES FOR ROLE newsmedia_owner IN SCHEMA public, config, links, articles, cleaning, ops, dashboard
  GRANT SELECT ON TABLES TO newsmedia_reader;
GRANT SELECT ON ALL TABLES IN SCHEMA public TO newsmedia_reader;

-- Writer: may read, add and change rows in the data schemas, but never delete
-- or empty them (old rule A-44: core files are only ever added to). The
-- dashboard schema and the bookkeeping in public stay read-only for it.
GRANT USAGE ON SCHEMA config, links, articles, cleaning, ops, dashboard TO newsmedia_writer;
ALTER DEFAULT PRIVILEGES FOR ROLE newsmedia_owner IN SCHEMA config, links, articles, cleaning, ops
  GRANT SELECT, INSERT, UPDATE ON TABLES TO newsmedia_writer;
ALTER DEFAULT PRIVILEGES FOR ROLE newsmedia_owner IN SCHEMA config, links, articles, cleaning, ops
  GRANT USAGE ON SEQUENCES TO newsmedia_writer;
ALTER DEFAULT PRIVILEGES FOR ROLE newsmedia_owner IN SCHEMA public, dashboard
  GRANT SELECT ON TABLES TO newsmedia_writer;
GRANT SELECT ON ALL TABLES IN SCHEMA public TO newsmedia_writer;

-- ---------------------------------------------------------------------------
-- Shared helper functions (used by constraints and triggers in later files)
-- ---------------------------------------------------------------------------

-- Keeps updated_at current on every UPDATE.
CREATE FUNCTION public.set_updated_at() RETURNS trigger
LANGUAGE plpgsql AS $$
BEGIN
  NEW.updated_at := now();
  RETURN NEW;
END;
$$;
COMMENT ON FUNCTION public.set_updated_at() IS
  'Trigger: sets updated_at to now() on every UPDATE.';

-- sha256 of a text as lower-case hex. Declared IMMUTABLE so it can feed a
-- generated column: safe because the database encoding is fixed to UTF8.
CREATE FUNCTION public.sha256_hex(t text) RETURNS text
LANGUAGE sql IMMUTABLE STRICT PARALLEL SAFE AS $$
  SELECT encode(sha256(convert_to(t, 'UTF8')), 'hex')
$$;
COMMENT ON FUNCTION public.sha256_hex(text) IS
  'sha256 of a UTF-8 text as 64 lower-case hex characters (used for text_sha256 and file checksums).';

-- True if a text is a 64-character lower-case hex sha256.
CREATE FUNCTION public.is_sha256(t text) RETURNS boolean
LANGUAGE sql IMMUTABLE STRICT PARALLEL SAFE AS $$
  SELECT t ~ '^[0-9a-f]{64}$'
$$;
COMMENT ON FUNCTION public.is_sha256(text) IS
  'True if the text is a sha256 in lower-case hex (64 characters).';

-- True if a text looks like an absolute http(s) URL without whitespace.
CREATE FUNCTION public.is_http_url(t text) RETURNS boolean
LANGUAGE sql IMMUTABLE STRICT PARALLEL SAFE AS $$
  SELECT t ~ '^https?://[^/\s]+' AND t !~ '\s'
$$;
COMMENT ON FUNCTION public.is_http_url(text) IS
  'True if the text is an absolute http:// or https:// URL with a host and no whitespace.';
