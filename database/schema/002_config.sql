-- =============================================================================
-- 002_config.sql: copy of the hand-written rules in git config/
-- =============================================================================
-- These tables mirror files in git (config/outlets.yaml, user agents, rule
-- files). core/ syncs them (upsert) at the start of every job; nobody edits
-- them in the database. Rows are never deleted: an outlet that is dropped
-- from scraping gets status 'removed' and keeps its history.
-- =============================================================================

-- ---------------------------------------------------------------------------
-- config.outlets
-- ---------------------------------------------------------------------------
CREATE TABLE config.outlets (
  outlet_id       bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  domain          text NOT NULL UNIQUE,
  clean_name      text GENERATED ALWAYS AS (split_part(domain, '.', 1)) STORED UNIQUE,
  paperboy_file   text,
  homepage_url    text,
  status          text NOT NULL DEFAULT 'active',
  status_reason   text,
  scrape_links    boolean NOT NULL DEFAULT true,
  scrape_articles boolean NOT NULL DEFAULT true,
  in_thesis       boolean NOT NULL DEFAULT false,
  source          text,
  notes           text,
  synced_at       timestamptz NOT NULL DEFAULT now(),
  created_at      timestamptz NOT NULL DEFAULT now(),
  updated_at      timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT outlets_domain_format CHECK (
    domain = lower(domain) AND domain !~ '^www[.]' AND domain ~ '^[a-z0-9-]+([.][a-z0-9-]+)+$'),
  CONSTRAINT outlets_status_valid CHECK (status IN ('active', 'paused', 'removed', 'excluded')),
  CONSTRAINT outlets_reason_unless_active CHECK (status = 'active' OR status_reason IS NOT NULL),
  CONSTRAINT outlets_only_active_scraped CHECK (status = 'active' OR NOT (scrape_links OR scrape_articles)),
  CONSTRAINT outlets_homepage_url CHECK (homepage_url IS NULL OR public.is_http_url(homepage_url)),
  CONSTRAINT outlets_paperboy_file CHECK (paperboy_file IS NULL OR paperboy_file ~ '^deliver_[A-Za-z0-9_-]+[.]R$')
);
COMMENT ON TABLE  config.outlets IS 'One row per news outlet ever considered (copy of config/outlets.yaml). The key everywhere is the full domain with TLD; the clean name is only for parser and paywall rule lookup (CLAUDE.md section 7). Old sources: paperboy README list (L-01), Phase 1 CSV, header_params.rds, the dynamic-site exclusions (L-07).';
COMMENT ON COLUMN config.outlets.outlet_id       IS 'Database id of the outlet.';
COMMENT ON COLUMN config.outlets.domain          IS 'Full domain with TLD, lower case, without www, e.g. spiegel.de, faz.net. Unique.';
COMMENT ON COLUMN config.outlets.clean_name      IS 'Text before the first dot of the domain (spiegel, rp-online, n-tv, faz): key of the parser and paywall rules. Generated, unique.';
COMMENT ON COLUMN config.outlets.paperboy_file   IS 'paperboy parser script the parser was derived from, e.g. deliver_spiegel_de.R (explicit mapping, D-06: faz.net, n-tv.de, augsburger-allgemeine.de are special cases).';
COMMENT ON COLUMN config.outlets.homepage_url    IS 'Homepage after redirects; used as same-site referer on a session''s first request (old header_params same_site_referer, A-05).';
COMMENT ON COLUMN config.outlets.status          IS 'active = scraped; paused = temporarily not scraped; removed = dropped after scraping (e.g. faz.net, freiepresse.de: all paywalled); excluded = never scraped (e.g. JavaScript-driven sites, L-07).';
COMMENT ON COLUMN config.outlets.status_reason   IS 'Why the outlet is not active (required unless active).';
COMMENT ON COLUMN config.outlets.scrape_links    IS 'Whether the links job collects this outlet''s sitemaps. Only active outlets may be scraped.';
COMMENT ON COLUMN config.outlets.scrape_articles IS 'Whether the articles job fetches this outlet''s links. Only active outlets may be scraped.';
COMMENT ON COLUMN config.outlets.in_thesis       IS 'True for the outlets of the thesis corpus (2025-01-01 to 2025-02-23).';
COMMENT ON COLUMN config.outlets.source          IS 'Where the outlet entry came from, e.g. paperboy_readme, manual.';
COMMENT ON COLUMN config.outlets.notes           IS 'Free notes from config/outlets.yaml.';
COMMENT ON COLUMN config.outlets.synced_at       IS 'When this row was last synced from git config/.';
COMMENT ON COLUMN config.outlets.created_at      IS 'When the row was first created.';
COMMENT ON COLUMN config.outlets.updated_at      IS 'When the row was last changed.';

CREATE TRIGGER outlets_set_updated_at BEFORE UPDATE ON config.outlets
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();

-- ---------------------------------------------------------------------------
-- config.sitemaps
-- ---------------------------------------------------------------------------
CREATE TABLE config.sitemaps (
  sitemap_id            bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  outlet_id             bigint NOT NULL REFERENCES config.outlets,
  url                   text NOT NULL UNIQUE,
  status                text NOT NULL DEFAULT 'active',
  status_reason         text,
  source                text NOT NULL,
  legacy_layer_1_url_id integer,
  notes                 text,
  synced_at             timestamptz NOT NULL DEFAULT now(),
  created_at            timestamptz NOT NULL DEFAULT now(),
  updated_at            timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT sitemaps_url CHECK (public.is_http_url(url)),
  CONSTRAINT sitemaps_status_valid CHECK (status IN ('active', 'excluded')),
  CONSTRAINT sitemaps_reason_if_excluded CHECK (status = 'active' OR status_reason IS NOT NULL),
  CONSTRAINT sitemaps_source_valid CHECK (source IN ('robots', 'fallback_path', 'manual'))
);
CREATE INDEX sitemaps_outlet_idx ON config.sitemaps (outlet_id);
COMMENT ON TABLE  config.sitemaps IS 'One row per top-level ("layer 1") sitemap of an outlet (copy of config/outlets.yaml). Thesis: 163 active sitemaps of 64 domains (sitemap_scraper_clean_sitemaps.csv) plus the manually excluded ones with their reason (L-07, L-08).';
COMMENT ON COLUMN config.sitemaps.sitemap_id            IS 'Database id of the sitemap; stable across runs (replaces the renumbered layer_1_url_id, Q-15).';
COMMENT ON COLUMN config.sitemaps.outlet_id             IS 'Outlet the sitemap belongs to.';
COMMENT ON COLUMN config.sitemaps.url                   IS 'URL of the top-level sitemap (sitemapindex or urlset).';
COMMENT ON COLUMN config.sitemaps.status                IS 'active = crawled by the links job; excluded = known and deliberately not crawled.';
COMMENT ON COLUMN config.sitemaps.status_reason         IS 'Why it is excluded, e.g. "deleted articles (tag24)", "finance tickers", "topic index" (required if excluded).';
COMMENT ON COLUMN config.sitemaps.source                IS 'How the sitemap was found: robots (declared in robots.txt), fallback_path (one of the 42 typical paths, L-05), manual.';
COMMENT ON COLUMN config.sitemaps.legacy_layer_1_url_id IS 'layer_1_url_id in the thesis Phase 1 CSV (traceability only; not stable, Q-15).';
COMMENT ON COLUMN config.sitemaps.notes                 IS 'Free notes from config/.';
COMMENT ON COLUMN config.sitemaps.synced_at             IS 'When this row was last synced from git config/.';
COMMENT ON COLUMN config.sitemaps.created_at            IS 'When the row was first created.';
COMMENT ON COLUMN config.sitemaps.updated_at            IS 'When the row was last changed.';

CREATE TRIGGER sitemaps_set_updated_at BEFORE UPDATE ON config.sitemaps
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();

-- ---------------------------------------------------------------------------
-- config.user_agents
-- ---------------------------------------------------------------------------
CREATE TABLE config.user_agents (
  user_agent_id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  pool          text NOT NULL,
  pool_index    integer NOT NULL,
  user_agent    text NOT NULL,
  os            text,
  browser       text,
  is_mobile     boolean,
  active        boolean NOT NULL DEFAULT true,
  synced_at     timestamptz NOT NULL DEFAULT now(),
  created_at    timestamptz NOT NULL DEFAULT now(),
  updated_at    timestamptz NOT NULL DEFAULT now(),
  CONSTRAINT user_agents_pool_valid CHECK (pool IN ('articles', 'links', 'links_retry')),
  CONSTRAINT user_agents_pool_index CHECK (pool_index >= 1),
  CONSTRAINT user_agents_browser_valid CHECK (browser IS NULL OR browser IN ('chrome', 'firefox', 'safari', 'edge')),
  CONSTRAINT user_agents_not_empty CHECK (btrim(user_agent) <> ''),
  UNIQUE (pool, pool_index),
  UNIQUE (pool, user_agent)
);
COMMENT ON TABLE  config.user_agents IS 'Every user agent the scraper may send (copy of git config/). Pools: articles = the 100 generated browser UAs of old 01_init.R (A-04, unique by construction); links = the 5 fixed UAs of Phase 2; links_retry = the 5 different UAs of the Phase 2 retry pass (L-21).';
COMMENT ON COLUMN config.user_agents.user_agent_id IS 'Database id; requests and sessions point here.';
COMMENT ON COLUMN config.user_agents.pool          IS 'Which pool the UA belongs to: articles, links, links_retry.';
COMMENT ON COLUMN config.user_agents.pool_index    IS 'Position in the pool = the old user_agent_id (1-100 for articles, 1-5 for links), kept for comparability with the old logs.';
COMMENT ON COLUMN config.user_agents.user_agent    IS 'The full User-Agent header value.';
COMMENT ON COLUMN config.user_agents.os            IS 'Operating system the UA claims (windows, macos, iphone, android, ipad, linux).';
COMMENT ON COLUMN config.user_agents.browser       IS 'Browser family the UA claims; decides the matching Accept headers (A-10).';
COMMENT ON COLUMN config.user_agents.is_mobile     IS 'True for mobile UAs (Mobile/Android/iPhone/iPad).';
COMMENT ON COLUMN config.user_agents.active        IS 'False if the UA is no longer used (kept for old requests).';
COMMENT ON COLUMN config.user_agents.synced_at     IS 'When this row was last synced from git config/.';
COMMENT ON COLUMN config.user_agents.created_at    IS 'When the row was first created.';
COMMENT ON COLUMN config.user_agents.updated_at    IS 'When the row was last changed.';

CREATE TRIGGER user_agents_set_updated_at BEFORE UPDATE ON config.user_agents
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();

-- ---------------------------------------------------------------------------
-- config.rule_versions
-- ---------------------------------------------------------------------------
CREATE TABLE config.rule_versions (
  rule_version_id bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  kind            text NOT NULL,
  outlet_id       bigint REFERENCES config.outlets,
  path            text NOT NULL,
  sha256          text NOT NULL,
  git_commit      text,
  registered_at   timestamptz NOT NULL DEFAULT now(),
  notes           text,
  CONSTRAINT rule_versions_kind_valid CHECK (kind IN (
    'parser', 'paywall', 'bot_detection', 'exclusions', 'outlets', 'settings',
    'header_profiles', 'user_agents', 'legacy')),
  CONSTRAINT rule_versions_sha256 CHECK (public.is_sha256(sha256)),
  CONSTRAINT rule_versions_git_commit CHECK (git_commit IS NULL OR git_commit ~ '^[0-9a-f]{40}$'),
  CONSTRAINT rule_versions_parser_has_outlet CHECK (kind <> 'parser' OR outlet_id IS NOT NULL),
  UNIQUE (path, sha256)
);
CREATE INDEX rule_versions_outlet_idx ON config.rule_versions (outlet_id);
COMMENT ON TABLE  config.rule_versions IS 'One row per version of a rule file that a run used (registered at job start). Articles, parse failures and cleaning labels point here, so every row says exactly which parser or rule produced it (A-52; comparability for ART-6/ART-7, CLEAN-3).';
COMMENT ON COLUMN config.rule_versions.rule_version_id IS 'Database id of this rule version.';
COMMENT ON COLUMN config.rule_versions.kind            IS 'parser, paywall, bot_detection, exclusions, outlets, settings, header_profiles, user_agents; legacy = a rule from the thesis RDS files.';
COMMENT ON COLUMN config.rule_versions.outlet_id       IS 'Outlet for per-outlet rules (always set for parsers).';
COMMENT ON COLUMN config.rule_versions.path            IS 'File path relative to the project root (e.g. config/parsers/spiegel.R), or legacy:<file>#<key> for thesis rules.';
COMMENT ON COLUMN config.rule_versions.sha256          IS 'sha256 of the file content: the version.';
COMMENT ON COLUMN config.rule_versions.git_commit      IS 'Git commit the file was read from (NULL if unknown).';
COMMENT ON COLUMN config.rule_versions.registered_at   IS 'When this version was first used.';
COMMENT ON COLUMN config.rule_versions.notes           IS 'Free notes.';
