-- =============================================================================
-- 008_outlet_registry_and_parsers.sql: every outlet, its scrapability, profile
-- and parsing rule; results of the parser robustness check
-- =============================================================================
-- Zorbey, 2026-12-05: config.outlets lists every outlet paperboy has a parser
-- for (not only the thesis outlets), with a fixed marker whether it is
-- available for scraping (from the Phase 1 check, data/get_links_data/
-- 01_sitemap_scraper_data/p1_excluded_sitemaps.csv) and, if not, why; whether
-- it belongs to the thesis; which parsing rule it uses; and the outlet profile
-- (publisher, region, political spectrum, quality). Sources: config/outlets.yaml,
-- config/sitemaps.yaml, config/parsers/ (synced by core/config.R).
-- =============================================================================

-- ---------------------------------------------------------------------------
-- config.outlets: scrapability, thesis note, parser choice, profile
-- ---------------------------------------------------------------------------
ALTER TABLE config.outlets
  ADD COLUMN available_for_scraping boolean NOT NULL DEFAULT false,
  ADD COLUMN unavailable_category   text,
  ADD COLUMN unavailable_reason     text,
  ADD COLUMN availability_source    text,
  ADD COLUMN thesis_note            text,
  ADD COLUMN parser_choice          text NOT NULL DEFAULT 'none',
  ADD COLUMN paperboy_class         text,
  ADD COLUMN paperboy_readme_status text,
  ADD COLUMN publication            text,
  ADD COLUMN publisher              text,
  ADD COLUMN brand_group            text,
  ADD COLUMN editorial_unit         text,
  ADD COLUMN city                   text,
  ADD COLUMN state                  text,
  ADD COLUMN region                 text,
  ADD COLUMN political_spectrum     text,
  ADD COLUMN quality                text,
  ADD COLUMN profile_source         text,
  ADD CONSTRAINT outlets_unavailable_category_valid CHECK (unavailable_category IS NULL OR unavailable_category IN (
    'dynamic_website', 'no_sitemap_found', 'sitemap_not_downloadable', 'not_checked', 'no_parser')),
  -- Available means no reason; not available always says why.
  ADD CONSTRAINT outlets_availability_consistent CHECK (
       (available_for_scraping AND unavailable_category IS NULL AND unavailable_reason IS NULL)
    OR (NOT available_for_scraping AND unavailable_category IS NOT NULL AND unavailable_reason IS NOT NULL)),
  ADD CONSTRAINT outlets_active_needs_available CHECK (status <> 'active' OR available_for_scraping),
  ADD CONSTRAINT outlets_parser_choice_valid CHECK (parser_choice IN ('thesis_2025', 'paperboy', 'custom', 'none')),
  ADD CONSTRAINT outlets_active_needs_parser CHECK (status <> 'active' OR parser_choice <> 'none'),
  ADD CONSTRAINT outlets_paperboy_choice_needs_class CHECK (parser_choice <> 'paperboy' OR paperboy_class IS NOT NULL),
  ADD CONSTRAINT outlets_paperboy_class_format CHECK (paperboy_class IS NULL OR paperboy_class ~ '^[a-z0-9_]+$'),
  ADD CONSTRAINT outlets_readme_status_format CHECK (paperboy_readme_status IS NULL OR paperboy_readme_status ~ '^[a-z]+$'),
  ADD CONSTRAINT outlets_political_spectrum_valid CHECK (political_spectrum IS NULL OR political_spectrum IN (
    'left', 'center-left', 'center', 'center-right', 'right', 'unclassified')),
  ADD CONSTRAINT outlets_quality_valid CHECK (quality IS NULL OR quality IN (
    'quality', 'tabloid', 'specialized', 'alternative', 'non-journalistic'));

-- The clean name (text before the first dot) is the key of the thesis parser
-- and paywall rule files, so it must be unique among outlets that are or were
-- scraped. Across all paperboy outlets it is not (rtl.de / rtl.nl,
-- watson.de / watson.ch, independent.co.uk / independent.ie); new rules are
-- keyed by the full domain (D-01).
ALTER TABLE config.outlets DROP CONSTRAINT outlets_clean_name_key;
CREATE UNIQUE INDEX outlets_clean_name_unique_if_scraped ON config.outlets (clean_name)
  WHERE status IN ('active', 'paused', 'removed');
COMMENT ON COLUMN config.outlets.clean_name IS 'Text before the first dot of the domain (spiegel, rp-online, n-tv, faz): key of the thesis parser and paywall rule files. Generated; unique among active, paused and removed outlets (not across all outlets: rtl.de / rtl.nl).';

COMMENT ON TABLE config.outlets IS 'One row per news outlet ever considered (copy of config/outlets.yaml): every outlet paperboy has a parser for, the Phase 1 outlets and the thesis outlets. Holds the fixed scrapability marker from the Phase 1 check with its reason, thesis membership, the parsing rule in use and the outlet profile. The key everywhere is the full domain with TLD; the clean name is only for parser and paywall rule lookup (CLAUDE.md section 7).';
COMMENT ON COLUMN config.outlets.status                 IS 'Operational status. active = scraped (needs available_for_scraping and a parser); paused = available but not scraped now (e.g. not a thesis outlet); removed = dropped after scraping (e.g. faz.net, freiepresse.de: all paywalled); excluded = not available for scraping.';
COMMENT ON COLUMN config.outlets.source                 IS 'Where the outlet entry came from: paperboy_readme (listed by paperboy), paperboy_parser (parser file without README entry), phase1 (Phase 1 outlet list).';
COMMENT ON COLUMN config.outlets.paperboy_file          IS 'paperboy parser file in config/parsers/paperboy/deliver/ that defines this outlet''s class (the explicit outlet -> file mapping, D-06).';
COMMENT ON COLUMN config.outlets.available_for_scraping IS 'Fixed marker (Zorbey, 2026-12-05): TRUE if the outlet can be scraped with the sitemap approach, as found by the Phase 1 check of 2025-06-01 (p1_excluded_sitemaps.csv). Does not change.';
COMMENT ON COLUMN config.outlets.unavailable_category   IS 'Why it is not available: dynamic_website (JavaScript-driven, no usable XML sitemaps), no_sitemap_found, sitemap_not_downloadable, not_checked (not part of the Phase 1 check), no_parser (paperboy has none). NULL if available.';
COMMENT ON COLUMN config.outlets.unavailable_reason     IS 'The specific reason in words (required when not available).';
COMMENT ON COLUMN config.outlets.availability_source    IS 'Where the marker comes from, e.g. phase1_2025-06-01 (the Phase 1 check) or not_checked.';
COMMENT ON COLUMN config.outlets.in_thesis              IS 'TRUE for the 45 outlets of the thesis corpus (2025-01-01 to 2025-02-23).';
COMMENT ON COLUMN config.outlets.thesis_note            IS 'Why an available outlet is not (or no longer) in the thesis corpus, e.g. removed in Phase 3, or no links in the thesis window.';
COMMENT ON COLUMN config.outlets.parser_choice          IS 'Parsing rule the articles stage uses: thesis_2025 (config/parsers/thesis_2025/<clean_name>.R, exactly as the thesis), paperboy (the vendored upstream file), custom (config/parsers/custom/<clean_name>.R), none. Switching a thesis outlet away from thesis_2025 is a methodological change (ART-7).';
COMMENT ON COLUMN config.outlets.paperboy_class         IS 'paperboy class of the outlet (domain without www, dots and hyphens as underscores), the name of its parser pb_deliver_paper.<class>.';
COMMENT ON COLUMN config.outlets.paperboy_readme_status IS 'Status of the outlet in paperboy''s list of available scrapers (gold, silver, requested, ...).';
COMMENT ON COLUMN config.outlets.publication            IS 'Profile (domains_overview.csv): name of the publication.';
COMMENT ON COLUMN config.outlets.publisher              IS 'Profile: publishing company.';
COMMENT ON COLUMN config.outlets.brand_group            IS 'Profile: brand or media group.';
COMMENT ON COLUMN config.outlets.editorial_unit         IS 'Profile: editorial unit (newsroom) producing the content.';
COMMENT ON COLUMN config.outlets.city                   IS 'Profile: city of the newsroom.';
COMMENT ON COLUMN config.outlets.state                  IS 'Profile: federal state, or National/Überregional.';
COMMENT ON COLUMN config.outlets.region                 IS 'Profile: region within the state, if any.';
COMMENT ON COLUMN config.outlets.political_spectrum     IS 'Profile: left, center-left, center, center-right, right, unclassified.';
COMMENT ON COLUMN config.outlets.quality                IS 'Profile: quality, tabloid, specialized, alternative, non-journalistic.';
COMMENT ON COLUMN config.outlets.profile_source         IS 'Where the profile came from (file and date).';
COMMENT ON COLUMN config.outlets.synced_at  IS 'When a sync from git config/ (core/config.R) last changed this row.';
COMMENT ON COLUMN config.sitemaps.synced_at IS 'When a sync from git config/ (core/config.R) last changed this row.';

-- ---------------------------------------------------------------------------
-- config.sitemaps: exclusion category; source may be unknown
-- ---------------------------------------------------------------------------
ALTER TABLE config.sitemaps
  ADD COLUMN exclusion_category text,
  DROP CONSTRAINT sitemaps_source_valid,
  ADD CONSTRAINT sitemaps_source_valid CHECK (source IN ('robots', 'fallback_path', 'manual', 'unknown')),
  ADD CONSTRAINT sitemaps_exclusion_category_valid CHECK (exclusion_category IS NULL OR exclusion_category IN (
    'media', 'irrelevant', 'html_not_xml', 'manual', 'download_failed')),
  ADD CONSTRAINT sitemaps_category_if_excluded CHECK ((status = 'excluded') = (exclusion_category IS NOT NULL));
COMMENT ON COLUMN config.sitemaps.source             IS 'How the sitemap was found: robots (declared in robots.txt), fallback_path (one of the 42 typical paths, L-05), manual, unknown (not recorded, Q-01).';
COMMENT ON COLUMN config.sitemaps.exclusion_category IS 'Phase 1 filter that excluded it (L-07): media (images, videos, podcasts), irrelevant (authors, shop, sport, ...), html_not_xml (returned HTML), manual (verified non-article sitemap), download_failed. NULL if active.';

-- ---------------------------------------------------------------------------
-- config.parsers: every parsing rule available for an outlet
-- ---------------------------------------------------------------------------
CREATE TABLE config.parsers (
  parser_id         bigint GENERATED ALWAYS AS IDENTITY PRIMARY KEY,
  outlet_id         bigint NOT NULL REFERENCES config.outlets,
  source            text NOT NULL,
  path              text NOT NULL,
  sha256            text NOT NULL,
  paperboy_class    text,
  upstream_commit   text,
  uses_json         boolean,
  has_complex_logic boolean,
  extra_outputs     text[],
  needs             text[],
  static_issues     text[],
  synced_at         timestamptz NOT NULL DEFAULT now(),
  created_at        timestamptz NOT NULL DEFAULT now(),
  updated_at        timestamptz NOT NULL DEFAULT now(),
  UNIQUE (outlet_id, source),
  CONSTRAINT parsers_source_valid CHECK (source IN ('paperboy', 'thesis_2025', 'custom')),
  CONSTRAINT parsers_path CHECK (path ~ '^config/parsers/' AND path !~ '[.][.]'),
  CONSTRAINT parsers_sha256 CHECK (public.is_sha256(sha256)),
  CONSTRAINT parsers_paperboy_fields CHECK (source <> 'paperboy' OR (paperboy_class IS NOT NULL AND upstream_commit ~ '^[0-9a-f]{40}$'))
);
CREATE INDEX parsers_outlet_idx ON config.parsers (outlet_id);
COMMENT ON TABLE  config.parsers IS 'Every parsing rule available for an outlet (copy of config/parsers/): the vendored upstream paperboy file, the exact thesis parser, and later custom fixes. config.outlets.parser_choice says which one the articles stage uses. All rules come from paperboy (github.com/JBGruber/paperboy, GPL-3).';
COMMENT ON COLUMN config.parsers.parser_id         IS 'Database id.';
COMMENT ON COLUMN config.parsers.outlet_id         IS 'Outlet the rule parses.';
COMMENT ON COLUMN config.parsers.source            IS 'paperboy (config/parsers/paperboy/deliver/, unchanged upstream file), thesis_2025 (config/parsers/thesis_2025/, exactly as the thesis used it), custom (config/parsers/custom/).';
COMMENT ON COLUMN config.parsers.path              IS 'File path relative to the project root.';
COMMENT ON COLUMN config.parsers.sha256            IS 'sha256 of the file: the version.';
COMMENT ON COLUMN config.parsers.paperboy_class    IS 'paperboy class (pb_deliver_paper.<class>) for paperboy rules.';
COMMENT ON COLUMN config.parsers.upstream_commit   IS 'paperboy commit the vendored file comes from.';
COMMENT ON COLUMN config.parsers.uses_json         IS 'The rule reads JSON (e.g. JSON-LD) from the page.';
COMMENT ON COLUMN config.parsers.has_complex_logic IS 'The rule contains if/else/switch logic.';
COMMENT ON COLUMN config.parsers.extra_outputs     IS 'Fields the rule returns beyond datetime, author, headline, text (e.g. cover_image_url, accessed).';
COMMENT ON COLUMN config.parsers.needs             IS 'What the rule needs at run time beyond the page: x$expanded_url, x$domain, purrr, %||%, jsonlite.';
COMMENT ON COLUMN config.parsers.static_issues     IS 'Problems the old line-based extraction of 06 would have had with this file (e.g. extra outputs break the old 4-argument wrapper). The new loader runs the file unchanged and has none of them.';
COMMENT ON COLUMN config.parsers.synced_at         IS 'When a sync from git config/ (core/config.R) last changed this row.';
COMMENT ON COLUMN config.parsers.created_at        IS 'When the row was first created.';
COMMENT ON COLUMN config.parsers.updated_at        IS 'When the row was last changed.';

CREATE TRIGGER parsers_set_updated_at BEFORE UPDATE ON config.parsers
  FOR EACH ROW EXECUTE FUNCTION public.set_updated_at();
CREATE TRIGGER guard_no_delete BEFORE DELETE ON config.parsers
  FOR EACH ROW EXECUTE FUNCTION ops.guard_no_delete();
CREATE TRIGGER guard_no_truncate BEFORE TRUNCATE ON config.parsers
  FOR EACH STATEMENT EXECUTE FUNCTION ops.guard_no_truncate();
CREATE TRIGGER guard_content BEFORE UPDATE ON config.parsers
  FOR EACH ROW EXECUTE FUNCTION ops.guard_content('protect', 'outlet_id', 'source');

-- ---------------------------------------------------------------------------
-- ops.parser_checks: what the robustness check measures
-- ---------------------------------------------------------------------------
ALTER TABLE ops.parser_checks
  ALTER COLUMN status DROP NOT NULL,
  DROP CONSTRAINT parser_checks_status_valid,
  ADD COLUMN thesis_rule_status text,
  ADD COLUMN vendored_parses    boolean,
  ADD COLUMN static_issues      text[],
  ADD COLUMN sample_pages       integer,
  ADD COLUMN sample_ok_paperboy integer,
  ADD COLUMN sample_ok_thesis   integer,
  ADD COLUMN sample_same_text   integer,
  ADD COLUMN details            jsonb,
  ADD CONSTRAINT parser_checks_status_valid CHECK (status IS NULL OR status IN (
    'up_to_date', 'changed_upstream', 'new_upstream', 'missing_upstream',
    'custom', 'custom_and_changed_upstream')),
  ADD CONSTRAINT parser_checks_thesis_status_valid CHECK (thesis_rule_status IS NULL OR thesis_rule_status IN (
    'same_as_paperboy', 'older_paperboy', 'custom', 'custom_and_older_paperboy',
    'custom_or_older_paperboy', 'no_paperboy_parser', 'unreadable')),
  ADD CONSTRAINT parser_checks_samples CHECK (
    (sample_pages IS NULL OR sample_pages >= 0)
    AND (sample_ok_paperboy IS NULL OR sample_ok_paperboy BETWEEN 0 AND sample_pages)
    AND (sample_ok_thesis IS NULL OR sample_ok_thesis BETWEEN 0 AND sample_pages)
    AND (sample_same_text IS NULL OR sample_same_text BETWEEN 0 AND sample_pages));
COMMENT ON TABLE  ops.parser_checks IS 'Result of the parser robustness check per outlet and check run (ART-6, jobs/run_parser_check.R): the upstream comparison, the static check of the vendored file, the comparison of the thesis parser with paperboy, and an offline test on stored pages. Never changes a rule; adopting an upstream change is a decision (ART-7).';
COMMENT ON COLUMN ops.parser_checks.status             IS 'Upstream comparison of the vendored file: up_to_date, changed_upstream (paperboy changed it since it was vendored), new_upstream (paperboy has a parser that is not vendored), missing_upstream (paperboy removed it). NULL if upstream was not fetched. (custom, custom_and_changed_upstream: older vocabulary.)';
COMMENT ON COLUMN ops.parser_checks.thesis_rule_status IS 'Thesis parser vs paperboy: same_as_paperboy (identical to the vendored file), older_paperboy (the 2025 upstream code; paperboy changed since), custom (hand-edited, upstream unchanged), custom_and_older_paperboy, custom_or_older_paperboy (differs; no 2025 baseline to tell), no_paperboy_parser, unreadable. NULL without a thesis parser.';
COMMENT ON COLUMN ops.parser_checks.vendored_parses    IS 'The vendored file is valid R and defines its parser.';
COMMENT ON COLUMN ops.parser_checks.static_issues      IS 'What the old line-based extraction would have broken in the vendored file.';
COMMENT ON COLUMN ops.parser_checks.sample_pages       IS 'Stored pages of the outlet tested offline (thesis paywall samples, stored parse failures).';
COMMENT ON COLUMN ops.parser_checks.sample_ok_paperboy IS 'Pages on which the vendored paperboy parser found a date and a text.';
COMMENT ON COLUMN ops.parser_checks.sample_ok_thesis   IS 'Pages on which the thesis parser found a date and a text.';
COMMENT ON COLUMN ops.parser_checks.sample_same_text   IS 'Pages on which both found the identical text.';
COMMENT ON COLUMN ops.parser_checks.details            IS 'Everything else as JSON: per-label sample counts, errors, extra outputs, needs.';
