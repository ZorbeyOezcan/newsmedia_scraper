-- =============================================================================
-- 009_legacy_import_support.sql: what the thesis import (DB-4) needs
-- =============================================================================
-- 1. Old request-log rows without a matching response row (901,291 of the
--    1,385,122 thesis request rows: the response log is incomplete) get the
--    outcome legacy_no_response (route none).
-- 2. An outlet's sitemaps may list articles on other hosts it publishes
--    (heise.de lists telepolis.de): config.outlets.extra_hosts.
-- =============================================================================

ALTER TABLE ops.requests
  DROP CONSTRAINT requests_outcome_valid,
  DROP CONSTRAINT requests_articles_routing,
  ADD CONSTRAINT requests_outcome_valid CHECK (
       outcome IN ('valid', 'network_error', 'invalid_response', 'bot_detected',
                   'empty_html_content', 'html_parse_failed',
                   'paywalled_content_or_missing_fields', 'parsing_failed_no_paywall',
                   'xml_parse_error', 'unsupported_root_tag', 'not_xml', 'fallback_failed',
                   'legacy_non_200', 'legacy_no_response')
    OR outcome ~ '^http_error_[1-5][0-9]{2}$'),
  ADD CONSTRAINT requests_articles_routing CHECK (stage <> 'articles' OR
       (outcome = 'valid' AND route = 'article')
    OR (outcome = 'parsing_failed_no_paywall' AND route = 'parse_failure')
    OR (outcome IN ('http_error_404', 'http_error_410', 'empty_html_content', 'html_parse_failed',
                    'paywalled_content_or_missing_fields') AND route = 'error')
    OR (outcome IN ('network_error', 'invalid_response', 'bot_detected', 'legacy_non_200') AND route = 'retry')
    OR (outcome ~ '^http_error_[1-5][0-9]{2}$' AND outcome NOT IN ('http_error_404', 'http_error_410') AND route = 'retry')
    OR (outcome = 'legacy_no_response' AND route = 'none' AND legacy_chunk IS NOT NULL));
COMMENT ON COLUMN ops.requests.outcome IS 'Result label (old response_analysis): valid, network_error, invalid_response, bot_detected, empty_html_content, html_parse_failed, paywalled_content_or_missing_fields, parsing_failed_no_paywall, http_error_<code>; links stage also xml_parse_error, unsupported_root_tag, not_xml; thesis import only: legacy_non_200 (old label without a code, Q-40), legacy_no_response (request logged, response row missing).';

ALTER TABLE config.outlets ADD COLUMN extra_hosts text[] NOT NULL DEFAULT '{}';
COMMENT ON COLUMN config.outlets.extra_hosts IS 'Other hosts whose articles this outlet''s sitemaps list and that belong to it (e.g. heise.de: telepolis.de). Links on these hosts are not reported by dashboard.integrity_checks.';
