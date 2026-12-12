-- =============================================================================
-- 015_identity_follow_reconnect.sql: a run follows a VPN reconnect (robustness, TODO CORE-7)
-- =============================================================================
-- 2026-12-11: links runs 162 and 164 stopped because the Mac went to sleep
-- with the lid closed and the VPN came back with another address of the same
-- provider (refused_changed). The identity re-check during a run now follows
-- such a change when identity.adopt_same_provider is on (config/settings.yaml):
-- same provider network (ASN) as the run's current identity and not a home
-- network -> new result ok_changed, the run goes on under the new address
-- (every request and block is recorded with the address it was sent from).
-- Another provider (the VPN dropped) or a home network still stops the run.
-- =============================================================================

ALTER TABLE ops.identity_checks
  DROP CONSTRAINT identity_checks_result_valid,
  ADD CONSTRAINT identity_checks_result_valid CHECK (result IN (
    'ok', 'refused_home', 'refused_lookup_failed', 'refused_changed', 'warn_recent_blocks', 'ok_changed'));

COMMENT ON COLUMN ops.identity_checks.result IS 'ok; refused_home (home network); refused_lookup_failed; refused_changed (IP changed during a run to another provider network, or following changes is off); warn_recent_blocks (the IP was recently blocked by an outlet of the run, CORE-6); ok_changed (since 2026-12-11: the IP changed during a run within the same provider network, e.g. a VPN reconnect after the Mac slept; the run goes on under the new IP).';
