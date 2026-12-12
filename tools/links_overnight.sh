#!/usr/bin/env bash
# ==============================================================================
# tools/links_overnight.sh: one unattended links run with preflight and diagnosis (TODO LINKS-17)
# ==============================================================================
#
# Purpose:   "Hit Enter and leave": checks the Mac, the database and the code,
#            runs one big links run, a sitemap discovery over all outlets, and
#            writes a diagnosis report with RED/AMBER flags. Steps:
#              1 preflight   tools/links_preflight.R (STOP flags end the script here)
#              2 tests       the links, discovery, config and core tests (skipped
#                            when another session is running tests)
#              3 db check    tools/db_check.R (a failure is noted, not fatal)
#              4 dry run     jobs/run_links.R --dry-run (what would be crawled)
#              5 links run   jobs/run_links.R (the run itself; a backup follows
#                            in the background, as after every run)
#              6 discovery   jobs/run_discovery.R over all outlets (writes a
#                            proposal only, never edits config/sitemaps.yaml)
#              7 diagnosis   tools/links_diagnosis.R -> report.md
#            The whole script runs under caffeinate -ims (keep the lid open and
#            the Mac plugged in: caffeinate cannot stop clamshell sleep).
# Inputs:    [--from YYYY-MM-DD]   default 2025-01-01
#            [--to YYYY-MM-DD]     default yesterday
#            [--with-wayback]      include the Wayback steps (default: without, as every
#                                  sitemap run since WB-2; on a long window they take far
#                                  more than a night: start a Wayback run later instead,
#                                  jobs/run_links.R --wayback --from ... --to ..., WB-3)
#            [--wait-minutes N]    wait up to N minutes for a running links run (default 0)
#            [--compare ID,ID]     earlier links runs to compare with (default 166)
#            [--skip-tests] [--skip-discovery]
# Outputs:   data/logs/links_overnight/<stamp>/ with overnight.log, one file per
#            step and report.md; data/logs/links_overnight/LATEST.txt names it.
#            A macOS notification at the end.
# Side effects: HTTP requests to the outlets' sitemaps (and the Wayback Machine
#            with --with-wayback), database writes of the runs, a backup.
# Usage:     bash tools/links_overnight.sh
#            bash tools/links_overnight.sh --from 2025-01-01 --to 2026-12-10 --wait-minutes 600
# ==============================================================================

set -u
cd "$(dirname "$0")/.." || exit 1

# Keep the Mac awake for the whole script (re-run itself under caffeinate once)
if [ -z "${NEWS_OVERNIGHT_AWAKE:-}" ] && command -v caffeinate >/dev/null 2>&1; then
  export NEWS_OVERNIGHT_AWAKE=1
  exec caffeinate -ims bash "$0" "$@"
fi

FROM="2025-01-01"
TO="$(date -v-1d +%F)"
WAYBACK="no"
WAIT=0
COMPARE="166"
SKIP_TESTS="no"
SKIP_DISCOVERY="no"
while [ $# -gt 0 ]; do
  case "$1" in
    --from) FROM="$2"; shift 2 ;;
    --to) TO="$2"; shift 2 ;;
    --with-wayback) WAYBACK="yes"; shift ;;
    --wait-minutes) WAIT="$2"; shift 2 ;;
    --compare) COMPARE="$2"; shift 2 ;;
    --skip-tests) SKIP_TESTS="yes"; shift ;;
    --skip-discovery) SKIP_DISCOVERY="yes"; shift ;;
    *) echo "Unknown option: $1"; exit 1 ;;
  esac
done
WBFLAG=""; [ "$WAYBACK" = "yes" ] && WBFLAG="--with-wayback"   # WB-2: without is the default of jobs/run_links.R

STAMP="$(date +%Y%m%d_%H%M%S)"
OUT_ROOT="${NEWS_OVERNIGHT_OUT_ROOT:-data/logs/links_overnight}"   # tests point this elsewhere
OUT="$OUT_ROOT/$STAMP"
mkdir -p "$OUT"
echo "$OUT" > "$OUT_ROOT/LATEST.txt"
exec > >(tee -a "$OUT/overnight.log") 2>&1
export NEWS_STARTED_BY="overnight"

say() { echo ""; echo "=== $(date '+%H:%M:%S') $*"; }
notify() { osascript -e "display notification \"$1\" with title \"newsmedia links run\"" >/dev/null 2>&1 || true; }
finish() {
  echo ""; echo "Overnight script ended $(date '+%Y-%m-%d %H:%M'): $1"
  echo "Folder: $OUT"
  notify "$1"
  exit "${2:-0}"
}
# Newest run of a kind started after a moment (the jobs print their id, but a crash may not)
run_id_since() {
  Rscript -e 'source(here::here("core", "load.R")); project_load(); a <- commandArgs(TRUE);
    con <- db_connect("reader"); r <- DBI::dbGetQuery(con, "SELECT max(run_id) AS id FROM ops.runs WHERE kind = $1 AND created_at >= $2::timestamptz",
    params = list(a[1], a[2])); cat(ifelse(is.na(r$id), "", format(r$id, scientific = FALSE)))' "$1" "$2" 2>/dev/null | tail -1
}

echo "Overnight links run, $(date '+%Y-%m-%d %H:%M'). Window $FROM to $TO, Wayback: $WAYBACK. Output: $OUT"

say "1/7 Preflight"
Rscript tools/links_preflight.R --from "$FROM" --to "$TO" $WBFLAG --wait-minutes "$WAIT" --out "$OUT/01_preflight.md"
rc=$?
if [ $rc -eq 2 ]; then finish "STOPPED before the run: preflight STOP flags (see 01_preflight.md)" 2; fi
if [ $rc -ne 0 ]; then finish "STOPPED before the run: the preflight itself failed" 1; fi

say "2/7 Tests (links, discovery, config, core)"
if [ "$SKIP_TESTS" = "yes" ]; then
  echo "skipped (--skip-tests)" | tee "$OUT/02_tests.txt"
elif ps -Ao command | grep -E "test_dir|test_file" | grep -v grep >/dev/null; then
  echo "skipped: another session is running tests on newsmedia_test (running both breaks both)" | tee "$OUT/02_tests.txt"
else
  Rscript -e 'testthat::test_dir(here::here("tests", "testthat"), filter = "links|sitemap|discovery|config|core|load", stop_on_failure = TRUE)' \
    > "$OUT/02_tests.txt" 2>&1
  rc=$?
  tail -15 "$OUT/02_tests.txt"
  if [ $rc -ne 0 ]; then finish "STOPPED before the run: a links test failed (see 02_tests.txt; --skip-tests overrides)" 1; fi
fi

say "3/7 Database check"
Rscript tools/db_check.R > "$OUT/03_db_check.txt" 2>&1 || echo "db_check reported a failed check (noted, not fatal): see 03_db_check.txt"
tail -5 "$OUT/03_db_check.txt"

say "4/7 Dry run"
Rscript jobs/run_links.R --from "$FROM" --to "$TO" --dry-run > "$OUT/04_dry_run.txt" 2>&1
rc=$?
head -3 "$OUT/04_dry_run.txt"
if [ $rc -ne 0 ]; then finish "STOPPED before the run: the dry run failed (see 04_dry_run.txt)" 1; fi

say "5/7 Links run $FROM to $TO (Wayback: $WAYBACK)"
T0="$(date -u '+%Y-%m-%d %H:%M:%S+00')"
Rscript jobs/run_links.R --from "$FROM" --to "$TO" $WBFLAG 2>&1 | tee "$OUT/05_links_run.log"
LINKS_RC=${PIPESTATUS[0]}
RUN_ID="$(run_id_since links "$T0")"
echo "Links run id: ${RUN_ID:-none}, exit status $LINKS_RC"
if [ -z "$RUN_ID" ]; then finish "the links run did not start (see 05_links_run.log)" 1; fi

DISC_ID=""
if [ "$SKIP_DISCOVERY" = "no" ]; then
  say "6/7 Sitemap discovery over all outlets (proposal only)"
  T1="$(date -u '+%Y-%m-%d %H:%M:%S+00')"
  Rscript jobs/run_discovery.R > "$OUT/06_discovery.log" 2>&1 || echo "the discovery run failed (see 06_discovery.log)"
  tail -8 "$OUT/06_discovery.log"
  DISC_ID="$(run_id_since discovery "$T1")"
fi

say "7/7 Diagnosis"
Rscript tools/links_diagnosis.R --run "$RUN_ID" --compare "$COMPARE" ${DISC_ID:+--discovery "$DISC_ID"} --out "$OUT/report.md"
SUMMARY="$(grep -m1 -E '^\*\*[0-9]+ RED' "$OUT/report.md" 2>/dev/null | tr -d '*')"
finish "links run $RUN_ID ended (exit $LINKS_RC). ${SUMMARY:-no report}. Report: $OUT/report.md" 0
