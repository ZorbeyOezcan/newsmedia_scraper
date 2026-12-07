#!/usr/bin/env bash
# ==============================================================================
# tools/db_bootstrap.sh: create the project logins and databases (once)
# ==============================================================================
#
# Purpose:   Runs database/admin/bootstrap.sql as a PostgreSQL superuser.
#            Idempotent: creates only what is missing.
#            Before that, adds the entries the newer code needs to the project
#            .Renviron if they are missing: the writer login (random password)
#            and the name of the disposable test database. Existing entries
#            are never changed. No value is ever printed.
# Inputs:    .Renviron in the project root (NEWS_DB_* variables).
#            Optional environment: PSQL (path to psql), PG_ADMIN_DB (database
#            to connect to as superuser, default `postgres`), plus the usual
#            libpq variables (PGHOST, PGUSER, ...) for a server.
# Outputs:   New logins/databases; a short report of names (no secrets).
# Run:       bash tools/db_bootstrap.sh   (from anywhere)
# ==============================================================================

set -euo pipefail

root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
renviron="$root/.Renviron"
psql_bin="${PSQL:-/opt/homebrew/opt/postgresql@18/bin/psql}"
admin_db="${PG_ADMIN_DB:-postgres}"

[[ -f "$renviron" ]] || { echo "No .Renviron in the project root" >&2; exit 1; }
[[ -x "$psql_bin" ]] || { echo "psql not found: $psql_bin (set PSQL)" >&2; exit 1; }

has_var() { grep -qE "^$1=" "$renviron"; }
get_var() { grep -E "^$1=" "$renviron" | tail -n 1 | cut -d= -f2-; }

# 1. Missing .Renviron entries (appended, never rewritten) --------------------
if ! has_var NEWS_DB_WRITER_USER; then
  password="$(openssl rand -hex 24)"
  {
    printf '# Writer: used by jobs; may insert and update rows, never delete them\n'
    printf '# (database/database_settings.md, section 8).\n'
    printf 'NEWS_DB_WRITER_USER=newsmedia_writer\n'
    printf 'NEWS_DB_WRITER_PASSWORD=%s\n' "$password"
  } >> "$renviron"
  unset password
  echo "Added NEWS_DB_WRITER_USER and NEWS_DB_WRITER_PASSWORD to .Renviron"
fi
if ! has_var NEWS_DB_TEST_NAME; then
  {
    printf '# Disposable test database: the tests empty and refill it; never real data.\n'
    printf 'NEWS_DB_TEST_NAME=newsmedia_test\n'
  } >> "$renviron"
  echo "Added NEWS_DB_TEST_NAME to .Renviron"
fi
if ! has_var NEWS_DB_RESTORE_NAME; then
  {
    printf '# Scratch database of the backup restore check (DB-5): emptied after every check.\n'
    printf 'NEWS_DB_RESTORE_NAME=newsmedia_restore_check\n'
  } >> "$renviron"
  echo "Added NEWS_DB_RESTORE_NAME to .Renviron"
fi
chmod 600 "$renviron"

# 2. Run the bootstrap with the values passed through the environment ----------
vars=(NEWS_DB_USER NEWS_DB_PASSWORD NEWS_DB_READER_USER NEWS_DB_READER_PASSWORD
      NEWS_DB_WRITER_USER NEWS_DB_WRITER_PASSWORD NEWS_DB_NAME NEWS_DB_TEST_NAME
      NEWS_DB_RESTORE_NAME)
for v in "${vars[@]}"; do
  has_var "$v" || { echo "Missing in .Renviron: $v" >&2; exit 1; }
  export "$v=$(get_var "$v")"
done

"$psql_bin" -X -q -v ON_ERROR_STOP=1 -d "$admin_db" -f "$root/database/admin/bootstrap.sql"
