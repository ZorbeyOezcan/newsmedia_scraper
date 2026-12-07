-- =============================================================================
-- database/admin/bootstrap.sql: logins and databases (run once per server)
-- =============================================================================
--
-- Purpose:  Creates the three project logins and the three databases (main,
--           test, restore check) if they are missing. Idempotent: never changes or drops anything that
--           already exists (no password resets, no ownership changes).
-- Run as:   a PostgreSQL superuser, through tools/db_bootstrap.sh, which
--           reads the values below from the project .Renviron. Locally that
--           is the macOS admin over the Unix socket; on a server `postgres`.
-- Why here: logins and databases belong to the whole server, so the numbered
--           migrations (run as newsmedia_owner) cannot create them. Tables,
--           schemas and grants on them live in database/schema/.
-- Secrets:  passwords come from environment variables (\getenv); they never
--           appear in this file, on the command line or in the output.
-- =============================================================================

\set ON_ERROR_STOP on
\set QUIET on

\getenv owner_user        NEWS_DB_USER
\getenv owner_password    NEWS_DB_PASSWORD
\getenv reader_user       NEWS_DB_READER_USER
\getenv reader_password   NEWS_DB_READER_PASSWORD
\getenv writer_user       NEWS_DB_WRITER_USER
\getenv writer_password   NEWS_DB_WRITER_PASSWORD
\getenv db_main           NEWS_DB_NAME
\getenv db_test           NEWS_DB_TEST_NAME
\getenv db_restore        NEWS_DB_RESTORE_NAME

\if :{?owner_user}
\else
  \echo 'NEWS_DB_USER is not set'
  \quit 3
\endif
\if :{?owner_password}
\else
  \echo 'NEWS_DB_PASSWORD is not set'
  \quit 3
\endif
\if :{?reader_user}
\else
  \echo 'NEWS_DB_READER_USER is not set'
  \quit 3
\endif
\if :{?reader_password}
\else
  \echo 'NEWS_DB_READER_PASSWORD is not set'
  \quit 3
\endif
\if :{?writer_user}
\else
  \echo 'NEWS_DB_WRITER_USER is not set'
  \quit 3
\endif
\if :{?writer_password}
\else
  \echo 'NEWS_DB_WRITER_PASSWORD is not set'
  \quit 3
\endif
\if :{?db_main}
\else
  \echo 'NEWS_DB_NAME is not set'
  \quit 3
\endif
\if :{?db_test}
\else
  \echo 'NEWS_DB_TEST_NAME is not set'
  \quit 3
\endif
\if :{?db_restore}
\else
  \echo 'NEWS_DB_RESTORE_NAME is not set'
  \quit 3
\endif

-- 1. Logins ------------------------------------------------------------------
-- owner:  owns both databases and every table; used by migrations and by
--         deliberate tools in tools/ (imports, fixes).
-- writer: used by jobs; may insert and update but never delete (grants in
--         database/schema/001_foundation.sql).
-- reader: read-only; the local dashboard.
SELECT format('CREATE ROLE %I LOGIN PASSWORD %L', :'owner_user', :'owner_password')
WHERE NOT EXISTS (SELECT 1 FROM pg_roles WHERE rolname = :'owner_user') \gexec
SELECT format('CREATE ROLE %I LOGIN PASSWORD %L', :'reader_user', :'reader_password')
WHERE NOT EXISTS (SELECT 1 FROM pg_roles WHERE rolname = :'reader_user') \gexec
SELECT format('CREATE ROLE %I LOGIN PASSWORD %L', :'writer_user', :'writer_password')
WHERE NOT EXISTS (SELECT 1 FROM pg_roles WHERE rolname = :'writer_user') \gexec

-- 2. Databases ---------------------------------------------------------------
-- main: the real data. test: disposable, emptied and refilled by the tests.
-- restore: scratch database of the backup restore check (DB-5, core/backup.R);
-- a backup is restored into it, compared and the database emptied again.
-- UTF8 with the builtin C.UTF-8 provider: Unicode-aware (umlauts) and the
-- same on macOS and Linux.
SELECT format(
  'CREATE DATABASE %I OWNER %I TEMPLATE template0 ENCODING %L LOCALE_PROVIDER builtin BUILTIN_LOCALE %L',
  d, :'owner_user', 'UTF8', 'C.UTF-8')
FROM unnest(ARRAY[:'db_main', :'db_test', :'db_restore']) AS d
WHERE NOT EXISTS (SELECT 1 FROM pg_database WHERE datname = d) \gexec

-- 3. Who may connect ---------------------------------------------------------
-- Nobody by default; the three logins explicitly. TEMPORARY lets the owner
-- and the writer use temporary tables for batch uploads.
SELECT format('REVOKE CONNECT, TEMPORARY ON DATABASE %I FROM PUBLIC', d)
FROM unnest(ARRAY[:'db_main', :'db_test', :'db_restore']) AS d \gexec
SELECT format('GRANT CONNECT, TEMPORARY ON DATABASE %I TO %I, %I', d, :'owner_user', :'writer_user')
FROM unnest(ARRAY[:'db_main', :'db_test']) AS d \gexec
SELECT format('GRANT CONNECT ON DATABASE %I TO %I', d, :'reader_user')
FROM unnest(ARRAY[:'db_main', :'db_test']) AS d \gexec

\set QUIET off
SELECT r.rolname AS login, r.rolcanlogin AS can_login
FROM pg_roles r
WHERE r.rolname IN (:'owner_user', :'reader_user', :'writer_user')
ORDER BY 1;
SELECT datname AS database, pg_get_userbyid(datdba) AS owner,
       datlocprovider AS provider, datlocale AS locale
FROM pg_database
WHERE datname IN (:'db_main', :'db_test', :'db_restore')
ORDER BY 1;
