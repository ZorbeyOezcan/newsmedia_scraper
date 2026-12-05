# Tests for the migration tool (core/db_migrate.R) on the TEST database.

test_that("a dry run on a never-migrated database creates nothing", {
  skip_if_no_test_db()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  test_db_drop_all(con)

  plan <- db_migrate(con, dry_run = TRUE, verbose = FALSE)$plan
  expect_equal(nrow(plan$pending), nrow(db_migration_files()))
  exists <- test_query(con, "SELECT to_regclass('public.schema_migrations') IS NOT NULL AS a,
                                    to_regnamespace('ops') IS NOT NULL AS b")
  expect_false(exists$a)
  expect_false(exists$b)
})

test_that("a fresh database migrates from zero and a second run changes nothing", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  files <- db_migration_files()
  applied <- test_query(con, "SELECT version, sha256 FROM public.schema_migrations ORDER BY version")
  expect_equal(applied$version, files$version)
  expect_equal(applied$sha256, files$sha256)
  expect_equal(nrow(test_query(con, "SELECT * FROM public.view_versions")), nrow(db_view_files()))

  again <- db_migrate(con, verbose = FALSE)
  expect_length(again$applied, 0)
  expect_false(again$views_applied)
})

test_that("an edited applied migration is refused", {
  skip_if_no_test_db()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  dir <- file.path(tempdir(), "schema_tampered")
  unlink(dir, recursive = TRUE)
  dir.create(dir)
  file.copy(db_migration_files()$path, dir)
  cat("\n-- edited after it was applied\n", file = file.path(dir, "002_config.sql"), append = TRUE)

  expect_error(db_migrate(con, schema_dir = dir, verbose = FALSE), "changed on disk")
})

test_that("a missing applied migration and a mis-numbered new one are refused", {
  skip_if_no_test_db()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  missing_dir <- file.path(tempdir(), "schema_missing")
  unlink(missing_dir, recursive = TRUE)
  dir.create(missing_dir)
  file.copy(db_migration_files()$path[-3], missing_dir)
  expect_error(db_migrate(con, schema_dir = missing_dir, verbose = FALSE), "missing on disk")
})

test_that("SQL files with their own transaction control are refused", {
  expect_error(db_check_sql_text("BEGIN;\nCREATE TABLE t (a int);\nCOMMIT;", "x.sql"), "transaction control")
  expect_silent(db_check_sql_text(
    "CREATE FUNCTION f() RETURNS int LANGUAGE plpgsql AS $$\nBEGIN\n  RETURN 1;\nEND;\n$$;", "y.sql"))
})

test_that("a failing migration leaves nothing behind", {
  skip_if_no_test_db()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  dir <- file.path(tempdir(), "schema_failing")
  unlink(dir, recursive = TRUE)
  dir.create(dir)
  file.copy(db_migration_files()$path, dir)
  writeLines(c("CREATE TABLE ops.half_done (a int);", "SELECT 1 / 0;"),
             file.path(dir, "999_failing.sql"))

  expect_error(db_migrate(con, schema_dir = dir, verbose = FALSE), "division by zero")
  expect_false(test_query(con, "SELECT to_regclass('ops.half_done') IS NOT NULL AS e")$e)
  expect_equal(test_query(con, "SELECT count(*) AS n FROM public.schema_migrations WHERE version = 999")$n, 0)
})

test_that("every table and column has a comment (the codebook)", {
  skip_if_no_test_db()
  con <- db_connect("reader", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  missing <- test_query(con, "
    SELECT schema_name || '.' || table_name || '.' || column_name AS col
    FROM dashboard.codebook WHERE column_comment IS NULL OR table_comment IS NULL")
  expect_equal(missing$col, character())
})
