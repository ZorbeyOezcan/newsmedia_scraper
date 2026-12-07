# Tests for backups and the restore check (core/backup.R, DB-5). The integration
# test backs up the TEST database and restores it into the restore-check
# scratch database; the real database is never touched.

test_that("backup names carry the time and an optional label", {
  f <- backup_file_name(as.POSIXct("2026-12-07 03:30:05", tz = "UTC"))
  expect_equal(f, "newsmedia_20261207_033005.dump")
  expect_equal(backup_file_name(as.POSIXct("2026-12-07 03:30:05", tz = "UTC"), "before_db4"),
               "newsmedia_20261207_033005_before_db4.dump")
  expect_error(backup_file_name(label = "Before DB-4"), "may only hold")
  p <- backup_parse_names(c("x/newsmedia_20261207_033005.dump", "newsmedia_20261207_143028_before_db4.dump", "notes.txt"))
  expect_equal(nrow(p), 2)
  expect_equal(p$label, c(NA, "before_db4"))
})

test_that("retention keeps the newest daily backups, one per recent week, and every labelled backup", {
  days <- seq(as.POSIXct("2026-10-01 03:30:00", tz = "UTC"), by = "1 day", length.out = 60)
  files <- c(vapply(days, function(d) backup_file_name(d), ""), "newsmedia_20260901_120000_before_db4.dump")
  drop <- backup_retention(files, keep_last = 7, keep_weekly = 4)
  keep <- setdiff(files, drop)
  expect_true("newsmedia_20260901_120000_before_db4.dump" %in% keep)       # labelled: never removed
  expect_true(all(utils::tail(files[-length(files)], 7) %in% keep))        # newest 7
  kept_unlabelled <- backup_parse_names(keep)
  kept_unlabelled <- kept_unlabelled[is.na(kept_unlabelled$label), ]
  expect_lte(nrow(kept_unlabelled), 7 + 4)
  expect_equal(length(unique(format(kept_unlabelled$time, "%G-%V"))), 4)  # covers the last 4 weeks
  expect_true(max(kept_unlabelled$time) == max(days))
  expect_equal(backup_retention(files[1:3], keep_last = 7), character())
})

test_that("a backup restores into the scratch database with identical row counts", {
  skip_if_no_test_db()
  ok_scratch <- tryCatch({ DBI::dbDisconnect(db_connect("owner", "restore")); TRUE }, error = function(e) FALSE)
  skip_if_not(ok_scratch, "restore-check database missing (run bash tools/db_bootstrap.sh)")
  test_db_fresh()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base(con)
  fixture_link(con, base, "https://www.spiegel.de/a-1")
  fixture_link(con, base, "https://www.spiegel.de/a-2")
  settings <- config_read_settings()
  dir <- file.path(tempdir(), paste0("backups_", Sys.getpid()))
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)

  bk <- backup_create(con, "test", dir, settings)
  expect_true(file.exists(bk$file))
  expect_false(file.exists(paste0(bk$file, ".partial")))
  m <- backup_manifest(bk$file)
  expect_equal(m$table_counts[["links.links"]], 2)
  expect_equal(m$sha256, digest::digest(file = bk$file, algo = "sha256"))
  expect_true(length(m$migrations) >= 9)
  # the connection's snapshot transaction is closed again
  expect_equal(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM links.links")$n, 2)

  rc <- backup_restore_check(bk$file, settings)
  expect_true(rc$ok, info = paste(rc$problems, collapse = "; "))
  expect_equal(rc$rows, sum(bk$counts$n_rows))
  scratch <- db_connect("owner", "restore")
  on.exit(DBI::dbDisconnect(scratch), add = TRUE)
  expect_equal(DBI::dbGetQuery(scratch, "SELECT count(*) AS n FROM pg_namespace WHERE nspname IN ('ops', 'links')")$n, 0)  # emptied again

  # a damaged file is refused before anything is restored
  bad <- file.path(dir, "newsmedia_20260101_000000.dump")
  file.copy(bk$file, bad); file.copy(paste0(bk$file, ".json"), paste0(bad, ".json"))
  cat("x", file = bad, append = TRUE)
  rc2 <- backup_restore_check(bad, settings)
  expect_false(rc2$ok)
  expect_match(rc2$problems, "sha256")

  # mirror: verified copy; a missing mirror folder is an error
  mirror <- file.path(dir, "mirror"); dir.create(mirror)
  expect_true(file.exists(backup_mirror(bk$file, mirror)))
  expect_true(file.exists(file.path(mirror, paste0(basename(bk$file), ".json"))))
  expect_error(backup_mirror(bk$file, file.path(dir, "not_connected")), "not available")
})

test_that("only the restore-check database can be emptied", {
  skip_if_no_test_db()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_error(backup_scratch_empty(con), "Refusing")
  expect_true("backup" %in% names(launch_jobs()))
  expect_true(any(grepl("jobs/run_backup.R$", launch_command("backup", list(`no-restore-check` = TRUE, db = "test")))))
})

test_that("a backup starts after a scrape run on main that sent requests, and only then", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("owner", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base_synced(con)
  link <- fixture_link(con, base, "https://www.spiegel.de/a-1")
  fixture_scrape_article(con, base, link, 1)                      # the articles run sent one request
  quiet <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, finished_at, started_by, error_message)
                            VALUES ('articles', 'failed', now(), now(), 'test', 'VPN gate refused (refused_home): no request was sent')
                            RETURNING run_id")$run_id                # e.g. refused by the VPN gate: no request
  calls <- list()
  fake <- function(job, options, started_by) { calls[[length(calls) + 1]] <<- list(job = job, options = options); list(pid = 1, log = "x.log") }
  s <- config_read_settings()
  b <- backup_after_run(con, base$articles_run, "main", s, launcher = fake)
  expect_true(b$started)
  expect_equal(calls[[1]]$job, "backup")
  expect_equal(calls[[1]]$options$`after-run`, base$articles_run)
  expect_false(backup_after_run(con, quiet, "main", s, launcher = fake)$started)
  expect_false(backup_after_run(con, base$articles_run, "test", s, launcher = fake)$started)
  s$backup$after_scrape_runs <- FALSE
  expect_false(backup_after_run(con, base$articles_run, "main", s, launcher = fake)$started)
  expect_length(calls, 1)
  expect_true(any(grepl("^--after-run$", launch_command("backup", list(`after-run` = 5, db = "main")))))
  expect_false(file.exists(file.path(Sys.getenv("HOME"), "Library", "LaunchAgents", "com.newsmedia.backup_nightly.plist")))
})
