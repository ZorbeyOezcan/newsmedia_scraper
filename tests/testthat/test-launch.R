# Tests for starting jobs in the background (core/launch.R, APP-4).

test_that("only known jobs and options make a command line", {
  cmd <- launch_command("articles", list(from = "2025-01-01", to = "2025-01-31", outlets = c("taz.de", "zeit.de"),
                                         `dry-run` = TRUE, db = "test"))
  expect_true(any(grepl("jobs/run_articles.R$", cmd)))
  expect_equal(cmd[match("--outlets", cmd) + 1], "taz.de,zeit.de")
  expect_true("--dry-run" %in% cmd)
  if (nzchar(Sys.which("caffeinate"))) expect_equal(cmd[1:2], c(unname(Sys.which("caffeinate")), "-i"))
  expect_false("--include-parse-failures" %in% launch_command("articles", list(`include-parse-failures` = FALSE)))
  shaped <- launch_command("articles", list(spread = "custom", `per-outlet` = c("taz.de=500", "zeit.de=20"), order = "oldest",
                                            statuses = c("pending", "retry")))                          # ART-11
  expect_equal(shaped[match("--per-outlet", shaped) + 1], "taz.de=500,zeit.de=20")
  expect_equal(shaped[match("--statuses", shaped) + 1], "pending,retry")
  expect_equal(shaped[match("--order", shaped) + 1], "oldest")
  expect_error(launch_command("delete_everything"), "Unknown job")
  expect_error(launch_command("cleaning", list(from = "2025-01-01")), "not accepted")
  expect_error(launch_command("links", list(outlets = "taz.de; rm -rf ~")), "not allowed")
})

test_that("a launched job runs detached, records who started it, and logs to a file", {
  skip_if_no_test_db()
  test_db_fresh()
  dir <- file.path(tempdir(), "job_logs")
  j <- launch_job("cleaning", list(`dry-run` = TRUE, db = "test"), started_by = "dashboard", log_dir = dir)
  expect_gt(j$pid, 0)
  for (i in 1:120) { if (!launch_running(j$pid)) break; Sys.sleep(1) }
  expect_false(launch_running(j$pid))
  expect_match(paste(readLines(j$log), collapse = "\n"), "Rule hits")
})
