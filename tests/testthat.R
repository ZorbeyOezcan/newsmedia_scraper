# ==============================================================================
# tests/testthat.R: run every test of the new code
# ==============================================================================
#
# Run:   Rscript tests/testthat.R   (from the project root, without --vanilla)
# Notes: The database tests use only the disposable test database
#        (NEWS_DB_TEST_NAME in .Renviron) and skip themselves if it cannot be
#        reached. They never touch the real database or data/.
# ==============================================================================

results <- testthat::test_dir(here::here("tests", "testthat"), stop_on_failure = TRUE)
invisible(results)
