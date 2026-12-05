# scripts/cleanup.R -- run the global data cleaner (EXE-4).
#
# `12_data_cleaner.R` used to call `perform_global_cleanup()` on source(),
# which rewrites every data file. Now it only defines functions; use this
# script (or an interactive session) when you actually want the cleanup.
#
# Usage:
#   Rscript --vanilla old_codebase/scripts/cleanup.R
#
# For a dry run, point the data root at a sandbox copy first:
#   NEWS_SCRAPER_DATA_ROOT=/tmp/scraper-sandbox Rscript --vanilla old_codebase/scripts/cleanup.R

suppressPackageStartupMessages({
  library(here)
})

source(here::here("old_codebase", "R", "00_config.R"))
source_module("12_data_cleaner.R", where = "get_articles")

message("Running perform_global_cleanup() against: ", paths$data)
perform_global_cleanup()
message("Done.")
