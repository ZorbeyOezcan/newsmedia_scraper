# scripts/init.R -- entry script for the Phase 3 init step (EXE-4).
#
# Runs the operations that `01_init.R` used to run on source(): create any
# missing data structures under `data/get_articles_data/*`, make a live HTTP
# request per domain to compute Host headers, and validate every file against
# the codebook.
#
# `01_init.R` is side-effect-free now; this script is where the work happens.
#
# Usage:
#   Rscript --vanilla old_codebase/scripts/init.R
#
# For a sandbox run, point the data root elsewhere before launching:
#   NEWS_SCRAPER_DATA_ROOT=/tmp/scraper-sandbox Rscript --vanilla old_codebase/scripts/init.R

suppressPackageStartupMessages({
  library(here)
})

source(here::here("old_codebase", "R", "01_load_pipeline.R"))

message("Starting init in: ", paths$data)
run_init()
message("Done.")
