# scripts/missing_links.R -- build per-domain "missing URL" data.tables (EXE-4).
#
# `13_missing_links.R` used to run its body on source(). Now it only defines
# `build_missing_url_lists()`; this script is the entry point.
#
# Usage:
#   Rscript --vanilla old_codebase/scripts/missing_links.R

suppressPackageStartupMessages({
  library(here)
  library(data.table)
})

source(here::here("old_codebase", "R", "00_config.R"))
source_module("13_missing_links.R", where = "get_articles")

build_missing_url_lists()
