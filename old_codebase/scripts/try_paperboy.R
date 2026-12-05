# scripts/try_paperboy.R -- paperboy-based retry pass (EXE-4).
#
# `14_try_paperboy.R` used to execute its full body on source(). Now its body
# only runs when sourced directly or when the guard option is set.
#
# Usage:
#   Rscript --vanilla old_codebase/scripts/try_paperboy.R

suppressPackageStartupMessages({
  library(here)
  library(data.table)
  library(paperboy)
})

source(here::here("old_codebase", "R", "00_config.R"))

# Trigger the guarded body in 14_try_paperboy.R
options(news_scraper.run_14_try_paperboy = TRUE)
source_module("14_try_paperboy.R", where = "get_articles")
options(news_scraper.run_14_try_paperboy = NULL)
