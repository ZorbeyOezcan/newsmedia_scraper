# scripts/scrape_raw.R -- raw-request debug scraper (EXE-4).
#
# `15_scrape_raw.R` used to execute its full body on source(). Now its body
# only runs when sourced directly or when the guard option is set.
#
# Usage:
#   Rscript --vanilla old_codebase/scripts/scrape_raw.R

suppressPackageStartupMessages({
  library(here)
  library(data.table)
  library(httr2)
  library(rvest)
  library(stringr)
})

source(here::here("old_codebase", "R", "00_config.R"))

options(news_scraper.run_15_scrape_raw = TRUE)
source_module("15_scrape_raw.R", where = "get_articles")
options(news_scraper.run_15_scrape_raw = NULL)
