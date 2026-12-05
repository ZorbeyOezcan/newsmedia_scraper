# EXE-6: read-only smoke test
#
# Purpose: verify the pipeline loads with the current folder layout AND that
# the overview module reproduces the inventory numbers. Nothing is written to
# `data/`.
#
# Run with:
#   Rscript --vanilla old_codebase/scripts/exe6_smoke_test.R
#
# Reused as a regression check for STY and ROB commits.

suppressPackageStartupMessages({
  library(here)
  library(data.table)
  library(ggplot2)
})

message("here::here() -> ", here::here())

source(here::here("old_codebase", "R", "00_config.R"))
p <- get_module_paths()

cat("\n=== PATH CONFIG (data root: ", p$data, ") ===\n", sep = "")
for (k in c("input", "output", "discarded", "config", "logs", "chunks", "parse_error")) {
  cat(sprintf("  %-14s %s\n", k, p[[k]]))
}

# --- 1. input.rds exists and has expected counts ---------------------------
input_file <- file.path(p$input, "input.rds")
stopifnot("input.rds not found" = file.exists(input_file))
dt <- readRDS(input_file)
setDT(dt)

stats <- dt[, .(
  total       = .N,
  processed   = sum(processed),
  error       = sum(error),
  retry       = sum(retry),
  parse_error = sum(parse_error),
  todo        = sum(!processed & !error & !retry & !parse_error)
)]

cat("\n=== INPUT.RDS flag counts ===\n")
print(stats)

# --- 2. overview module loads + runs without touching data -----------------
source(here::here("old_codebase", "R", "get_articles", "11_overview_manager.R"))
cat("\n=== PROGRESS REPORT (func_11_generate_progress_report) ===\n")
report <- func_11_generate_progress_report()

# --- 3. compare to inventory ------------------------------------------------
expected <- list(processed = 319609, error = 2720, retry = 401, parse_error = 2, todo = 139)
got <- as.list(stats)[names(expected)]

mismatch <- vapply(names(expected), function(k) !identical(got[[k]], as.integer(expected[[k]])), logical(1))

cat("\n=== INVENTORY COMPARISON ===\n")
cat(sprintf("%-14s %10s %10s %s\n", "flag", "expected", "got", "status"))
for (k in names(expected)) {
  cat(sprintf("%-14s %10d %10d %s\n",
              k, expected[[k]], got[[k]],
              if (mismatch[[k]]) "MISMATCH" else "OK"))
}

if (any(mismatch)) {
  stop("Smoke test FAILED: at least one flag count differs from the inventory.")
} else {
  cat("\nSmoke test PASSED. Pipeline is loadable, read-only inventory reproduces.\n")
}
