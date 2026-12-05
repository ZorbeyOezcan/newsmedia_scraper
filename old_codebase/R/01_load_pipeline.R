# ==============================================================================
# MODULE: 01 - PIPELINE LOADER
# ==============================================================================
#
# Single entry point for sourcing every Phase 3 module in the correct order,
# independent of the working directory.
#
# After this file is sourced, the global environment contains:
#   * `paths`                -- list of resolved project paths (from 00_config.R)
#   * every `func_NN_*()`    -- Phase 3 function
#   * `get_module_paths()`   -- path lookup helper
#   * `source_module()`      -- module loader helper
#
# Usage:
#   source(here::here("old_codebase", "R", "01_load_pipeline.R"))
#
# Side-effect-free as long as the Phase 3 modules it loads are side-effect-free
# (see EXE-4). Today `01_init.R` still runs its init_*() calls at the top level;
# once EXE-4 lands, swap the include for `01_init_functions.R`.
#
# ==============================================================================

# Config first: provides get_module_paths() and source_module().
# Resolve path to 00_config.R even if the caller's CWD is unrelated.
.loader_dir <- tryCatch(normalizePath(dirname(sys.frame(1)$ofile), mustWork = FALSE),
                        error = function(e) NA_character_)
if (is.na(.loader_dir) || !nzchar(.loader_dir)) {
  env_root <- Sys.getenv("NEWS_SCRAPER_PROJECT_ROOT", unset = "")
  if (nzchar(env_root)) {
    .loader_dir <- file.path(env_root, "old_codebase", "R")
  } else if (requireNamespace("here", quietly = TRUE)) {
    .loader_dir <- file.path(here::here(), "old_codebase", "R")
  } else {
    stop("Cannot resolve loader directory. Set NEWS_SCRAPER_PROJECT_ROOT.")
  }
}
source(file.path(.loader_dir, "00_config.R"))
paths <- get_module_paths()

message("Loading Phase 3 modules...")

# Order matters only for sibling source() calls inside modules.
# 08 is loaded before 04/07 because they reference its functions directly.
phase_3_modules <- c(
  "01_init.R",               # TODO(EXE-4): split into 01_init_functions.R + scripts/init.R
  "02_chunk_manager.R",
  "03_identity_manager.R",
  "08_domain_state_manager.R",
  "04_request_orchestrator.R",
  "05_request_executor.R",
  "06_html_parser.R",
  "07_response_analyzer.R",
  "09_storage_manager.R",
  "10_log_manager.R",
  "11_overview_manager.R"
)

for (m in phase_3_modules) {
  source_module(m, where = "get_articles")
}

message(sprintf("Loaded %d Phase 3 modules. Project paths rooted at '%s'.",
                length(phase_3_modules), paths$project))
invisible(TRUE)
