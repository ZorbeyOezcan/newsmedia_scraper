# ==============================================================================
# MODULE: 00 - PROJECT CONFIGURATION & PATH RESOLUTION
# ==============================================================================
#
# Single source of truth for every path the pipeline reads or writes.
# Replaces the ten scattered `get_module_paths()` definitions that used to
# live in individual modules. Honors two overrides so test runs can use a
# sandbox data root without touching the real `data/`:
#
#   * env var   NEWS_SCRAPER_DATA_ROOT
#   * R option  options(news_scraper.data_root = "/path/to/sandbox")
#
# Resolution order: env var -> R option -> `<project_root>/data`.
#
# Usage from any module:
#   if (!exists("get_module_paths")) source(here::here("old_codebase", "R", "00_config.R"))
#   paths <- get_module_paths()
#
# For sourcing sibling modules (04 -> 08, 01_parse_error_inspector -> 06 etc.),
# use `source_module("09_storage_manager.R")` instead of bare `source()`.
#
# ==============================================================================

if (!requireNamespace("here", quietly = TRUE)) {
  stop("Package 'here' is required. Install with `renv::restore()` or `install.packages('here')`.")
}

# ---- Root resolution --------------------------------------------------------

.ns_project_root <- function() {
  env_root <- Sys.getenv("NEWS_SCRAPER_PROJECT_ROOT", unset = "")
  if (nzchar(env_root)) return(normalizePath(env_root, mustWork = TRUE))
  # Prefer here::here(), but fall back to walking up from this file so the
  # loader works even when CWD is unrelated and the user has not set the
  # NEWS_SCRAPER_PROJECT_ROOT env var.
  tryCatch(here::here(),
           error = function(e) {
             # last resort: the config file knows its own path via sys.frame
             this_file <- tryCatch(normalizePath(sys.frame(1)$ofile, mustWork = FALSE),
                                   error = function(e) NA_character_)
             if (!is.na(this_file) && nzchar(this_file)) {
               return(normalizePath(file.path(dirname(this_file), ".."), mustWork = FALSE))
             }
             stop("Cannot resolve project root. Set NEWS_SCRAPER_PROJECT_ROOT or run from a project with an .Rproj file.")
           })
}

.ns_data_root <- function() {
  env_data <- Sys.getenv("NEWS_SCRAPER_DATA_ROOT", unset = "")
  if (nzchar(env_data)) return(normalizePath(env_data, mustWork = FALSE))
  opt_data <- getOption("news_scraper.data_root", default = NULL)
  if (!is.null(opt_data) && nzchar(opt_data)) {
    return(normalizePath(opt_data, mustWork = FALSE))
  }
  file.path(.ns_project_root(), "data")
}

# ---- Public API -------------------------------------------------------------

#' Project path list (single source of truth)
#'
#' Keys map to the current `data/` layout (post Dec 2025 restructure).
#' Several keys point to the same directory where legacy code expects an
#' alias (e.g. `config` == `parsing_config`): kept for backward compat so
#' existing module code works without rewriting every call site.
get_module_paths <- function() {
  project <- .ns_project_root()
  data    <- .ns_data_root()
  articles <- file.path(data, "get_articles_data")
  links    <- file.path(data, "get_links_data")

  list(
    # Root pointers
    project        = project,
    data           = data,

    # R source (for sibling module sourcing)
    r_root         = file.path(project, "old_codebase", "R"),
    r_get_articles = file.path(project, "old_codebase", "R", "get_articles"),
    r_get_links    = file.path(project, "old_codebase", "R", "get_links"),
    r_parsing_debug = file.path(project, "old_codebase", "R", "parsing_debug"),

    # Phase 3 - article scraping
    input          = file.path(articles, "input"),
    config         = file.path(articles, "config"),
    parsing_config = file.path(articles, "config"),
    logs           = file.path(articles, "logs"),
    chunks         = file.path(articles, "logs", "chunks"),
    chunk_inputs   = file.path(articles, "logs", "chunks"),
    chunk_outputs  = file.path(articles, "output", "final_data"),
    output         = file.path(articles, "output", "final_data"),
    discarded      = file.path(articles, "output", "discarded"),
    paperboy_git   = file.path(articles, "config", "paperboy_git"),

    # Phase 1 and 2 - link acquisition
    sitemap_data   = file.path(links, "01_sitemap_scraper_data"),
    urlset_data    = file.path(links, "02_urlset_scraper_data"),
    urlset_post    = file.path(links, "03_urlset_scraper_post_processing"),

    # Parse-error debug store (per-domain HTML snapshots)
    parse_error    = file.path(data, "parsing_debug_error"),

    # Codebook (schema validation in 01_init.R)
    codebook       = file.path(articles, "logs", "codebook.xlsx")
  )
}

#' Source another R module by filename, resolved to its known location.
#'
#' Replaces bare `source("08_domain_state_manager.R")` calls that depended
#' on the current working directory.
source_module <- function(filename, where = c("get_articles", "get_links", "parsing_debug")) {
  where <- match.arg(where)
  paths <- get_module_paths()
  dir_key <- switch(where,
                    "get_articles"   = "r_get_articles",
                    "get_links"      = "r_get_links",
                    "parsing_debug"  = "r_parsing_debug")
  full <- file.path(paths[[dir_key]], filename)
  if (!file.exists(full)) stop("Module not found: ", full)
  sys.source(full, envir = globalenv())
  invisible(full)
}

#' Reset path overrides (for tests)
reset_data_root <- function() {
  Sys.unsetenv("NEWS_SCRAPER_DATA_ROOT")
  options(news_scraper.data_root = NULL)
  invisible(get_module_paths()$data)
}

#' Point the pipeline at a sandbox data root (for dry runs / tests)
use_data_root <- function(path) {
  path <- normalizePath(path, mustWork = FALSE)
  options(news_scraper.data_root = path)
  invisible(get_module_paths()$data)
}
