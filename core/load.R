# ==============================================================================
# core/load.R: load all new code (core/ and pipeline/) in a fixed order
# ==============================================================================
#
# Purpose:   The one way jobs, tools and tests load the project's functions
#            (TODO ARCH-6). Sources every file in core/ (alphabetical), then
#            every stage folder in pipeline/ in stage order (1_links,
#            2_articles, 3_cleaning, 4_analysis), each file alphabetically.
#            Before sourcing anything it parses all files and stops if a
#            function name is defined twice (CLAUDE.md section 11a: R would
#            silently keep only the last definition).
# Inputs:    the project root (here::here()).
# Outputs:   the functions, in the given environment (default: global).
# Side effects: none when sourced; project_load() defines functions.
# Usage:     source(here::here("core", "load.R")); project_load()
# ==============================================================================

#' The code files of the project, in load order
project_code_files <- function(root = here::here()) {
  core <- sort(list.files(file.path(root, "core"), pattern = "[.]R$", full.names = TRUE))
  core <- core[basename(core) != "load.R"]
  stages <- sort(list.dirs(file.path(root, "pipeline"), recursive = FALSE))
  pipeline <- unlist(lapply(stages, function(d) sort(list.files(d, pattern = "[.]R$", full.names = TRUE))))
  c(core, pipeline)
}

#' Every top-level function definition in the given files
#' @return data.frame(name, file)
project_defined_functions <- function(files) {
  rows <- lapply(files, function(f) {
    exprs <- parse(f, keep.source = FALSE, encoding = "UTF-8")
    names <- vapply(exprs, function(e) {
      if (is.call(e) && (identical(e[[1]], as.name("<-")) || identical(e[[1]], as.name("="))) &&
          is.name(e[[2]]) && is.call(e[[3]]) && identical(e[[3]][[1]], as.name("function"))) {
        as.character(e[[2]])
      } else NA_character_
    }, "")
    names <- names[!is.na(names)]
    if (length(names) == 0) return(NULL)
    data.frame(name = names, file = f, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' Load core/ and pipeline/; stop on a duplicate function name
#' @param envir where the functions go (default: the global environment)
#' @return the loaded files, invisibly
project_load <- function(envir = globalenv(), root = here::here()) {
  files <- c(file.path(root, "core", "load.R"), project_code_files(root))
  defs <- project_defined_functions(files)
  dup <- defs[defs$name %in% defs$name[duplicated(defs$name)], ]
  if (nrow(dup) > 0) {
    stop("Function names defined more than once:\n  ",
         paste(sprintf("%s in %s", dup$name, sub(paste0("^", root, "/"), "", dup$file)), collapse = "\n  "))
  }
  # parsed as UTF-8 whatever the session's locale (launchd starts jobs without one; dates.R has umlauts)
  for (f in files[-1]) for (e in parse(f, keep.source = FALSE, encoding = "UTF-8")) eval(e, envir = envir)
  invisible(files[-1])
}
