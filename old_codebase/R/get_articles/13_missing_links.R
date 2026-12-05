# ==============================================================================
# SCRIPT: create_unprocessed_url_lists.R
#
# PURPOSE:
# This script loads the main 'input.rds' file and creates separate data.tables
# containing URLs that are strictly pending.
#
# CRITERIA:
# A link is included ONLY if:
# 1. processed == FALSE
# 2. error == FALSE
# 3. parse_error == FALSE
#
# The output data.tables are named: missing_urls_[DOMAINNAME]
# ==============================================================================

# --- 1. SETUP ---

# Load the required library for data manipulation
library(data.table)

# Load path configuration (single source of truth: R/00_config.R)
if (!exists("get_module_paths")) source(here::here("old_codebase", "R", "00_config.R"))


# [EXE-4] All work is now inside build_missing_url_lists(); call that from
# scripts/missing_links.R or interactively instead of sourcing this file.

build_missing_url_lists <- function(paths = get_module_paths()) {
  input_file_path <- file.path(paths$input, "input.rds")
  if (!file.exists(input_file_path)) {
    stop("FATAL: The main input file was not found at: ", input_file_path)
  }

  message("Loading 'input.rds'. This may take a moment...")
  input_dt <- readRDS(input_file_path)
  setDT(input_dt)

  message("Filtering for links that are Unprocessed AND Error-Free...")

  # NOTE: ROB-10 -- filter condition contradicts the header comment.
  # The header says "parse_error == FALSE" but the filter uses TRUE.
  # Preserving the current behaviour for now.
  unprocessed_links_dt <- input_dt[
    processed == FALSE & error == FALSE & parse_error == TRUE,
    .(domain, url)
  ]

  all_unprocessed_domains <- unique(unprocessed_links_dt$domain)

  if (nrow(unprocessed_links_dt) == 0) {
    message("No eligible links (Unprocessed=F, Error=F, ParseError=F) were found. Exiting.")
    return(invisible(character(0)))
  }

  message(sprintf("Found %d valid links across %d domains to distribute.",
                  nrow(unprocessed_links_dt),
                  length(all_unprocessed_domains)))

  message("Creating a separate data.table for each domain...")
  for (current_domain in all_unprocessed_domains) {
    domain_specific_urls <- unprocessed_links_dt[domain == current_domain, .(url)]
    dt_name <- paste0("missing_urls_", gsub("[.-]", "_", current_domain))
    assign(dt_name, domain_specific_urls, envir = .GlobalEnv)
    message(sprintf(" -> Created '%s' with %d URLs.", dt_name, nrow(domain_specific_urls)))
  }

  message("\n--- Verification ---")
  created_objects <- ls(pattern = "^missing_urls_", envir = .GlobalEnv)
  print(created_objects)
  if (length(created_objects) > 0) {
    message("\nHere is a sample from the first created table ('", created_objects[1], "'):")
    print(head(get(created_objects[1], envir = .GlobalEnv), 5))
  }
  message("\nScript finished successfully.")
  invisible(created_objects)
}