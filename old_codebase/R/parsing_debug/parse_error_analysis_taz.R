
# Load path configuration (single source of truth: R/00_config.R)
if (!exists("get_module_paths")) source(here::here("old_codebase", "R", "00_config.R"))
paths <- get_module_paths()
# all other links are Photos and can be deleted. 
# 

parse_error_taz <- readRDS(file.path(paths$parse_error, "taz.de_parse_error.rds"))

# Print them into the cosole to exclude them via data Cleaner
cat(paste0('"', parse_error_taz$url, '",'), sep = "\n")