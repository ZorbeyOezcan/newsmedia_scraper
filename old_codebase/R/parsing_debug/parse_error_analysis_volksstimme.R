
# Load path configuration (single source of truth: R/00_config.R)
if (!exists("get_module_paths")) source(here::here("old_codebase", "R", "00_config.R"))
paths <- get_module_paths()
# all other links are NAvigational and can be deleted. 
# 

parse_error_volksstimme <- readRDS(file.path(paths$parse_error, "volksstimme.de_parse_error.rds"))

# Print them into the cosole to exclude them via data Cleaner
cat(paste0('"', parse_error_volksstimme$url, '",'), sep = "\n")