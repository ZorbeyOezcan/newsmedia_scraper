library(paperboy)

# Load path configuration (single source of truth: R/00_config.R)
if (!exists("get_module_paths")) source(here::here("old_codebase", "R", "00_config.R"))
paths <- get_module_paths()
# [EXE-3] was: source("/Users/zorbeyozcan/newsmedia_scraper/code/link_scraper/r/parse_error_analysis/parse_error_inspector.R")
source(here::here("old_codebase", "R", "parsing_debug", "01_parse_error_inspector.R"))


####

overview <- create_parse_error_overview()

####

# spiegel.de: 

# analyze and load fully 
analyze_parse_error("spiegel.de")

load_parse_error("spiegel.de")

sample_htmls("spiegel.de", 10)

show_parse_rules("spiegel.de")

# Testen nach neuer search html func in 06: 

# Testen 
parse_html_local("spiegel_sample")
analyze_parse_error(spiegel_sample_parsed_local, original = FALSE)
# Klappt 

# jetzt auf alle: 
parse_html_local("spiegel_parse_error")

# Testen: 
analyze_parse_error(spiegel_parse_error_parsed_local, original = FALSE)

# In den output hauen 
fill_results("spiegel_parse_error_parsed_local")



