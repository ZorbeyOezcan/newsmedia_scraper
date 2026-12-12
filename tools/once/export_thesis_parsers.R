# ==============================================================================
# tools/export_thesis_parsers.R: the thesis parsers out of the RDS, into git
# ==============================================================================
#
# Purpose:   The parsers the thesis scraping used exist only as raw_code
#            strings inside data/get_articles_data/config/06_parser_rules_fetched.rds
#            (53 outlets; several hand-edited, e.g. bild, epochtimes,
#            nordkurier, t3n). This tool writes each one unchanged to
#            config/parsers/thesis_2025/<clean_name>.R, so they are readable,
#            diffable and reproducible (TODO ART-1, A-52), plus MANIFEST.yaml.
#            Where the _local copy differs (wiwo), it is kept as
#            variants/<clean_name>_local.R; the production run used _fetched.
# Inputs:    read-only: 06_parser_rules_fetched.rds, 06_parser_rules_fetched_local.rds,
#            data/get_articles_data/input/all_links_filtered_by_date.rds (domains)
# Outputs:   config/parsers/thesis_2025/ (overwritten on every run)
# Run:       Rscript tools/once/export_thesis_parsers.R [--overwrite]
# Status:    ONE-TIME TOOL (ran 2026-12-05, ART-1; moved to tools/once/ on 2026-12-12).
#            The thesis parsers are frozen (never edited); a re-run deletes and rewrites them
#            with new dates in their headers, so it refuses while MANIFEST.yaml exists unless --overwrite.
# ==============================================================================

data_cfg   <- here::here("data", "get_articles_data", "config")
fetched_rd <- file.path(data_cfg, "06_parser_rules_fetched.rds")
local_rd   <- file.path(data_cfg, "06_parser_rules_fetched_local.rds")
links_rd   <- here::here("data", "get_articles_data", "input", "all_links_filtered_by_date.rds")
target     <- here::here("config", "parsers", "thesis_2025")

export_thesis_parsers <- function() {
  if (!file.exists(fetched_rd)) stop("Missing ", fetched_rd)
  if (file.exists(file.path(target, "MANIFEST.yaml")) && !"--overwrite" %in% commandArgs(trailingOnly = TRUE)) {
    stop("config/parsers/thesis_2025/ is the frozen export of 2026-12-05; use --overwrite if you really mean to rewrite it.")
  }
  rules  <- readRDS(fetched_rd)
  locals <- if (file.exists(local_rd)) readRDS(local_rd) else list()
  domains <- unique(readRDS(links_rd)$domain_url)
  clean_to_domain <- setNames(domains, sub("[.].*$", "", domains))

  dir.create(file.path(target, "variants"), recursive = TRUE, showWarnings = FALSE)
  unlink(list.files(target, pattern = "[.]R$", full.names = TRUE, recursive = TRUE))

  write_rule <- function(path, clean, domain, raw_code, origin) {
    header <- c(
      sprintf("# Parser of %s (%s) exactly as the thesis scraping used it.", domain, clean),
      sprintf("# Source: %s, element \"%s\", field raw_code; exported %s by tools/export_thesis_parsers.R.",
              origin, clean, format(Sys.Date())),
      "# Derived from the paperboy package (github.com/JBGruber/paperboy, GPL-3; see config/parsers/paperboy/COPYING).",
      "# Do not edit: this file documents what produced the thesis corpus. Fixes go to config/parsers/custom/.",
      "# Interface (old 06_html_parser.R): function(html) takes a page parsed with xml2/rvest and returns",
      "# list(datetime, author, headline, text[, error]).",
      "")
    writeLines(c(header, raw_code), path, useBytes = TRUE)
  }

  entries <- lapply(sort(names(rules)), function(clean) {
    r <- rules[[clean]]
    domain <- if (clean %in% names(clean_to_domain)) clean_to_domain[[clean]] else NA_character_
    path <- file.path(target, paste0(clean, ".R"))
    write_rule(path, clean, domain, r$raw_code, basename(fetched_rd))
    differs <- !is.null(locals[[clean]]) && !identical(locals[[clean]]$raw_code, r$raw_code)
    if (differs) {
      write_rule(file.path(target, "variants", paste0(clean, "_local.R")), clean, domain,
                 locals[[clean]]$raw_code, basename(local_rd))
    }
    # the file must evaluate to a function, as the old code expected
    fn <- eval(parse(path, keep.source = FALSE)[[1]], envir = new.env(parent = globalenv()))
    stopifnot(is.function(fn))
    list(
      clean_name        = clean,
      domain            = domain,
      file              = basename(path),
      raw_code_sha256   = digest::digest(r$raw_code, algo = "sha256", serialize = FALSE),
      extraction_success = isTRUE(r$success),
      uses_json         = isTRUE(r$uses_json),
      has_complex_logic = isTRUE(r$has_complex_logic),
      local_variant     = if (differs) file.path("variants", paste0(clean, "_local.R")) else NA
    )
  })
  manifest <- list(
    source = list(
      fetched = list(file = sub(paste0(here::here(), "/"), "", fetched_rd),
                     sha256 = digest::digest(file = fetched_rd, algo = "sha256")),
      local   = list(file = sub(paste0(here::here(), "/"), "", local_rd),
                     sha256 = if (file.exists(local_rd)) digest::digest(file = local_rd, algo = "sha256") else NA),
      exported_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")),
    note = "The parsers of the thesis corpus (scraped 2025-06-28 to 2025-12-19). The production run read the _fetched file; variants/ holds a _local copy where it differs.",
    parsers = entries
  )
  yaml::write_yaml(manifest, file.path(target, "MANIFEST.yaml"))
  cat(sprintf("Exported %d thesis parsers (%d local variants) to %s\n", length(entries),
              sum(!is.na(vapply(entries, function(e) as.character(e$local_variant), ""))),
              sub(paste0(here::here(), "/"), "", target)))
  missing <- vapply(entries, function(e) is.na(e$domain), TRUE)
  if (any(missing)) warning("No domain found for: ", paste(vapply(entries[missing], `[[`, "", "clean_name"), collapse = ", "))
  invisible(entries)
}

status <- tryCatch({ export_thesis_parsers(); 0L },
                   error = function(e) { message("Export failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
