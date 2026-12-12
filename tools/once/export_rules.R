# ==============================================================================
# tools/export_rules.R: paywall and bot-detection rules out of the RDS (ART-2)
# ==============================================================================
#
# Purpose:   One-off export of the thesis rules, unchanged, into readable files:
#              config/rules/paywall.yaml        per outlet (full domain): has_paywall
#                                               (true/false/null = unknown), markers,
#                                               all_paywall flag, special detection
#                                               (volksstimme: text length 300-500)
#              config/rules/bot_detection.yaml  12 CSS selectors, 14 phrases, 9 script patterns
#            The RDS already holds the result of old setup_paywall_rules(),
#            hardcoded overrides included (noz, bild, shz, epochtimes, wiwo,
#            freiepresse, volksstimme; A-51). Known quirk kept as it is (Q-27):
#            has_paywall TRUE without markers yields paywall FALSE on parse.
# Inputs:    read-only: data/get_articles_data/config/06_paywall_rules_generated.rds,
#            06_bot_detection_rules.rds; config/parsers/thesis_2025/MANIFEST.yaml (clean name -> domain)
# Outputs:   the two YAML files (overwritten)
# Run:       Rscript tools/once/export_rules.R [--overwrite]
# Status:    ONE-TIME TOOL (ran 2026-12-06, ART-2; moved to tools/once/ on 2026-12-12).
#            paywall.yaml has been edited since (Q-27 header, later rule decisions): it
#            refuses while the files exist unless --overwrite.
# ==============================================================================

source(here::here("core", "load.R"))   # config_read_yaml() (the tool called it without loading core)
project_load()

export_rules <- function() {
  targets <- here::here("config", "rules", c("paywall.yaml", "bot_detection.yaml"))
  if (any(file.exists(targets)) && !"--overwrite" %in% commandArgs(trailingOnly = TRUE)) {
    stop("config/rules/paywall.yaml and bot_detection.yaml exist and are edited by hand since 2026-12-06; use --overwrite if you really mean it.")
  }
  cfg <- here::here("data", "get_articles_data", "config")
  pw  <- readRDS(file.path(cfg, "06_paywall_rules_generated.rds"))
  bot <- readRDS(file.path(cfg, "06_bot_detection_rules.rds"))
  man <- config_read_yaml(here::here("config", "parsers", "thesis_2025", "MANIFEST.yaml"))$parsers
  domain_of <- setNames(vapply(man, `[[`, "", "domain"), vapply(man, `[[`, "", "clean_name"))
  rules <- lapply(sort(names(pw)), function(clean) {
    r <- pw[[clean]]
    markers <- r$paywall_markers
    out <- list(domain = unname(domain_of[clean]), legacy_key = clean,
                has_paywall = if (is.na(r$has_paywall)) NULL else isTRUE(r$has_paywall))
    if (isTRUE(r$is_all_paywall)) out$all_paywall <- TRUE
    if (!is.null(r$special_detection)) out$special_detection <- r$special_detection
    if (length(markers)) out$markers <- lapply(markers, as.list)
    out
  })
  if (anyNA(vapply(rules, function(r) r$domain %||% NA_character_, ""))) stop("A paywall rule has no domain")
  dir.create(here::here("config", "rules"), showWarnings = FALSE)
  hdr <- function(what, lines) c(sprintf("# config/rules/%s", what),
    sprintf("# Exported %s by tools/export_rules.R from the thesis RDS (unchanged). Edit by hand from now on;", format(Sys.Date())),
    "# a change is a methodological change (note it in CLAUDE.md section 8).", lines, "")
  writeLines(c(hdr("paywall.yaml: paywall detection per outlet (A-29, A-51)", c(
    "# has_paywall: true = check the markers; false = never paywalled; missing = unknown (paywall NA).",
    "# A page with date and text is an article either way (paywall flag set); without them, paywall true or",
    "# unknown routes it to error, false to parse_failure (A-30). special_detection text_length: paywalled",
    "# if the text has 300 to 500 characters (volksstimme). Only css_selectors and meta_tags are checked; other",
    "# marker types (faz.net: text_keywords) are ignored, as in the thesis code (Q-27, kept until ART-8).")),
    yaml::as.yaml(list(rules = rules), indent.mapping.sequence = TRUE)),
    here::here("config", "rules", "paywall.yaml"), useBytes = TRUE)
  writeLines(c(hdr("bot_detection.yaml: challenge and captcha pages (A-27)", c(
    "# A page matching any selector, any phrase (case-insensitive, in title + body text) or any script",
    "# pattern (case-sensitive, in script src + inline code) is a bot page: route retry, counts for rotation.")),
    yaml::as.yaml(list(css_selectors = as.list(bot$css_selectors), text_keywords = as.list(bot$text_keywords),
                       js_patterns = as.list(bot$js_patterns)))),
    here::here("config", "rules", "bot_detection.yaml"), useBytes = TRUE)
  cat(sprintf("Exported %d paywall rules and %d/%d/%d bot rules.\n", length(rules),
              length(bot$css_selectors), length(bot$text_keywords), length(bot$js_patterns)))
}

status <- tryCatch({ export_rules(); 0L }, error = function(e) { message("Export failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
