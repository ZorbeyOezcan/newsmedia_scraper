# ==============================================================================
# tools/export_exclusions.R: the thesis exclusion rules out of 12_data_cleaner.R (CLEAN-1)
# ==============================================================================
#
# Purpose:   One-off export of the cleaning rules of old
#            old_codebase/R/get_articles/12_data_cleaner.R into
#            config/rules/exclusions.yaml, unchanged, bugs included (CLEAN-3
#            fixes them as separate, methodological changes):
#              - path_rules: the 49 `<domain>_excluded_links` vectors as written
#                (regex fragments, unanchored; full URLs are reduced to their
#                path when applied, as the old "safe" version did). The
#                `businessinsider` vector lacked the suffix and was never
#                applied: exported with applied: false.
#              - exact_urls: the `excluded_links` vector (1,567 URLs).
#              - special_rules: mdr, rp-online, taz, br, newsflash24/rtl (one
#                path segment), tag24 (two path segments), as regexes.
#              - http_410: every URL that ever returned HTTP 410.
#            The file is PARSED, and only those assignments are evaluated: the
#            cleanup in the old file (which runs on source) is never executed.
# Inputs:    old_codebase/R/get_articles/12_data_cleaner.R (read only)
# Outputs:   config/rules/exclusions.yaml (overwritten)
# Run:       Rscript tools/once/export_exclusions.R [--overwrite]
# Status:    ONE-TIME TOOL (ran 2026-12-06, CLEAN-1; moved to tools/once/ on 2026-12-12).
#            exclusions.yaml has been edited by hand since (CLEAN-3, Q-35 fixes): a re-run
#            would put the thesis bugs back, so it refuses while the file exists unless --overwrite.
# ==============================================================================

export_exclusions <- function() {
  target <- here::here("config", "rules", "exclusions.yaml")
  if (file.exists(target) && !"--overwrite" %in% commandArgs(trailingOnly = TRUE)) {
    stop("config/rules/exclusions.yaml exists and is edited by hand since 2026-12-06 (CLEAN-3); use --overwrite if you really mean it.")
  }
  src <- here::here("old_codebase", "R", "get_articles", "12_data_cleaner.R")
  exprs <- parse(src, keep.source = FALSE)
  env <- new.env(parent = baseenv())
  picked <- character()
  for (e in exprs) {
    if (!is.call(e) || !identical(e[[1]], as.name("<-"))) next
    lhs <- as.character(e[[2]])
    if (!grepl("_excluded_links$|^excluded_links$|^businessinsider$", lhs)) next
    rhs <- e[[3]]
    if (!is.call(rhs) || !identical(rhs[[1]], as.name("c"))) stop("Unexpected definition of ", lhs)
    assign(lhs, eval(rhs, env), envir = env)                     # c("...", ...) of strings only
    picked <- c(picked, lhs)
  }
  vecs <- setdiff(picked, "excluded_links")
  rules <- lapply(sort(vecs), function(v) {
    applied <- grepl("_excluded_links$", v)
    domain <- if (applied) sub("_excluded_links$", "", v) else paste0(v, ".de")
    out <- list(domain = domain, legacy_name = v)
    if (!applied) out$applied <- FALSE
    out$paths <- as.list(unname(get(v, envir = env)))
    out
  })
  exact <- unique(unname(get("excluded_links", envir = env)))
  special <- list(
    list(key = "mdr_index_html", domains = list("mdr.de"), pattern = "index\\.html$"),
    list(key = "rp_online_media", domains = list("rp-online.de"), pattern = "_bid-|_vid-|_iid-"),
    list(key = "taz_t5_or_column", domains = list("taz.de"), pattern = "/!t5|taz\\.de/Kolumne-"),
    list(key = "br_kontakt", domains = list("br.de"), pattern = "kontakt"),
    list(key = "one_path_segment", domains = list("newsflash24.de", "rtl.de"),
         pattern = "^https?://(?:www\\.)?(newsflash24\\.de|rtl\\.de)/[^/]+/?$"),
    list(key = "tag24_two_path_segments", domains = list("tag24.de"), pattern = "^https?://[^/]+(/[^/]*){2}$"))
  head <- c("# config/rules/exclusions.yaml: links that are not articles (old 12_data_cleaner.R, A-42...A-46)",
    sprintf("# Exported %s by tools/export_exclusions.R, unchanged, bugs included (fixes: TODO CLEAN-3, methodological).", Sys.Date()),
    "# Edit by hand from now on; a change is a methodological change (note it in CLAUDE.md section 8).",
    "# The cleaning job (jobs/run_cleaning.R) labels every link a rule hits; nothing is deleted.",
    "# - path_rules: per outlet, regex fragments matched anywhere in the path:",
    "#     ^https?://(www\\.)?<domain>/.*?(<fragment>|...)  and the link belongs to <domain>.",
    "#   A full URL in the list is reduced to its path first (as the old code did). applied: false = never used.",
    "# - exact_urls: exact URLs (compared after the usual normalisation: trimmed, no trailing slash).",
    "# - special_rules: a regex on the URL, for links of the listed outlets.",
    "# - http_410: true = every link whose request returned HTTP 410 (from ops.requests).", "")
  body <- yaml::as.yaml(list(http_410 = TRUE, path_rules = rules, special_rules = special, exact_urls = as.list(exact)),
                        indent.mapping.sequence = TRUE)
  writeLines(c(head, body), here::here("config", "rules", "exclusions.yaml"), useBytes = TRUE)
  cat(sprintf("Exported %d path-rule vectors (%d fragments, %d never applied), %d exact URLs, %d special rules.\n",
              length(rules), sum(lengths(lapply(rules, `[[`, "paths"))), sum(!grepl("_excluded_links$", vecs)),
              length(exact), length(special)))
}

status <- tryCatch({ export_exclusions(); 0L }, error = function(e) { message("Export failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
