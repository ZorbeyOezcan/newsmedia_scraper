# ==============================================================================
# tools/verify_links_translation.R: does the new links stage decide like the thesis code?
# ==============================================================================
#
# Purpose:   Read-only check for LINKS-1 ("selection behaviour identical to the
#            thesis") on the stored thesis crawl state, without any request:
#            1. string filter and URL-date check (pipeline/1_links/dates.R,
#               config/rules/sitemap_filters.yaml) against the decisions in the
#               thesis progression tables (children excluded by string / by URL
#               date vs children that were fetched);
#            2. link extraction (links_extract_urlset) on every stored urlset
#               against all_links.rds (same links, same lastmod and publication
#               dates per urlset).
#            Prints a report; writes nothing.
# Inputs:    data/get_links_data/02_urlset_scraper_data/sitemap_id_*_{progression,output}_dt.rds,
#            data/get_links_data/03_urlset_scraper_post_processing/all_links.rds (read only)
# Run:       Rscript tools/once/verify_links_translation.R
# Status:    ONE-TIME TOOL (ran 2026-12-06, LINKS-1; moved to tools/once/ on 2026-12-12).
#            Since the methodological fixes of 2026-12-11 (Q-05/06, Q-11/12, Q-19) it
#            reports those differences by design. A general offline "impact of a rule
#            change" check is planned for the diagnosis tab (TODO DIAG-9).
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

verify_links <- function() {
  library(data.table)
  from <- as.Date("2025-01-01"); to <- as.Date("2025-02-23")
  p2 <- here::here("data", "get_links_data", "02_urlset_scraper_data")
  pattern <- paste(unlist(config_read_yaml(here::here("config", "rules", "sitemap_filters.yaml"))$excluded_strings), collapse = "|")
  pats <- links_url_date_patterns()

  # 1. filters on children of sitemapindexes
  pf <- list.files(p2, pattern = "^sitemap_id_[0-9]+_progression_dt[.]rds$", full.names = TRUE)
  prog <- rbindlist(lapply(pf, function(f) readRDS(f)[, .(layer_1_url, current_url, parent_url_id, root_tag, processing_status,
                                                          pagination_group_status)]), fill = TRUE)
  kids <- prog[parent_url_id != 0 & !is.na(parent_url_id)]
  kids[, by_string := stringr::str_detect(current_url, pattern)]
  kids[, url_check := vapply(current_url, function(u) links_date_check_url(u, from, to, pats)$reason, "")]
  kids[, old := fcase(processing_status == "excluded_by_string", "string",
                      processing_status == "excluded_by_date" & root_tag == "unknown" & !pagination_group_status %in% "aborted", "url_date",
                      root_tag %in% c("urlset", "sitemapindex"), "fetched", default = "other")]
  cat("1. Child sitemaps in the thesis crawl:", nrow(kids), "\n")
  print(kids[, .N, by = old][order(-N)])
  s_miss <- kids[old == "string" & !by_string]
  d_miss <- kids[old == "url_date" & (by_string | url_check != "out_of_range")]
  f_miss <- kids[old == "fetched" & (by_string | url_check == "out_of_range")]
  cat(sprintf("   excluded by string in the thesis, new filter disagrees: %d\n", nrow(s_miss)))
  cat(sprintf("   excluded by URL date in the thesis, new check disagrees:  %d\n", nrow(d_miss)))
  cat(sprintf("   fetched in the thesis, new rules would have excluded:     %d (Wayback additions skip the filters, Q-19)\n", nrow(f_miss)))
  for (x in list(s_miss, d_miss, f_miss)) if (nrow(x)) print(utils::head(x[, .(current_url, processing_status, by_string, url_check)], 5))

  # 2. link extraction
  of <- list.files(p2, pattern = "^sitemap_id_[0-9]+_output_dt[.]rds$", full.names = TRUE)
  al <- readRDS(here::here("data", "get_links_data", "03_urlset_scraper_post_processing", "all_links.rds"))
  al <- as.data.table(al)[, .(layer_1_url, urlset_url, result_link, lastmod_date = as.Date(lastmod_date), pub_date = as.Date(pub_date))]
  mine <- rbindlist(lapply(of, function(f) {
    o <- readRDS(f)
    rbindlist(lapply(seq_len(nrow(o)), function(i) {
      raw <- o$urlset_content[i]
      if (is.na(raw) || !nzchar(raw)) return(NULL)
      doc <- tryCatch(xml2::read_xml(raw), error = function(e) NULL)
      if (is.null(doc)) return(NULL)
      ex <- links_extract_urlset(doc)
      if (!nrow(ex)) return(NULL)
      data.table(layer_1_url = o$layer_1_url[i], urlset_url = o$urlset_url[i], result_link = ex$url_as_found,
                 lastmod_date = ex$lastmod_date, pub_date = ex$publication_date)
    }))
  }), fill = TRUE)
  keys <- c("layer_1_url", "urlset_url")
  both <- intersect(unique(mine[, paste(layer_1_url, urlset_url)]), unique(al[, paste(layer_1_url, urlset_url)]))
  m <- mine[paste(layer_1_url, urlset_url) %in% both]; a <- al[paste(layer_1_url, urlset_url) %in% both]
  cat("\n2. Link extraction: stored urlsets", uniqueN(mine[, ..keys]), "| in all_links.rds", uniqueN(al[, ..keys]),
      "| compared", length(both), "\n")
  cat(sprintf("   rows: new %d, thesis %d\n", nrow(m), nrow(a)))
  m[, k := paste(layer_1_url, urlset_url, result_link, lastmod_date, pub_date)]
  a[, k := paste(layer_1_url, urlset_url, result_link, lastmod_date, pub_date)]
  tm <- table(m$k); ta <- table(a$k)
  only_new <- setdiff(names(tm), names(ta)); only_old <- setdiff(names(ta), names(tm))
  cat(sprintf("   rows only in the new extraction: %d; only in the thesis: %d\n", length(only_new), length(only_old)))
  if (length(only_new)) print(utils::head(only_new, 5))
  if (length(only_old)) print(utils::head(only_old, 5))
  cat(sprintf("   urlsets only in all_links.rds (retry pass; its urlsets were never saved to disk): %d\n",
              length(setdiff(unique(al[, paste(layer_1_url, urlset_url)]), both))))
  invisible(NULL)
}

status <- tryCatch({ verify_links(); 0L }, error = function(e) { message("Check failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
