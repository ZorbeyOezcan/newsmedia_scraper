# ==============================================================================
# pipeline/3_cleaning/rules.R: which links the exclusion rules hit (old 12, A-42)
# ==============================================================================
#
# Purpose:   Applies config/rules/exclusions.yaml to links exactly as old
#            12_data_cleaner.R matched them, but records EVERY hit (the old
#            code kept only the first reason per URL: exact, then path, then
#            special; Q-36):
#            - exact_url: the URL (normalised) is in exact_urls;
#            - http_410: the link's request returned HTTP 410;
#            - path_rule: one label per fragment that matches
#              ^https?://(www\.)?<domain>/.*?(<fragment>) for a link of that
#              outlet (fragments are regexes, unanchored, as in the thesis;
#              full URLs reduced to their path; applied: false skipped);
#            - special_rule: the rule's regex, for links of the listed outlets.
# Inputs:    data.frame(link_id, url, domain); the rules; link ids with HTTP 410.
# Outputs:   data.frame(link_id, rule_kind, rule_key).
# Side effects: none.
# ==============================================================================

#' Read config/rules/exclusions.yaml
clean_load_rules <- function(path = here::here("config", "rules", "exclusions.yaml")) {
  if (!file.exists(path)) stop("FATAL: rule file not found: ", path)
  r <- config_read_yaml(path)
  r$exact_urls <- unlist(r$exact_urls)
  r
}

#' The same URL normalisation as links.normalize_url()
clean_normalize_url <- function(u) sub("/$", "", trimws(u))

#' Every rule hit on a set of links
clean_rule_hits <- function(links, rules, gone410 = numeric()) {
  out <- list()
  add <- function(ids, kind, key) if (length(ids)) out[[length(out) + 1L]] <<- data.frame(link_id = ids, rule_kind = kind, rule_key = key)
  exact <- unique(clean_normalize_url(rules$exact_urls))
  hit <- links$url %in% exact
  add(links$link_id[hit], "exact_url", links$url[hit])
  if (isTRUE(rules$http_410)) add(links$link_id[links$link_id %in% gone410], "http_410", rep("http_410", sum(links$link_id %in% gone410)))
  by_domain <- split(seq_len(nrow(links)), links$domain)
  for (r in rules$path_rules) {
    if (identical(r$applied, FALSE) || !length(r$paths)) next
    rows <- by_domain[[r$domain]]
    if (!length(rows)) next
    host <- gsub("\\.", "\\\\.", r$domain)
    frags <- sub("^/", "", sub("^https?://[^/]+/", "", unlist(r$paths)))
    for (f in unique(frags)) {
      pat <- sprintf("^https?://(www\\.)?%s/.*?(%s)", host, f)
      m <- rows[stringr::str_detect(links$url[rows], pat)]
      add(links$link_id[m], "path_rule", rep(paste0(r$domain, ": ", f), length(m)))
    }
  }
  for (s in rules$special_rules) {
    rows <- unlist(by_domain[unlist(s$domains)], use.names = FALSE)
    if (!length(rows)) next
    m <- rows[stringr::str_detect(links$url[rows], s$pattern)]
    add(links$link_id[m], "special_rule", rep(s$key, length(m)))
  }
  if (!length(out)) return(data.frame(link_id = numeric(), rule_kind = character(), rule_key = character()))
  unique(do.call(rbind, out))
}
