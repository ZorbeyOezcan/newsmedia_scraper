# ==============================================================================
# core/exclusions.R: which links the exclusion rules hit (old 12, A-42)
# ==============================================================================
#
# Purpose:   Applies config/rules/exclusions.yaml to links exactly as old
#            12_data_cleaner.R matched them, but records EVERY hit (the old
#            code kept only the first reason per URL: exact, then path, then
#            special; Q-36):
#            - exact_url: the URL (normalised) is in exact_urls;
#            - http_410: the link's request returned HTTP 410;
#            - path_rule: one label per fragment that matches a link of that
#              outlet (full URLs reduced to their path; applied: false skipped).
#              Q-35 fixed (Zorbey 2026-12-11; exclusion_path_pattern): a fragment
#              is literal text that starts at the beginning of a path segment
#              and, unless it ends in "/" or "-", also ends at a segment boundary.
#              The thesis matched it as a regex anywhere after the domain, so
#              bnn.de's "ort" hit "sport" and "ortenau", rollingstone.de's
#              "club" every article slug with "club";
#            - special_rule: the rule's regex, for links of the listed outlets.
#            In core/ because two stages need the same matcher (CLAUDE.md
#            section 5.1): the cleaning stage writes the labels
#            (pipeline/3_cleaning/run.R); the links stage only counts the clean
#            links it finds, for the live progress (APP-8, Zorbey 2026-12-10).
#            Moved here from pipeline/3_cleaning/rules.R on 2026-12-10
#            (clean_* -> exclusion_*), logic unchanged.
# Inputs:    data.frame(link_id, url, domain); the rules; link ids with HTTP 410.
# Outputs:   data.frame(link_id, rule_kind, rule_key).
# Side effects: none.
# ==============================================================================

#' Read config/rules/exclusions.yaml
exclusion_load_rules <- function(path = here::here("config", "rules", "exclusions.yaml")) {
  if (!file.exists(path)) stop("FATAL: rule file not found: ", path)
  r <- config_read_yaml(path)
  r$exact_urls <- unlist(r$exact_urls)
  r
}

#' The same URL normalisation as links.normalize_url()
exclusion_normalize_url <- function(u) sub("/$", "", trimws(u))

#' The regex of one path fragment of an outlet (Q-35 fixed, 2026-12-11)
#'
#' Literal (\\Q...\\E), at the start of a path segment (any depth); a fragment that does not end in
#' "/" or "-" must end where its segment ends ("ort" hits /ort/x, not /sport/ or /ortenau/).
#' @param thesis TRUE: the thesis matcher instead (regex anywhere after the domain), only to tell which old labels
#'   the fix lifts (pipeline/3_cleaning/run.R)
exclusion_path_pattern <- function(domain, fragment, thesis = FALSE) {
  host <- gsub("\\.", "\\\\.", domain)
  if (thesis) return(sprintf("^https?://(www\\.)?%s/.*?(%s)", host, fragment))
  end <- if (grepl("[/-]$", fragment)) "" else "(?=[/?#]|$)"
  sprintf("^https?://(www\\.)?%s/(?:[^/?#]*/)*?\\Q%s\\E%s", host, fragment, end)
}

#' Every rule hit on a set of links
#' @param thesis_paths TRUE: path fragments with the thesis matcher (see exclusion_path_pattern)
exclusion_rule_hits <- function(links, rules, gone410 = numeric(), thesis_paths = FALSE) {
  out <- list()
  add <- function(ids, kind, key) if (length(ids)) out[[length(out) + 1L]] <<- data.frame(link_id = ids, rule_kind = kind, rule_key = key)
  exact <- unique(exclusion_normalize_url(rules$exact_urls))
  hit <- links$url %in% exact
  add(links$link_id[hit], "exact_url", links$url[hit])
  if (isTRUE(rules$http_410)) add(links$link_id[links$link_id %in% gone410], "http_410", rep("http_410", sum(links$link_id %in% gone410)))
  by_domain <- split(seq_len(nrow(links)), links$domain)
  for (r in rules$path_rules) {
    if (identical(r$applied, FALSE) || !length(r$paths)) next
    rows <- by_domain[[r$domain]]
    if (!length(rows)) next
    frags <- sub("^/", "", sub("^https?://[^/]+/", "", unlist(r$paths)))
    for (f in unique(frags)) {
      m <- rows[stringr::str_detect(links$url[rows], exclusion_path_pattern(r$domain, f, thesis = thesis_paths))]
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

#' TRUE for each URL of one outlet that no URL-based rule hits (exact, path, special)
#'
#' http_410 is not checked: it needs the article request, which a links run has
#' not made yet (the cleaning job adds that label later).
#' @param urls normalised URLs of one outlet
#' @param domain the outlet's full domain ("spiegel.de")
exclusion_is_clean <- function(urls, domain, rules) {
  if (!length(urls)) return(logical())
  hits <- exclusion_rule_hits(data.frame(link_id = seq_along(urls), url = urls, domain = domain, stringsAsFactors = FALSE), rules)
  !seq_along(urls) %in% hits$link_id
}
