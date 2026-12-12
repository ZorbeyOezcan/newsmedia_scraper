# ==============================================================================
# pipeline/1_links/url_dates.R: outlet-specific date formats in sitemap URLs (LINKS-15)
# ==============================================================================
#
# Purpose:   Zorbey 2026-12-11 ("just fix that"): watson.de dates its sitemap
#            files by ISO week (sitemap.xml?date=YYYYWW). The general URL-date
#            patterns (links_url_date_patterns(), dates.R) read weeks 01-12 as
#            months and find no date in weeks 13-53, so a January-March window
#            skipped real weeks without fetching them. A global week pattern is
#            impossible (YYYYWW and YYYYMM look the same), so such formats are
#            rules per outlet in config/rules/sitemap_url_dates.yaml:
#            - links_url_date_rules: read and check the rules;
#            - links_date_check_url_outlet: the outlet's rules first, then the
#              general check (links_date_check_url) for every URL none of them
#              matches; same result shape as links_date_check_url;
#            - links_iso_week_range: Monday and Sunday of an ISO 8601 week.
#            The run attaches the rules to its date patterns (pats$outlet_rules,
#            run.R), so every caller that passes ctx$date_patterns (the sort of
#            sitemapindex children, the input exclusions, the Wayback backfill)
#            uses them. Without rules (the default pats) nothing changes.
# Inputs:    URLs, the outlet's domain, the window, the rules.
# Outputs:   list(decision, reason, detected_date, matched_pattern, start_date, end_date).
# Side effects: none (links_url_date_rules reads one YAML file).
# ==============================================================================

#' Read config/rules/sitemap_url_dates.yaml
#' @return named list (by domain) of rules, each list(pattern, unit)
links_url_date_rules <- function(path = here::here("config", "rules", "sitemap_url_dates.yaml")) {
  if (!file.exists(path)) stop("FATAL: rule file not found: ", path)
  y <- config_read_yaml(path)$outlets %||% list()
  units <- c("iso_week")
  lapply(stats::setNames(names(y), names(y)), function(domain) {
    lapply(y[[domain]], function(r) {
      if (is.null(r$pattern) || !nzchar(r$pattern)) stop(path, ": a rule of ", domain, " has no pattern")
      if (!isTRUE(r$unit %in% units)) stop(path, ": unit of a ", domain, " rule must be one of ", paste(units, collapse = ", "))
      groups <- tryCatch(ncol(stringr::str_match("", r$pattern)) - 1L, error = function(e) {
        stop(path, ": invalid pattern for ", domain, ": ", conditionMessage(e))
      })
      if (groups != 2L) stop(path, ": a ", domain, " pattern needs exactly two capture groups (year, number)")
      list(pattern = r$pattern, unit = r$unit)
    })
  })
}

#' Monday and Sunday of ISO 8601 week `week` of `year`; NA (both) if that week does not exist
links_iso_week_range <- function(year, week) {
  year <- as.integer(year); week <- as.integer(week)
  na <- as.Date(c(NA, NA))
  if (is.na(year) || is.na(week) || week < 1L || week > 53L) return(na)
  jan4 <- as.Date(sprintf("%04d-01-04", year))                       # always in week 1
  iso_wday <- (as.integer(jan4) + 3L) %% 7L + 1L                     # 1 = Monday (1970-01-01 was a Thursday)
  monday <- jan4 - (iso_wday - 1L) + 7L * (week - 1L)
  if (as.integer(format(monday + 3L, "%Y")) != year) return(na)      # a week belongs to the year of its Thursday
  c(monday, monday + 6L)
}

#' Date check of a sitemap URL with the outlet's own rules first (see the header)
#'
#' @param domain the outlet's domain (config.outlets.domain); NA or no rules: the general check only
#' @param pats links_url_date_patterns(), optionally with $outlet_rules = links_url_date_rules()
#' @return as links_date_check_url()
links_date_check_url_outlet <- function(url, domain, date_from, date_to, pats = links_url_date_patterns()) {
  rules <- if (length(domain) == 1L && !is.na(domain)) pats$outlet_rules[[domain]] else NULL
  if (length(rules) && length(url) == 1L && !is.na(url) && nzchar(url)) {
    u <- tolower(url)
    for (r in rules) {
      m <- stringr::str_match(u, r$pattern)
      if (is.na(m[1, 1])) next
      range <- switch(r$unit, iso_week = links_iso_week_range(m[1, 2], m[1, 3]))
      if (anyNA(range)) {                                            # no real date: undated, fetched (fail-open)
        return(list(decision = "proceed", reason = "no_date", detected_date = as.Date(NA), matched_pattern = NA_character_,
                    start_date = as.Date(NA), end_date = as.Date(NA)))
      }
      out <- list(detected_date = range[1], matched_pattern = paste0("outlet_", r$unit), start_date = range[1], end_date = range[2])
      inside <- range[1] <= as.Date(date_to) && range[2] >= as.Date(date_from)
      return(c(list(decision = if (inside) "proceed" else "exclude", reason = if (inside) "in_range" else "out_of_range"), out))
    }
  }
  links_date_check_url(url, date_from, date_to, pats)
}
