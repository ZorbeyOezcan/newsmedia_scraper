# ==============================================================================
# pipeline/1_links/dates.R: the two date checks of the sitemap crawl (L-10, L-11)
# ==============================================================================
#
# Purpose:   Verbatim translations of old 02_urlset_scraper.Rmd Step 5:
#            - links_date_check_lastmods (step_5_1_date_check_urlset_func):
#              any <lastmod> inside the window -> proceed / in_range; no valid
#              lastmod -> proceed / no_lastmod_found (fail-open); else exclude /
#              out_of_range.
#            - links_date_check_url (step_5_2_date_check_link_func): ten date
#              patterns in the lower-cased URL, the match with the smallest start
#              wins (ties: pattern order below), month granularity, year-only =
#              whole year; overlap with the window -> proceed / in_range, else
#              exclude / out_of_range; no match -> proceed / no_date.
#            Q-05 and Q-06 fixed (Zorbey 2026-12-11; the thesis read "apr" as June,
#            German long names as month 13, and accepted "months" 13-31 in the
#            compact day-month-year pattern): month names map through a table,
#            the compact pattern takes days 01-31 and months 01-12. An impossible
#            date still returns proceed / no_date (fail-open; the old code
#            stopped with an error and retried that sitemap forever).
#            - links_file_edited_later (new, Zorbey 2026-12-11, TODO LINKS-11):
#              a sitemap file whose URL date range overlaps the window but whose
#              lastmods lie after that range lists articles of the window that
#              were edited later; such a file is kept although its lastmod check
#              says out_of_range (links.population() counts these links too).
# Inputs:    URL text or lastmod strings; the window as Date.
# Outputs:   list(decision, reason, detected_date, matched_pattern, start_date, end_date).
# Side effects: none.
# ==============================================================================

#' Date check of a urlset from its <lastmod> texts (old step_5_1)
links_date_check_lastmods <- function(lastmods, date_from, date_to) {
  d <- as.Date(gsub("T.*", "", lastmods), format = "%Y-%m-%d")
  d <- d[!is.na(d)]
  if (length(d) == 0) return(list(decision = "proceed", reason = "no_lastmod_found", detected_date = as.Date(NA)))
  inside <- d >= date_from & d <= date_to
  if (any(inside)) return(list(decision = "proceed", reason = "in_range", detected_date = min(d[inside])))
  list(decision = "exclude", reason = "out_of_range", detected_date = as.Date(NA))
}

#' Does a sitemap file of the window list articles edited after the file's own date range?
#'
#' @param file_range the file's URL date range c(url_date_from, url_date_to) (NA if its URL has no date)
#' @param d the file's lastmod dates (Date, NAs dropped)
#' @param date_from,date_to the window
#' @return TRUE if the range overlaps the window and at least one lastmod lies after both the range and the window
links_file_edited_later <- function(file_range, d, date_from, date_to) {
  if (length(file_range) != 2 || anyNA(file_range) || !length(d)) return(FALSE)
  file_range[1] <= date_to && file_range[2] >= date_from && any(d > file_range[2] & d > date_to)
}

#' The URL date patterns of old step_5_2, in the old order (the order breaks ties)
links_url_date_patterns <- function() {
  sep <- "[-_\\/]"
  short <- c("jan", "feb", "mär", "mae", "mar", "apr", "mai", "may", "jun", "jul", "aug", "sep", "okt", "oct", "nov", "dez", "dec")
  long <- c("january", "february", "march", "april", "may", "june", "july", "august", "september", "october", "november", "december",
            "januar", "februar", "märz", "maerz", "april", "mai", "juni", "juli", "august", "september", "oktober", "november", "dezember")
  months <- paste0("(", paste(c(short, long), collapse = "|"), ")")
  list(
    patterns = list(
      ymd_sep        = paste0("(?<!\\d)((?:19|20)\\d{2})", sep, "(0[1-9]|1[0-2])", sep, "(0[1-9]|[12][0-9]|3[01])(?!\\d)"),
      ymd_compact    = "(?<!\\d)((?:19|20)\\d{2})(0[1-9]|1[0-2])(0[1-9]|[12][0-9]|3[01])(?!\\d)",
      dmy_sep        = paste0("(?<!\\d)(0[1-9]|[12][0-9]|3[01])", sep, "(0[1-9]|1[0-2])", sep, "((?:19|20)\\d{2})(?!\\d)"),
      dmy_compact    = "(?<!\\d)(0[1-9]|[12][0-9]|3[01])(0[1-9]|1[0-2])((?:19|20)\\d{2})(?!\\d)",   # Q-06 fixed
      month_year     = paste0("(?<!\\d)([1-9]|0[1-9]|1[0-2])", sep, "((?:19|20)\\d{2})(?!\\d)"),
      year_month     = paste0("(?<!\\d)((?:19|20)\\d{2})", sep, "(0[1-9]|1[0-2])(?!\\d)"),
      ym_compact     = "(?<!\\d)((?:19|20)\\d{2})(0[1-9]|1[0-2])(?!\\d)",
      monthname_year = paste0(months, "(20\\d{2}|19\\d{2})"),
      year_monthname = paste0("(20\\d{2}|19\\d{2})", months),
      year_only      = "(?<!\\d)((?:19|20)\\d{2})(?!\\d)"),
    month_names = c(short, long), n_short = length(short),
    month_number = c(jan = 1, feb = 2, "m\u00e4r" = 3, mae = 3, mar = 3, apr = 4, mai = 5, may = 5, jun = 6, jul = 7, aug = 8,   # Q-05 fixed
                     sep = 9, okt = 10, oct = 10, nov = 11, dez = 12, dec = 12,
                     january = 1, february = 2, march = 3, april = 4, june = 6, july = 7, august = 8, september = 9,
                     october = 10, november = 11, december = 12, januar = 1, februar = 2, "m\u00e4rz" = 3, maerz = 3,
                     juni = 6, juli = 7, oktober = 10, dezember = 12))
}

#' Date check of a sitemap URL (old step_5_2)
links_date_check_url <- function(url, date_from, date_to, pats = links_url_date_patterns()) {
  none <- list(decision = "proceed", reason = "no_date", detected_date = as.Date(NA), matched_pattern = NA_character_,
               start_date = as.Date(NA), end_date = as.Date(NA))
  if (is.null(url) || length(url) != 1 || is.na(url) || !nzchar(url)) return(none)
  u <- tolower(url)
  starts <- vapply(pats$patterns, function(p) {
    loc <- stringr::str_locate(u, p)[1, 1]
    if (is.na(loc)) NA_integer_ else as.integer(loc)
  }, 1L)
  if (all(is.na(starts))) return(none)
  name <- names(pats$patterns)[which.min(starts)]          # first occurrence; ties -> earlier pattern
  parts <- stringr::str_match(u, pats$patterns[[name]])
  ym <- function(y, m) as.Date(sprintf("%04d-%02d-01", as.integer(y), as.integer(m)), format = "%Y-%m-%d")   # NA if impossible
  month_of <- function(nm) unname(pats$month_number[tolower(nm)])   # Q-05 fixed: a table, not the old index
  start <- switch(name,
    ymd_sep = , ymd_compact = ym(parts[1, 2], parts[1, 3]),
    dmy_sep = , dmy_compact = ym(parts[1, 4], parts[1, 3]),
    month_year = ym(parts[1, 3], parts[1, 2]),
    year_month = , ym_compact = ym(parts[1, 2], parts[1, 3]),
    monthname_year = ym(parts[1, 3], month_of(parts[1, 2])),
    year_monthname = ym(parts[1, 2], month_of(parts[1, 3])),
    year_only = as.Date(sprintf("%04d-01-01", as.integer(parts[1, 2]))))
  if (is.na(start)) return(none)                            # impossible month: the old code stopped here (Q-05, Q-06)
  end <- if (name == "year_only") as.Date(sprintf("%04d-12-31", as.integer(parts[1, 2]))) else
    seq(start, by = "1 month", length.out = 2)[2] - 1
  label <- c(ymd_sep = "ymd", dmy_sep = "dmy", year_month = "ym", year_monthname = "ym_monthname")[name]
  out <- list(detected_date = start, matched_pattern = if (is.na(label)) name else unname(label), start_date = start, end_date = end)
  if (start <= date_to && end >= date_from) c(list(decision = "proceed", reason = "in_range"), out)
  else c(list(decision = "exclude", reason = "out_of_range"), out)
}
