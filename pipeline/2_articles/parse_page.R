# ==============================================================================
# pipeline/2_articles/parse_page.R: from a response to a routed result
# ==============================================================================
#
# Purpose:   Translates old 07_response_analyzer.R + func_06_parse_html()
#            (A-25...A-31): status routing first, then for a 200 page: empty or
#            unparsable -> error; bot page -> retry; parse with the outlet's
#            rule (config.outlets.parser_choice: thesis_2025, paperboy or
#            custom); paywall flag; the augsburger-allgemeine dpa special
#            case; empty strings -> NA; route: date + text -> article (paywalled
#            teasers too); else paywall TRUE or unknown -> error
#            (paywalled_content_or_missing_fields); else -> parse_failure.
#            Q-28 fixed (Zorbey 2026-12-11): an outlet without a parser or
#            without a paywall rule gives a parse failure (repairable, its HTML
#            is stored) instead of an error; the thesis lost such pages to error.
# Inputs:    an http_perform() result, the outlet row, the loaded parsers and rules.
# Outputs:   list(outcome, route, fields, paywall, parser_path).
# Side effects: none when sourced.
# ==============================================================================

#' Load every parser an outlet set may use, once per run
#' @param outlets data.frame(domain, parser_choice) of the run's outlets
articles_load_parsers <- function(outlets) {
  sandbox <- if (any(outlets$parser_choice == "paperboy")) articles_paperboy_sandbox() else NULL
  fns <- list()
  for (i in seq_len(nrow(outlets))) {
    clean <- sub("[.].*$", "", outlets$domain[i])
    if (outlets$parser_choice[i] == "thesis_2025") fns[[outlets$domain[i]]] <- articles_load_thesis_parser(clean)
    if (outlets$parser_choice[i] == "custom") {
      fns[[outlets$domain[i]]] <- articles_load_thesis_parser(clean, here::here("config", "parsers", "custom"))
    }
  }
  list(sandbox = sandbox, functions = fns)
}

#' Path of the parser file an outlet uses (for the parser version of an article)
articles_parser_path <- function(outlet) {
  clean <- sub("[.].*$", "", outlet$domain)
  switch(outlet$parser_choice,
         thesis_2025 = file.path("config", "parsers", "thesis_2025", paste0(clean, ".R")),
         custom = file.path("config", "parsers", "custom", paste0(clean, ".R")),
         paperboy = file.path("config", "parsers", "paperboy", "deliver", outlet$paperboy_file),
         NA_character_)
}

#' Route a response (old 07 + 06)
#'
#' @param resp result of http_perform()
#' @param outlet one row of config.outlets (domain, parser_choice, paperboy_file)
#' @return list(outcome, route, fields = list(published_at, author, headline, text),
#'   paywall, parser_path)
articles_route_response <- function(resp, url, outlet, parsers, rules) {
  none <- list(published_at = as.POSIXct(NA), author = NA_character_, headline = NA_character_, text = NA_character_)
  out <- function(outcome, route, fields = none, paywall = NA) {
    list(outcome = outcome, route = route, fields = fields, paywall = paywall, parser_path = articles_parser_path(outlet))
  }
  if (!isTRUE(resp$success)) return(out("network_error", "retry"))
  if (is.na(resp$status_code)) return(out("invalid_response", "retry"))
  if (resp$status_code %in% c(404L, 410L)) return(out(paste0("http_error_", resp$status_code), "error"))
  if (resp$status_code != 200L) return(out(paste0("http_error_", resp$status_code), "retry"))

  html <- resp$body
  if (is.null(html) || is.na(html) || !nzchar(html)) return(out("empty_html_content", "error"))
  doc <- tryCatch(xml2::read_html(html), error = function(e) NULL)
  if (is.null(doc)) return(out("html_parse_failed", "error"))
  if (articles_is_bot_page(doc, rules$bot)) return(out("bot_detected", "retry"))

  no_parser <- switch(outlet$parser_choice %||% "", paperboy = is.null(parsers$sandbox),
                      thesis_2025 = , custom = is.null(parsers$functions[[outlet$domain]]), TRUE)
  no_rule <- is.null(rules$paywall[[outlet$domain]])
  res <- switch(outlet$parser_choice,
    paperboy    = articles_parse_paperboy(parsers$sandbox, outlet$domain, html, url),
    thesis_2025 = ,
    custom      = articles_parse_thesis(parsers$functions[[outlet$domain]], html),
    articles_normalise_parse_result(list(error = "no parser")))
  f <- list(published_at = res$datetime, author = res$author, headline = res$headline, text = res$text)
  paywall <- articles_detect_paywall(doc, f$text, rules$paywall[[outlet$domain]])

  # augsburger-allgemeine dpa items: headline and date, no text and no author (A-31)
  blank <- function(x) is.na(x) || !nzchar(trimws(x))
  if (outlet$domain == "augsburger-allgemeine.de" && !blank(f$headline) && !is.na(f$published_at) &&
      blank(f$text) && blank(f$author)) {
    f$text <- f$headline; f$headline <- NA_character_; f$author <- "dpa"
  }
  for (k in c("author", "headline", "text")) if (blank(f[[k]])) f[[k]] <- NA_character_

  if (!is.na(f$published_at) && !is.na(f$text)) return(out("valid", "article", f, paywall))
  if (!no_parser && !no_rule && (is.na(paywall) || isTRUE(paywall))) {     # Q-28 fixed: no parser or rule -> parse failure
    return(out("paywalled_content_or_missing_fields", "error", f, paywall))
  }
  out("parsing_failed_no_paywall", "parse_failure", f, paywall)
}
