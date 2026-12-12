# ==============================================================================
# pipeline/2_articles/rules.R: bot-page and paywall detection (old 06, A-27, A-29)
# ==============================================================================
#
# Purpose:   Loads config/rules/paywall.yaml and config/rules/bot_detection.yaml
#            and applies them exactly like old func_06_parse_html():
#            - bot page: any CSS selector; any phrase (case-insensitive) in the
#              title + body text; any script pattern (case-sensitive) in the
#              concatenated script src + inline code;
#            - paywall: special_detection text_length -> TRUE iff the trimmed
#              text has 300 to 500 characters; has_paywall TRUE -> TRUE iff a CSS
#              (':' escaped) or meta marker matches (a broken selector is skipped);
#              has_paywall FALSE -> FALSE; unknown or no rule -> NA.
# Inputs:    the rule files; a parsed page (xml2 document).
# Outputs:   TRUE / FALSE / NA.
# Side effects: none when sourced.
# ==============================================================================

#' Load the paywall and bot rules (stops if a file is missing, as old A-50)
articles_load_rules <- function(dir = here::here("config", "rules")) {
  pw_path <- file.path(dir, "paywall.yaml"); bot_path <- file.path(dir, "bot_detection.yaml")
  for (p in c(pw_path, bot_path)) if (!file.exists(p)) stop("FATAL: rule file not found: ", p)
  pw <- config_read_yaml(pw_path)$rules
  rules <- list(paywall = setNames(pw, vapply(pw, `[[`, "", "domain")),
                bot = config_read_yaml(bot_path),
                paths = list(paywall = "config/rules/paywall.yaml", bot = "config/rules/bot_detection.yaml"))
  rules$broken_selectors <- articles_broken_selectors(rules)
  rules
}

#' Selectors in the rule files that rvest cannot parse (A-29: skipped, but reported as run warnings)
#' @return data.frame(domain, kind, selector); domain "bot" for the bot rules
articles_broken_selectors <- function(rules) {
  doc <- xml2::read_html("<html><body><p>x</p></body></html>")
  broken <- function(sel) inherits(tryCatch(rvest::html_elements(doc, sel), error = function(e) e), "error")
  rows <- list()
  for (d in names(rules$paywall)) {
    m <- rules$paywall[[d]]$markers
    for (sel in unlist(m$css_selectors)) if (broken(gsub(":", "\\\\:", sel))) rows[[length(rows) + 1]] <- c(d, "paywall_css", sel)
    for (sel in unlist(m$meta_tags)) if (broken(sel)) rows[[length(rows) + 1]] <- c(d, "paywall_meta", sel)
  }
  for (sel in unlist(rules$bot$css_selectors)) if (broken(sel)) rows[[length(rows) + 1]] <- c("bot", "bot_css", sel)
  if (!length(rows)) return(data.frame(domain = character(), kind = character(), selector = character()))
  setNames(as.data.frame(do.call(rbind, rows)), c("domain", "kind", "selector"))
}

#' TRUE if the page is a challenge / captcha page (A-27)
articles_is_bot_page <- function(doc, bot) {
  for (sel in unlist(bot$css_selectors)) {
    if (length(tryCatch(rvest::html_elements(doc, sel), error = function(e) list())) > 0) return(TRUE)
  }
  title <- rvest::html_text(rvest::html_element(doc, "title"))
  body  <- rvest::html_text(rvest::html_element(doc, "body"))
  combined <- paste(title, body)
  for (k in unlist(bot$text_keywords)) {
    if (isTRUE(stringr::str_detect(combined, stringr::fixed(k, ignore_case = TRUE)))) return(TRUE)
  }
  scripts <- rvest::html_elements(doc, "script")
  script_text <- paste(rvest::html_attr(scripts, "src"), rvest::html_text(scripts), collapse = " ")
  for (p in unlist(bot$js_patterns)) {
    if (isTRUE(stringr::str_detect(script_text, stringr::fixed(p)))) return(TRUE)
  }
  FALSE
}

#' Paywall flag of a page (A-29): TRUE, FALSE or NA (unknown)
articles_detect_paywall <- function(doc, text, rule) {
  if (is.null(rule)) return(NA)
  if (identical(rule$special_detection, "text_length")) {
    if (is.null(text) || is.na(text)) return(FALSE)
    n <- nchar(trimws(text))
    return(n >= 300 && n <= 500)
  }
  if (is.null(rule$has_paywall)) return(NA)
  if (!isTRUE(rule$has_paywall)) return(FALSE)
  if (isTRUE(rule$all_paywall)) return(TRUE)                         # Q-27 fixed: every article is paywalled (freiepresse)
  markers <- rule$markers
  checkable <- c(unlist(markers$css_selectors), unlist(markers$meta_tags), unlist(markers$script_blocks))
  if (!length(checkable)) return(NA)                                 # Q-27 fixed: a paywall without markers is unknown, not free
  for (sel in unlist(markers$css_selectors)) {
    hit <- tryCatch(length(rvest::html_elements(doc, gsub(":", "\\\\:", sel))) > 0, error = function(e) FALSE)
    if (hit) return(TRUE)
  }
  for (sel in unlist(markers$meta_tags)) {
    hit <- tryCatch(length(rvest::html_elements(doc, sel)) > 0, error = function(e) FALSE)
    if (hit) return(TRUE)
  }
  if (length(unlist(markers$script_blocks))) {                       # Q-27 fixed: script markers were never checked
    code <- paste(rvest::html_text(rvest::html_elements(doc, "script")), collapse = "\n")
    for (pt in unlist(markers$script_blocks)) if (isTRUE(grepl(pt, code, ignore.case = TRUE))) return(TRUE)
  }
  FALSE   # markers to check, none on this page: free
}
