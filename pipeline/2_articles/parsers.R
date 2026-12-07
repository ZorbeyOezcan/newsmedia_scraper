# ==============================================================================
# pipeline/2_articles/parsers.R: run the parsing rules of an outlet
# ==============================================================================
#
# Purpose:   Two kinds of parsing rules live in git (config/parsers/):
#            - paperboy/: the upstream paperboy parser files, unchanged
#              (one pb_deliver_paper.<class>() per outlet). They run in a
#              sandbox environment that provides the few paperboy helpers they
#              use (s_n_list, html_search, pb_tick, %>%), so the upstream code
#              runs exactly as in the paperboy package; no brace counting.
#            - thesis_2025/: the exact parser functions the thesis scraping
#              used (old 06_parser_rules_fetched.rds, raw_code), each a
#              function(html) taking a parsed page.
#            Both return the same result as the old pipeline (A-28): a list
#            with datetime, author, headline, text (first value of each,
#            empty strings as NA) plus error and extra fields.
#            Also holds the old line-based extraction (06, A-52), used only to
#            compare upstream files with the thesis rules.
# Inputs:    paths below config/parsers/, raw HTML strings.
# Outputs:   parser results as lists.
# Side effects: none when sourced. Thesis rules call library() for rvest,
#            lubridate, jsonlite and stringr when they run (as they did).
# ==============================================================================

#' Folder of the vendored paperboy files
articles_paperboy_dir <- function() here::here("config", "parsers", "paperboy")

#' Folder of the exported thesis parsers
articles_thesis_parser_dir <- function() here::here("config", "parsers", "thesis_2025")

#' paperboy's class name of a domain (upstream classify(): drop www., . and - to _)
articles_paperboy_class <- function(domain) {
  gsub("[.-]", "_", sub("^www[.]", "", domain))
}

#' A sandbox environment with every vendored paperboy parser loaded
#'
#' Sources the vendored helpers (utils.R, html_search.R) and every
#' deliver_*.R into one environment whose parent is the base environment, so
#' the parsers only see what paperboy itself provides (plus `::` calls to
#' installed packages). Returns the environment; its parsers are named
#' pb_deliver_paper.<class>.
articles_paperboy_sandbox <- function(vendor_dir = articles_paperboy_dir()) {
  helper_dir  <- file.path(vendor_dir, "helpers")
  deliver_dir <- file.path(vendor_dir, "deliver")
  if (!dir.exists(deliver_dir)) stop("No vendored paperboy parsers in ", deliver_dir,
                                     ". Run: Rscript tools/paperboy_vendor.R")
  env <- new.env(parent = baseenv())
  # What the paperboy namespace imports or what newer upstream code expects.
  env[["%>%"]]  <- magrittr::`%>%`
  env[["%||%"]] <- function(x, y) if (is.null(x)) y else x
  env[[":="]]   <- rlang::`:=`
  # parsed as UTF-8 whatever the session's locale (launchd starts jobs without one)
  load_file <- function(path) for (e in parse(path, keep.source = FALSE, encoding = "UTF-8")) eval(e, envir = env)
  for (f in c("utils.R", "html_search.R")) load_file(file.path(helper_dir, f))
  for (f in sort(list.files(deliver_dir, pattern = "^deliver_.*[.]R$", full.names = TRUE))) load_file(f)
  env
}

#' Reduce a parser result to the old pipeline's fields (A-28)
#'
#' First value of each field; empty or whitespace-only strings become NA;
#' a character datetime is converted with lubridate::as_datetime(). Extra
#' fields a parser returns (cover image, type, ...) are kept in `extra`.
articles_normalise_parse_result <- function(res) {
  first <- function(v) {
    if (is.null(v) || length(v) == 0) return(NA)
    if (is.list(v)) v <- unlist(v, recursive = TRUE)
    if (length(v) == 0) return(NA)
    v <- v[[1]]
    if (is.character(v) && !nzchar(trimws(v))) return(NA)
    v
  }
  datetime <- first(res$datetime)
  if (is.character(datetime) && !is.na(datetime)) {
    datetime <- suppressWarnings(lubridate::as_datetime(datetime))
  }
  if (!inherits(datetime, "POSIXct")) {
    datetime <- if (length(datetime) == 1 && is.na(datetime)) as.POSIXct(NA) else
      suppressWarnings(lubridate::as_datetime(datetime))
  }
  out <- list(
    datetime = datetime,
    author   = as.character(first(res$author)),
    headline = as.character(first(res$headline)),
    text     = as.character(first(res$text)),
    error    = if (!is.null(res$error)) as.character(res$error) else NA_character_
  )
  extra_names <- setdiff(names(res), c("datetime", "author", "headline", "text", "error"))
  out$extra <- if (length(extra_names)) res[extra_names] else list()
  out
}

#' Parse one page with the vendored paperboy parser of an outlet
#'
#' @param sandbox environment from articles_paperboy_sandbox().
#' @param domain full domain, e.g. "spiegel.de".
#' @param html_raw the page as one string.
#' @param url the page URL (some parsers read x$expanded_url or x$domain).
#' @return normalised result (see articles_normalise_parse_result()); error
#'   holds the message if the parser failed or does not exist.
articles_parse_paperboy <- function(sandbox, domain, html_raw, url = NA_character_) {
  fn <- get0(paste0("pb_deliver_paper.", articles_paperboy_class(domain)),
             envir = sandbox, inherits = FALSE)
  if (is.null(fn)) {
    return(articles_normalise_parse_result(list(error = paste("No paperboy parser for", domain))))
  }
  # paperboy hands each parser one row of its data frame as a list.
  x <- list(url = url, expanded_url = url, domain = domain, status = 200L, content_raw = html_raw)
  res <- tryCatch(
    suppressWarnings(suppressMessages(fn(x, verbose = 0, pb = NULL))),
    error = function(e) list(error = paste("Parser execution error:", conditionMessage(e)))
  )
  articles_normalise_parse_result(as.list(res))
}

#' Load one exported thesis parser as a function(html)
articles_load_thesis_parser <- function(clean_name, thesis_dir = articles_thesis_parser_dir()) {
  path <- file.path(thesis_dir, paste0(clean_name, ".R"))
  if (!file.exists(path)) return(NULL)
  exprs <- parse(path, keep.source = FALSE, encoding = "UTF-8")
  fn <- eval(exprs[[length(exprs)]], envir = new.env(parent = globalenv()))
  if (!is.function(fn)) stop(path, " does not evaluate to a function")
  fn
}

#' Parse one page with a thesis parser (old 06 behaviour)
articles_parse_thesis <- function(parser, html_raw) {
  if (is.null(parser)) {
    return(articles_normalise_parse_result(list(error = "No thesis parser")))
  }
  res <- tryCatch({
    doc <- xml2::read_html(html_raw)
    suppressWarnings(suppressMessages(parser(doc)))
  }, error = function(e) list(error = paste("Parser execution error:", conditionMessage(e))))
  articles_normalise_parse_result(as.list(res))
}

#' TRUE if a normalised result has what routes a page to the corpus (A-30)
articles_result_has_date_and_text <- function(res) {
  !is.na(res$datetime) && !is.na(res$text) && nzchar(trimws(res$text))
}

# ---------------------------------------------------------------------------
# The old extraction (06 setup_parser_rules, A-52), kept to compare versions
# ---------------------------------------------------------------------------

#' Extract a deliver file's body the way the thesis code did
#'
#' Line-based, exactly like old 06: find `pb_deliver_paper.<x> <- function(`,
#' count braces from the first `{`, take the lines in between, drop lines
#' with pb_tick(x, verbose, pb) and with read_html(. Returns the lines, or
#' NULL if the extraction fails (as it would have in the old code).
articles_old_extract_body <- function(lines) {
  start <- grep("pb_deliver_paper\\.[^ ]+ <- function\\(", lines)[1]
  if (is.na(start)) return(NULL)
  open_rel <- grep("\\{", lines[start:length(lines)])[1]
  if (is.na(open_rel)) return(NULL)
  open <- start + open_rel - 1
  balance <- 0
  close <- 0
  for (i in open:length(lines)) {
    balance <- balance + lengths(regmatches(lines[i], gregexpr("\\{", lines[i]))) -
      lengths(regmatches(lines[i], gregexpr("\\}", lines[i])))
    if (balance == 0) { close <- i; break }
  }
  if (close == 0 || close - open < 2) return(NULL)
  body <- lines[(open + 1):(close - 1)]
  body <- body[!grepl("pb_tick\\(x, verbose, pb\\)", body)]
  body[!grepl("read_html\\s*\\(", body)]
}

#' The parser body embedded in a thesis raw_code (between "tryCatch({" and
#' the final list(datetime = datetime, ...) the old wrapper added)
articles_thesis_rule_body <- function(raw_code) {
  start <- regexpr("tryCatch\\(\\{", raw_code)
  end   <- regexpr("\\n\\s*list\\(\\s*\\n\\s*datetime = datetime", raw_code)
  if (start < 0 || end < 0 || end <= start) return(NA_character_)
  substr(raw_code, start + attr(start, "match.length"), end - 1)
}

#' Normalise code text for comparison: no comments, no whitespace, |> as %>%
articles_normalise_code <- function(text) {
  text <- paste(text, collapse = "\n")
  text <- gsub("(^|\\n)\\s*#[^\\n]*", "\\1", text, perl = TRUE)  # whole-line comments
  text <- gsub("|>", "%>%", text, fixed = TRUE)
  gsub("\\s+", "", text, perl = TRUE)
}
