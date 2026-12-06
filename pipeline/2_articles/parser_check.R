# ==============================================================================
# pipeline/2_articles/parser_check.R: robustness check of the parsing rules
# ==============================================================================
#
# Purpose:   Every parsing rule comes from the paperboy package
#            (github.com/JBGruber/paperboy). This file checks those rules:
#            1. upstream: fetch the current paperboy and compare every parser
#               file with the vendored copy in config/parsers/paperboy/
#               (changed, new or removed upstream);
#            2. static: every vendored file parses, defines exactly one
#               pb_deliver_paper.<class>, and flags what a parser needs or
#               what the old line-based extraction would have broken;
#            3. thesis: compare each thesis parser (config/parsers/thesis_2025/)
#               with the paperboy code it came from (custom or not, changed
#               upstream since or not; method of docs/context/
#               paperboy_check_2026-12-05.md);
#            4. samples: run the thesis parser and the vendored paperboy
#               parser on stored pages (no new requests) and count how often
#               each finds a date and a text.
#            It never changes a rule: adopting an upstream change is a
#            decision (TODO ART-7). Also holds the helpers that vendor
#            paperboy (tools/paperboy_vendor.R).
# Inputs:    vendored files, optional upstream clone, optional baseline clone
#            (the 2025 copy the thesis rules came from), stored sample pages.
# Outputs:   data frames; jobs/run_parser_check.R stores them in
#            ops.parser_checks.
# Side effects: none when sourced. articles_fetch_paperboy() clones from
#            GitHub into a temporary folder.
# ==============================================================================

articles_paperboy_repo <- function() "https://github.com/JBGruber/paperboy.git"

#' Shallow-clone paperboy into a temporary folder
#' @return list(dir, commit, commit_date) or an error
articles_fetch_paperboy <- function(ref = NULL, dest = tempfile("paperboy_")) {
  args <- c("clone", "--quiet", "--depth", "1")
  if (!is.null(ref)) args <- c(args, "--branch", ref)
  status <- system2("git", c(args, articles_paperboy_repo(), shQuote(dest)), stdout = FALSE, stderr = FALSE)
  if (!identical(status, 0L) || !dir.exists(file.path(dest, "R"))) {
    stop("Could not clone ", articles_paperboy_repo(), " (network?)")
  }
  git <- function(...) system2("git", c("-C", shQuote(dest), ...), stdout = TRUE)
  list(dir = dest,
       commit = git("rev-parse", "HEAD"),
       commit_date = git("log", "-1", "--format=%cI"))
}

#' The "Available Scrapers" table of a paperboy README
#' @return data.frame(domain, readme_status, author)
articles_paperboy_readme_table <- function(readme_path) {
  lines <- readLines(readme_path, warn = FALSE, encoding = "UTF-8")
  pat <- "^\\| ([^|]+?) \\| !\\[\\]\\(https://img\\.shields\\.io/badge/status-([a-z]+)-[^)]*\\) \\| ([^|]*) \\|"
  hit <- regmatches(lines, regexec(pat, lines))
  hit <- hit[lengths(hit) > 0]
  author <- vapply(hit, `[`, "", 4)
  author <- trimws(sub("^\\[@?([^]]+)\\].*$", "\\1", author))
  data.frame(
    domain        = tolower(trimws(vapply(hit, `[`, "", 2))),
    readme_status = vapply(hit, `[`, "", 3),
    author        = author,
    stringsAsFactors = FALSE
  )
}

#' Inventory of the parser files in a folder of deliver_*.R files
#' @return data.frame(file, class (the one defined as a function), classes (all
#'   classes the file defines, aliases included, e.g. us_cnn_com in
#'   deliver_cnn_com.R), n_methods, parses, sha256, body_norm_sha256,
#'   uses_json, has_complex_logic, extra_outputs, needs, static_issues)
articles_parser_inventory <- function(deliver_dir) {
  files <- sort(list.files(deliver_dir, pattern = "^deliver_.*[.]R$", full.names = TRUE))
  rows <- lapply(files, function(f) {
    lines <- readLines(f, warn = FALSE, encoding = "UTF-8")
    text  <- paste(lines, collapse = "\n")
    methods <- regmatches(text, gregexpr("(?m)^pb_deliver_paper\\.([A-Za-z0-9_]+)\\s*<-\\s*function", text, perl = TRUE))[[1]]
    classes <- sub("^pb_deliver_paper\\.([A-Za-z0-9_]+).*$", "\\1", methods)
    assigned <- regmatches(text, gregexpr("(?m)^\\s*pb_deliver_paper\\.([A-Za-z0-9_]+)\\s*<-", text, perl = TRUE))[[1]]
    all_classes <- unique(c(classes, sub("^\\s*pb_deliver_paper\\.([A-Za-z0-9_]+).*$", "\\1", assigned)))
    parses  <- !inherits(tryCatch(parse(text = text, keep.source = FALSE), error = function(e) e), "error")
    body_old <- articles_old_extract_body(lines)
    # s_n_list(...) arguments beyond the four core fields
    sn <- regmatches(text, regexpr("s_n_list\\(([^()]|\\([^()]*\\))*\\)", text, perl = TRUE))
    sn_args <- if (length(sn)) trimws(strsplit(sub("^s_n_list\\((.*)\\)$", "\\1", gsub("\\s+", " ", sn)), ",")[[1]]) else character()
    sn_args <- sub("\\s*=.*$", "", sn_args)
    extra <- setdiff(sn_args[nzchar(sn_args)], c("datetime", "author", "headline", "text"))
    needs <- c(
      if (grepl("x\\$expanded_url", text)) "x$expanded_url",
      if (grepl("x\\$domain", text)) "x$domain",
      if (grepl("purrr::", text, fixed = TRUE)) "purrr",
      if (grepl("%||%", text, fixed = TRUE)) "%||%",
      if (grepl("jsonlite::", text, fixed = TRUE)) "jsonlite"
    )
    n_read_html <- lengths(regmatches(text, gregexpr("read_html\\s*\\(", text)))
    issue <- c(
      if (is.null(body_old)) "old extraction fails",
      if (n_read_html > 1) "old extraction drops a second read_html() line",
      if (length(extra) > 0) "old 4-argument s_n_list() wrapper would fail (extra outputs)",
      if (any(c("x$expanded_url", "x$domain") %in% needs)) "uses x$ fields the old wrapper did not provide",
      if ("%||%" %in% needs) "needs %||% (base R >= 4.4 or rlang)"
    )
    data.frame(
      file              = basename(f),
      class             = if (length(classes) == 1) classes else NA_character_,
      classes           = I(list(all_classes)),
      n_methods         = length(classes),
      parses            = parses,
      sha256            = digest::digest(file = f, algo = "sha256"),
      body_norm_sha256  = if (is.null(body_old)) NA_character_ else
                            digest::digest(articles_normalise_code(body_old), algo = "sha256", serialize = FALSE),
      uses_json         = grepl("fromJSON", text),
      has_complex_logic = grepl("if\\s*\\(|else\\s*\\{|switch\\s*\\(", text),
      extra_outputs     = I(list(extra)),
      needs             = I(list(needs)),
      static_issues     = I(list(issue)),
      stringsAsFactors  = FALSE
    )
  })
  do.call(rbind, rows)
}

#' Compare the vendored parser files with an upstream clone
#' @return data.frame(class, upstream_status, vendored_sha256, upstream_sha256)
articles_compare_upstream <- function(vendored_inv, upstream_inv) {
  all_classes <- union(vendored_inv$class, upstream_inv$class)
  v <- vendored_inv[match(all_classes, vendored_inv$class), ]
  u <- upstream_inv[match(all_classes, upstream_inv$class), ]
  status <- ifelse(is.na(v$file), "new_upstream",
            ifelse(is.na(u$file), "missing_upstream",
            ifelse(v$sha256 == u$sha256, "up_to_date",
            ifelse(!is.na(v$body_norm_sha256) & v$body_norm_sha256 == u$body_norm_sha256,
                   "up_to_date", "changed_upstream"))))
  data.frame(class = all_classes, upstream_status = status,
             vendored_sha256 = v$sha256, upstream_sha256 = u$sha256,
             upstream_file = u$file, stringsAsFactors = FALSE)
}

#' Compare each thesis parser with the paperboy code it was derived from
#'
#' same_as_paperboy: the thesis body equals the vendored (current) body;
#' older_paperboy: it equals the baseline (2025) body, upstream changed since;
#' custom: it differs from the baseline, and upstream did not change;
#' custom_and_older_paperboy: it differs from the baseline, and upstream
#' changed too; custom_or_older_paperboy: differs, no baseline to tell.
#' @param thesis_manifest data.frame(clean_name, domain, path)
articles_compare_thesis <- function(thesis_manifest, vendored_dir, baseline_dir = NULL) {
  body_hash <- function(deliver_dir, domain) {
    f <- file.path(deliver_dir, paste0("deliver_", articles_paperboy_class(domain), ".R"))
    if (!file.exists(f)) {
      # some upstream files are not named after the class (e.g. deliver_n-tv_de.R)
      cand <- list.files(deliver_dir, pattern = "^deliver_.*[.]R$", full.names = TRUE)
      hit <- cand[vapply(cand, function(p) any(grepl(
        paste0("^pb_deliver_paper\\.", articles_paperboy_class(domain), "\\s*<-"),
        readLines(p, warn = FALSE))), TRUE)]
      if (length(hit) == 0) return(NA_character_)
      f <- hit[1]
    }
    b <- articles_old_extract_body(readLines(f, warn = FALSE, encoding = "UTF-8"))
    if (is.null(b)) NA_character_ else digest::digest(articles_normalise_code(b), algo = "sha256", serialize = FALSE)
  }
  rows <- lapply(seq_len(nrow(thesis_manifest)), function(i) {
    m <- thesis_manifest[i, ]
    raw <- paste(readLines(m$path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    tb  <- articles_thesis_rule_body(raw)
    th  <- if (is.na(tb)) NA_character_ else digest::digest(articles_normalise_code(tb), algo = "sha256", serialize = FALSE)
    cur <- body_hash(file.path(vendored_dir, "deliver"), m$domain)
    old <- if (!is.null(baseline_dir)) body_hash(file.path(baseline_dir, "R"), m$domain) else NA_character_
    # A raw_code without the generated wrapper's markers was written by hand.
    hand_written <- is.na(th)
    status <- if (hand_written && !is.na(old) && !is.na(cur)) (if (old == cur) "custom" else "custom_and_older_paperboy")
      else if (hand_written) "custom_or_older_paperboy"
      else if (!is.na(cur) && th == cur) "same_as_paperboy"
      else if (!is.na(old) && th == old) "older_paperboy"
      else if (!is.na(old) && !is.na(cur) && old == cur) "custom"
      else if (!is.na(old)) "custom_and_older_paperboy"
      else if (is.na(cur)) "no_paperboy_parser"
      else "custom_or_older_paperboy"
    data.frame(clean_name = m$clean_name, domain = m$domain, thesis_rule_status = status,
               thesis_body_sha256 = th, hand_written = hand_written, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' Run the thesis parser and the vendored paperboy parser on stored pages
#'
#' @param samples data.frame(domain, url, html, label): domain is the full
#'   domain; label e.g. free, paywall, parse_failure.
#' @return one row per domain: pages, ok_paperboy, ok_thesis, same_text
#'   (both found a text and the texts are identical), errors_paperboy,
#'   errors_thesis, and the per-label counts in `by_label`.
articles_sample_test <- function(samples, sandbox, thesis_dir = articles_thesis_parser_dir()) {
  doms <- sort(unique(samples$domain))
  rows <- lapply(doms, function(d) {
    s <- samples[samples$domain == d, ]
    thesis_fn <- tryCatch(articles_load_thesis_parser(sub("[.].*$", "", d), thesis_dir), error = function(e) NULL)
    res <- lapply(seq_len(nrow(s)), function(i) {
      p <- articles_parse_paperboy(sandbox, d, s$html[i], s$url[i])
      t <- if (is.null(thesis_fn)) NULL else articles_parse_thesis(thesis_fn, s$html[i])
      data.frame(
        label = s$label[i],
        ok_p  = articles_result_has_date_and_text(p),
        ok_t  = if (is.null(t)) NA else articles_result_has_date_and_text(t),
        err_p = !is.na(p$error),
        err_t = if (is.null(t)) NA else !is.na(t$error),
        msg_p = if (is.na(p$error)) NA_character_ else gsub("\\s+", " ", p$error),
        msg_t = if (is.null(t) || is.na(t$error)) NA_character_ else gsub("\\s+", " ", t$error),
        same  = if (is.null(t)) NA else isTRUE(!is.na(p$text) && !is.na(t$text) && identical(trimws(p$text), trimws(t$text))),
        stringsAsFactors = FALSE)
    })
    r <- do.call(rbind, res)
    top_msg <- function(m) { m <- m[!is.na(m)]; if (length(m)) names(sort(table(m), decreasing = TRUE))[1] else NA_character_ }
    by_label <- lapply(split(r, r$label), function(x) list(
      pages = nrow(x), ok_paperboy = sum(x$ok_p), ok_thesis = if (all(is.na(x$ok_t))) NA else sum(x$ok_t, na.rm = TRUE)))
    data.frame(
      domain          = d,
      pages           = nrow(r),
      ok_paperboy     = sum(r$ok_p),
      ok_thesis       = if (all(is.na(r$ok_t))) NA_integer_ else sum(r$ok_t, na.rm = TRUE),
      same_text       = if (all(is.na(r$same))) NA_integer_ else sum(r$same, na.rm = TRUE),
      errors_paperboy = sum(r$err_p),
      errors_thesis   = if (all(is.na(r$err_t))) NA_integer_ else sum(r$err_t, na.rm = TRUE),
      top_error_paperboy = top_msg(r$msg_p),
      top_error_thesis   = top_msg(r$msg_t),
      by_label        = I(list(by_label)),
      stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' Stored sample pages for the offline test, as one data frame
#'
#' Reads the paywall-rule samples of the thesis (5 paywalled + 5 free pages
#' per outlet, A-51) and the stored parse-failure pages, read-only.
#' @param domains full domains, used to map the samples' clean names.
articles_load_sample_pages <- function(domains,
                                       paywall_rds = here::here("data", "get_articles_data", "config", "06_paywall_html_storage.rds"),
                                       parse_error_dir = here::here("data", "parsing_debug_error")) {
  out <- list()
  if (file.exists(paywall_rds)) {
    p <- readRDS(paywall_rds)
    clean_to_domain <- setNames(domains, sub("[.].*$", "", domains))
    out$paywall <- data.frame(domain = unname(clean_to_domain[p$domain]), url = p$url, html = p$html,
                              label = p$label, stringsAsFactors = FALSE)
  }
  for (f in list.files(parse_error_dir, pattern = "_parse_error[.]rds$", full.names = TRUE)) {
    pe <- readRDS(f)
    if (nrow(pe) == 0 || !"html_content" %in% names(pe)) next
    out[[basename(f)]] <- data.frame(domain = sub("_parse_error[.]rds$", "", basename(f)), url = pe$url,
                                     html = pe$html_content, label = "parse_failure", stringsAsFactors = FALSE)
  }
  res <- do.call(rbind, out)
  if (is.null(res)) return(data.frame(domain = character(), url = character(), html = character(), label = character()))
  res[!is.na(res$domain) & !is.na(res$html) & nzchar(res$html), ]
}

#' Run the whole robustness check and return one row per outlet
#'
#' @param outlets data.frame(outlet_id, domain, status, paperboy_file) from config.outlets
#' @param thesis_manifest data.frame(clean_name, domain, path) of the thesis parsers
#' @param upstream NULL, or list(dir, commit, commit_date) of a fresh paperboy clone
#' @param baseline_dir the paperboy clone the thesis rules came from (2025), or NULL
#' @param samples stored pages (articles_load_sample_pages()), or NULL to skip
#' @return list(rows = data.frame for ops.parser_checks, summary = list)
articles_run_parser_check <- function(outlets, thesis_manifest, upstream = NULL, baseline_dir = NULL, samples = NULL,
                                      vendor_dir = articles_paperboy_dir()) {
  vend <- articles_parser_inventory(file.path(vendor_dir, "deliver"))
  cmp <- NULL
  if (!is.null(upstream)) {
    up_inv <- articles_parser_inventory(file.path(upstream$dir, "R"))
    cmp <- articles_compare_upstream(vend, up_inv)
  }
  thesis_cmp <- articles_compare_thesis(thesis_manifest, vendor_dir, baseline_dir)
  sample_res <- NULL
  if (!is.null(samples) && nrow(samples) > 0) {
    sample_res <- articles_sample_test(samples, articles_paperboy_sandbox(vendor_dir))
  }
  pg_array <- function(x) {
    x <- unlist(x)
    if (length(x) == 0) return("{}")
    paste0("{", paste0('"', gsub('(["\\\\])', "\\\\\\1", x), '"', collapse = ","), "}")
  }
  checked <- outlets[!is.na(outlets$paperboy_file) | outlets$domain %in% thesis_manifest$domain, ]
  rows <- lapply(seq_len(nrow(checked)), function(i) {
    o  <- checked[i, ]
    v  <- if (!is.na(o$paperboy_file)) vend[vend$file == o$paperboy_file, ] else vend[0, ]
    cp <- if (!is.null(cmp) && nrow(v)) cmp[cmp$class == v$class, ] else NULL
    th <- thesis_cmp[thesis_cmp$domain == o$domain, ]
    sm <- if (!is.null(sample_res)) sample_res[sample_res$domain == o$domain, ] else NULL
    has_sm <- !is.null(sm) && nrow(sm) == 1
    details <- list(
      paperboy_file     = if (nrow(v)) v$file else NULL,
      extra_outputs     = if (nrow(v)) v$extra_outputs[[1]] else NULL,
      needs             = if (nrow(v)) v$needs[[1]] else NULL,
      samples_by_label  = if (has_sm) sm$by_label[[1]] else NULL,
      sample_errors_paperboy = if (has_sm) sm$errors_paperboy else NULL,
      sample_errors_thesis   = if (has_sm) sm$errors_thesis else NULL,
      sample_top_error_paperboy = if (has_sm && !is.na(sm$top_error_paperboy)) sm$top_error_paperboy else NULL,
      sample_top_error_thesis   = if (has_sm && !is.na(sm$top_error_thesis)) sm$top_error_thesis else NULL,
      thesis_rule_hand_written  = if (nrow(th)) th$hand_written else NULL,
      baseline_compared = !is.null(baseline_dir))
    data.frame(
      outlet_id          = o$outlet_id,
      domain             = o$domain,
      our_sha256         = if (nrow(v)) v$sha256 else NA_character_,
      upstream_repo      = if (!is.null(upstream)) "JBGruber/paperboy" else NA_character_,
      upstream_commit    = if (!is.null(upstream)) upstream$commit else NA_character_,
      upstream_file      = if (!is.null(cp) && nrow(cp)) cp$upstream_file else NA_character_,
      upstream_sha256    = if (!is.null(cp) && nrow(cp)) cp$upstream_sha256 else NA_character_,
      status             = if (!is.null(cp) && nrow(cp)) cp$upstream_status else NA_character_,
      thesis_rule_status = if (nrow(th)) th$thesis_rule_status else NA_character_,
      vendored_parses    = if (nrow(v)) v$parses else NA,
      static_issues      = if (nrow(v)) pg_array(v$static_issues[[1]]) else "{}",
      sample_pages       = if (has_sm) sm$pages else NA_integer_,
      sample_ok_paperboy = if (has_sm) sm$ok_paperboy else NA_integer_,
      sample_ok_thesis   = if (has_sm) sm$ok_thesis else NA_integer_,
      sample_same_text   = if (has_sm) sm$same_text else NA_integer_,
      details            = as.character(jsonlite::toJSON(details, auto_unbox = TRUE, null = "null")),
      stringsAsFactors   = FALSE)
  })
  rows <- do.call(rbind, rows)
  new_upstream <- if (!is.null(cmp)) cmp$class[cmp$upstream_status == "new_upstream"] else character()
  list(rows = rows,
       summary = list(
         vendored_files = nrow(vend),
         upstream_commit = if (!is.null(upstream)) upstream$commit else NA,
         upstream = if (!is.null(cmp)) as.list(table(cmp$upstream_status)) else NULL,
         new_upstream_classes = new_upstream,
         thesis = as.list(table(thesis_cmp$thesis_rule_status)),
         sample_outlets = if (!is.null(sample_res)) nrow(sample_res) else 0,
         sample_pages = if (!is.null(sample_res)) sum(sample_res$pages) else 0))
}
