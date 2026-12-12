# ==============================================================================
# pipeline/2_articles/paywall_learn.R: learn paywall markers from sample pages (TODO ART-10)
# ==============================================================================
#
# Purpose:   Translates the thesis learner setup_paywall_rules()
#            (old_codebase/R/get_articles/06_html_parser.R:410-950, A-51):
#            - articles_paywall_markers = analyze_html_for_markers: every element
#              of a page whose attribute name or value matches one of the
#              keywords (config/rules/paywall_learning.yaml, in their order; the
#              first matching keyword decides) gives a selector tag.class,
#              tag#id or tag[attr*="keyword"]; inline scripts matching a script
#              pattern; meta tags whose content matches the meta pattern;
#            - articles_paywall_learn_outlet: the markers found on a paywalled
#              sample page and on none of the free ones (per marker type);
#            - articles_paywall_propose: per outlet of
#              config/rules/paywall_samples.yaml: no_paywall -> has_paywall
#              false; manual -> left alone (the thesis's hardcoded rules);
#              otherwise the learned markers.
#            New, not in the thesis code (reported, never applied by itself):
#            - outlets whose sample pages could not be read get no proposal (the
#              old code wrote has_paywall TRUE without markers, which detects
#              nothing: Q-27);
#            - articles_paywall_sample_check: does a rule flag every paywalled
#              sample and no free one (articles_detect_paywall, as the articles
#              stage uses it);
#            - articles_paywall_compare: the proposal against config/rules/paywall.yaml.
#            The job jobs/run_paywall_learn.R writes a proposal; adopting it into
#            config/rules/paywall.yaml is Zorbey's decision (methodological).
# Inputs:    sample pages (domain, label paywalled/free, url, html), the learning
#            settings and the sample list.
# Outputs:   proposed rules (lists in the paywall.yaml format) and check tables.
# Side effects: none (the fetching is in articles_paywall_fetch, which sends requests).
# ==============================================================================

#' The learning settings (keywords, script patterns, meta pattern)
articles_paywall_learning_config <- function(path = here::here("config", "rules", "paywall_learning.yaml")) {
  y <- config_read_yaml(path)
  cfg <- list(keywords = unlist(y$keywords), script_patterns = unlist(y$script_patterns),
              meta_content_pattern = y$meta_content_pattern)
  if (!length(cfg$keywords) || !length(cfg$script_patterns) || is.null(cfg$meta_content_pattern)) {
    stop(path, ": keywords, script_patterns and meta_content_pattern are required")
  }
  cfg
}

#' The sample list: one row per sample URL, and the per-outlet flags
#' @return list(pages = data.frame(domain, label, url), outlets = data.frame(domain, no_paywall, manual))
articles_paywall_samples <- function(path = here::here("config", "rules", "paywall_samples.yaml")) {
  y <- config_read_yaml(path)$samples
  outlets <- data.frame(domain = vapply(y, `[[`, "", "domain"),
                        no_paywall = vapply(y, function(e) isTRUE(e$no_paywall), TRUE),
                        manual = vapply(y, function(e) isTRUE(e$manual), TRUE), stringsAsFactors = FALSE)
  if (anyDuplicated(outlets$domain)) stop(path, ": an outlet is listed twice")
  rows <- lapply(y, function(e) {
    u <- c(unlist(e$paywalled), unlist(e$free))
    if (!length(u)) return(NULL)
    data.frame(domain = e$domain, label = rep(c("paywalled", "free"), c(length(unlist(e$paywalled)), length(unlist(e$free)))),
               url = u, stringsAsFactors = FALSE)
  })
  pages <- do.call(rbind, rows)
  if (is.null(pages)) pages <- data.frame(domain = character(), label = character(), url = character())
  list(pages = pages, outlets = outlets)
}

#' Paywall markers of one page (old analyze_html_for_markers, unchanged in effect)
#'
#' Elements in document order; per element the keywords in their order; per keyword the
#' attributes in their order: the first attribute whose name or value matches gives the selector
#' (class -> the first matching class, cleaned; id -> the cleaned id; other -> tag[attr*="keyword"],
#' skipped when the attribute name or the keyword contains : ; " or '). A keyword that matched but
#' gave no selector (a multi-word keyword across classes) lets the next keyword try.
#' @return list with css_selectors, script_blocks, meta_tags (only the types found)
articles_paywall_markers <- function(html, cfg) {
  doc <- tryCatch(xml2::read_html(html), error = function(e) NULL)
  if (is.null(doc)) return(list())
  markers <- list()
  kw <- cfg$keywords
  any_kw <- paste0("(", kw, ")", collapse = "|")              # pre-filter: elements no keyword can match give nothing
  css <- character()
  for (el in rvest::html_elements(doc, "*")) {
    attrs <- rvest::html_attrs(el)
    if (!length(attrs)) next
    an <- names(attrs)
    if (!any(grepl(any_kw, an, ignore.case = TRUE) | (!is.na(attrs) & grepl(any_kw, attrs, ignore.case = TRUE)))) next
    tag <- rvest::html_name(el)
    for (k in kw) {
      hit <- which(grepl(k, an, ignore.case = TRUE) | (!is.na(attrs) & grepl(k, attrs, ignore.case = TRUE)))
      if (!length(hit)) next
      a <- an[hit[1]]; v <- attrs[[hit[1]]]
      sel <- NULL
      if (a == "class") {
        classes <- unlist(strsplit(v, " "))
        cl <- classes[grepl(k, classes, ignore.case = TRUE)][1]
        if (!is.na(cl)) {
          cl <- gsub("[^a-zA-Z0-9_-]", "", cl)
          if (nchar(cl) > 0) sel <- paste0(tag, ".", cl)
        }
      } else if (a == "id") {
        id <- gsub("[^a-zA-Z0-9_-]", "", v)
        if (nchar(id) > 0) sel <- paste0(tag, "#", id)
      } else if (!grepl("[:;\"']", a) && !grepl("[:;\"']", k)) {
        sel <- sprintf('%s[%s*="%s"]', tag, a, k)
      }
      if (!is.null(sel)) {
        css <- c(css, sel)
        break
      }
    }
  }
  if (length(css)) markers$css_selectors <- unique(css)
  js <- character()
  for (sc in rvest::html_elements(doc, "script")) {
    code <- rvest::html_text(sc)
    for (pt in cfg$script_patterns) if (grepl(pt, code, ignore.case = TRUE)) js <- c(js, pt)
  }
  if (length(js)) markers$script_blocks <- unique(js)
  meta <- character()
  for (m in rvest::html_elements(doc, "meta")) {
    nm <- rvest::html_attr(m, "name"); pr <- rvest::html_attr(m, "property"); ct <- rvest::html_attr(m, "content")
    if (!is.na(ct) && grepl(cfg$meta_content_pattern, ct, ignore.case = TRUE)) {
      if (!is.na(nm)) meta <- c(meta, sprintf('meta[name="%s"]', nm))
      else if (!is.na(pr)) meta <- c(meta, sprintf('meta[property="%s"]', pr))
    }
  }
  if (length(meta)) markers$meta_tags <- unique(meta)
  markers
}

#' Markers of an outlet: on a paywalled sample page and on none of its free ones (old 06:869-899)
#' @param paywalled,free character vectors of HTML
#' @return list(markers, n_paywalled, n_free)
articles_paywall_learn_outlet <- function(paywalled, free, cfg) {
  pm <- lapply(paywalled, articles_paywall_markers, cfg = cfg)
  fm <- lapply(free, articles_paywall_markers, cfg = cfg)
  out <- list()
  for (type in unique(unlist(lapply(pm, names)))) {
    ex <- setdiff(unique(unlist(lapply(pm, `[[`, type))), unique(unlist(lapply(fm, `[[`, type))))
    if (length(ex)) out[[type]] <- ex
  }
  list(markers = out, n_paywalled = length(paywalled), n_free = length(free))
}

#' Proposed rules for the outlets of the sample list
#'
#' @param pages data.frame(domain, label, url, html) of the sample pages that could be read
#' @param samples articles_paywall_samples()
#' @return list(rules = named list of paywall.yaml rules (NULL entries: no proposal),
#'   overview = data.frame(domain, decision, n_paywalled, n_free, n_markers))
articles_paywall_propose <- function(pages, samples, cfg, outlets = NULL) {
  so <- samples$outlets
  if (!is.null(outlets)) so <- so[so$domain %in% outlets, , drop = FALSE]
  rules <- list(); ov <- list()
  for (i in seq_len(nrow(so))) {
    d <- so$domain[i]
    p <- pages[pages$domain == d, , drop = FALSE]
    np <- sum(p$label == "paywalled"); nf <- sum(p$label == "free")
    decision <- if (so$no_paywall[i]) "no_paywall" else if (so$manual[i]) "manual" else if (np == 0L) "no_pages" else "learned"
    nm <- 0L
    if (decision == "no_paywall") rules[[d]] <- list(domain = d, has_paywall = FALSE)
    if (decision == "learned") {
      l <- articles_paywall_learn_outlet(p$html[p$label == "paywalled"], p$html[p$label == "free"], cfg)
      rules[[d]] <- c(list(domain = d, has_paywall = TRUE), if (length(l$markers)) list(markers = l$markers))
      nm <- length(unlist(l$markers))
    }
    ov[[i]] <- data.frame(domain = d, decision = decision, n_paywalled = np, n_free = nf, n_markers = nm, stringsAsFactors = FALSE)
  }
  list(rules = rules, overview = do.call(rbind, ov))
}

#' Does a rule flag the paywalled samples and spare the free ones? (new check)
#' @param rule a paywall.yaml rule (NULL: none)
#' @return data.frame(paywalled_flagged, paywalled, free_flagged, free)
articles_paywall_sample_check <- function(rule, pages) {
  flag <- vapply(pages$html, function(h) {
    doc <- tryCatch(xml2::read_html(h), error = function(e) NULL)
    if (is.null(doc)) return(NA)
    isTRUE(articles_detect_paywall(doc, NA_character_, rule))
  }, NA, USE.NAMES = FALSE)
  pw <- pages$label == "paywalled"
  data.frame(paywalled_flagged = sum(flag[pw], na.rm = TRUE), paywalled = sum(pw),
             free_flagged = sum(flag[!pw], na.rm = TRUE), free = sum(!pw))
}

#' The proposal against the current rules, with the sample check of both
#' @param current config/rules/paywall.yaml rules (list of rules with domain)
#' @return data.frame per outlet: decision, state (same / changed / new / no proposal), markers now and
#'   proposed, how many paywalled and free samples each rule flags
articles_paywall_compare <- function(proposal, current, pages) {
  cur <- setNames(current, vapply(current, `[[`, "", "domain"))
  key <- function(r) if (is.null(r)) NULL else list(has_paywall = r$has_paywall, markers = lapply(r$markers, function(x) sort(unlist(x))))
  ov <- proposal$overview
  rows <- lapply(seq_len(nrow(ov)), function(i) {
    d <- ov$domain[i]; new <- proposal$rules[[d]]; old <- cur[[d]]
    p <- pages[pages$domain == d, , drop = FALSE]
    cn <- if (nrow(p)) articles_paywall_sample_check(old, p) else data.frame(paywalled_flagged = NA, paywalled = 0, free_flagged = NA, free = 0)
    cp <- if (nrow(p) && !is.null(new)) articles_paywall_sample_check(new, p) else data.frame(paywalled_flagged = NA, free_flagged = NA)
    state <- if (is.null(new)) "no proposal" else if (is.null(old)) "new" else if (identical(key(new), key(old))) "same" else "changed"
    data.frame(domain = d, decision = ov$decision[i], state = state,
               markers_now = length(unlist(old$markers[c("css_selectors", "meta_tags")])),
               markers_proposed = if (is.null(new)) NA_integer_ else length(unlist(new$markers[c("css_selectors", "meta_tags")])),
               samples_paywalled = cn$paywalled, samples_free = cn$free,
               now_flags_paywalled = cn$paywalled_flagged, now_flags_free = cn$free_flagged,
               proposed_flags_paywalled = cp$paywalled_flagged, proposed_flags_free = cp$free_flagged,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

#' Sample pages in fetch order: outlets interleaved (round-robin), so no outlet is asked twice in a row
articles_paywall_fetch_order <- function(pages) {
  if (!nrow(pages)) return(pages)
  pages$k <- stats::ave(seq_len(nrow(pages)), pages$domain, FUN = seq_along)
  pages$o <- match(pages$domain, unique(pages$domain))
  out <- pages[order(pages$k, pages$o), , drop = FALSE]
  out$k <- NULL; out$o <- NULL
  rownames(out) <- NULL
  out
}

#' Fetch the sample pages the way the articles stage does (one session per outlet; the caller passed the VPN gate)
#'
#' Every request is recorded (ops.requests, stage paywall_setup, no link: the link queue stays untouched)
#' and every page is stored (raw file kind paywall_sample). A page counts only with status 200, HTML that
#' can be read and no bot or captcha page (it would teach the learner the challenge page).
#' @param pages data.frame(domain, label, url); outlets data.frame(outlet_id, domain, homepage_url)
#' @param ctx list(buf, settings, identity_ip, identity_org, user_agents, headers_cfg, raw_root, bot, vpn_recheck)
#' @return pages with html (NA if not usable), status_code and outcome
articles_paywall_fetch <- function(pages, outlets, ctx) {
  s <- ctx$settings
  pages <- articles_paywall_fetch_order(pages)
  outlets <- outlets[outlets$domain %in% pages$domain, , drop = FALSE]
  pool <- http_session_pool(outlets, ctx$user_agents, ctx$headers_cfg, s)
  for (p in pool) {
    ses <- p$sessions[[1]]
    buffer_write(ctx$buf, "sessions", data.frame(
      outlet_id = ses$outlet_id, slot = ses$slot, user_agent_id = ses$user_agent_id, browser_type = ses$browser,
      is_mobile = ses$is_mobile, accept = ses$accept, accept_language = ses$accept_language,
      accept_encoding = ses$accept_encoding, upgrade_insecure_requests = ses$upgrade_insecure_requests,
      homepage_referer = ses$homepage, created_at = buffer_time(ses$created_at)))
  }
  pages$html <- NA_character_; pages$status_code <- NA_integer_; pages$outcome <- NA_character_
  sl <- s$articles$paywall_learning$sleep_seconds %||% c(0.5, 1.5)          # the thesis learner: 0.5 to 1.5 s
  for (i in seq_len(nrow(pages))) {
    o <- outlets[outlets$domain == pages$domain[i], , drop = FALSE][1, ]
    key <- as.character(o$outlet_id)
    ses <- pool[[key]]$sessions[[1]]
    nh <- http_next_headers(ses, setdiff(pages$url[pages$domain == o$domain], pages$url[i]), s)
    pool[[key]]$sessions[[1]] <- nh$session
    resp <- http_perform(pages$url[i], nh$headers, nh$session$cookie_jar, s$articles$http_timeout_seconds)
    ok200 <- isTRUE(resp$success) && identical(resp$status_code, 200L) && !is.na(resp$body) && nzchar(resp$body)
    doc <- if (ok200) tryCatch(xml2::read_html(resp$body), error = function(e) NULL) else NULL
    outcome <- if (!isTRUE(resp$success) || is.na(resp$status_code)) "network_error"
               else if (!identical(resp$status_code, 200L)) paste0("http_error_", resp$status_code)
               else if (is.null(doc)) "html_parse_failed"
               else if (articles_is_bot_page(doc, ctx$bot)) "bot_detected" else "valid"
    raw <- if (ok200) raw_store(resp$body, "paywall_sample", ctx$raw_root) else NULL
    non200 <- !identical(resp$status_code, 200L)
    seq <- buffer_write(ctx$buf, "requests", data.frame(
      stage = "paywall_setup", url = pages$url[i], outlet_id = o$outlet_id, link_id = NA_real_, session_slot = ses$slot,
      ip_address = ctx$identity_ip, user_agent_id = ses$user_agent_id, referer = unname(nh$headers["Referer"]),
      connection = unname(nh$headers["Connection"]), sec_fetch_site = "same-site", is_first_request = nh$is_first_request,
      session_request_count = nh$session$request_count, requested_at = buffer_time(resp$requested_at),
      status_code = resp$status_code, outcome = outcome, route = "none", error_message = resp$error_message,
      total_ms = resp$total_ms, response_bytes = if (is.na(resp$body)) NA_real_ else nchar(resp$body, type = "bytes"),
      content_type = resp$content_type, server = resp$server, server_date = buffer_time(resp$server_date),
      retry_after = resp$retry_after, final_url = resp$final_url,
      response_headers = if (non200 && length(resp$headers)) as.character(jsonlite::toJSON(resp$headers, auto_unbox = TRUE)) else NA_character_,
      response_snippet = if (non200 && !is.na(resp$body)) substr(resp$body, 1, 2000) else NA_character_,
      html_sha256 = if (is.null(raw)) NA_character_ else raw$sha256))
    if (!is.null(raw)) {
      buffer_write(ctx$buf, "raw_files", data.frame(kind = raw$kind, rel_path = raw$rel_path, sha256 = raw$sha256,
                                                    bytes = raw$bytes, stored_bytes = raw$stored_bytes, request_seq = seq))
    }
    pages$status_code[i] <- resp$status_code; pages$outcome[i] <- outcome
    if (outcome == "valid") pages$html[i] <- resp$body
    if (i < nrow(pages)) {
      if (length(sl) == 2) Sys.sleep(stats::runif(1, sl[1], sl[2])) else if (length(sl) == 1 && !is.na(sl) && sl > 0) Sys.sleep(sl)
    }
  }
  for (p in pool) {
    ses <- p$sessions[[1]]
    buffer_update_session(ctx$buf, ses$outlet_id, ses$slot, requests_made = ses$request_count)
  }
  pages
}

#' The thesis's stored sample pages (read-only), matched to the sample list by URL
#' @param pages data.frame(domain, label, url) of the sample list
#' @param path the thesis HTML storage (06_paywall_html_storage.rds: url, domain, html, label)
articles_paywall_thesis_pages <- function(pages, path = here::here("data", "get_articles_data", "config", "06_paywall_html_storage.rds")) {
  if (!file.exists(path)) stop("The thesis sample pages are not there: ", path)
  st <- readRDS(path)
  st <- st[!is.na(st$html) & nzchar(st$html), c("url", "html")]
  st <- st[!duplicated(st$url), ]
  pages$html <- st$html[match(pages$url, st$url)]
  pages$outcome <- ifelse(is.na(pages$html), "not_stored", "valid")
  pages
}

#' Write the proposal (never config/rules/paywall.yaml itself)
#' @return the file path
articles_paywall_proposal_write <- function(proposal, comparison, run_id, source, dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  path <- file.path(dir, sprintf("run_%s_proposal.yaml", run_id))
  rules <- unname(lapply(proposal$rules, function(r) {
    if (length(r$markers)) r$markers <- lapply(r$markers, as.list)
    r
  }))
  rows <- lapply(seq_len(nrow(comparison)), function(i) as.list(comparison[i, ]))
  hdr <- c(sprintf("# Paywall rules learned by run %s (%s, source: %s). Nothing was changed.", run_id, format(Sys.time(), "%Y-%m-%d %H:%M"), source),
           "# Review, then copy the rules you want into config/rules/paywall.yaml by hand (a methodological change: note it",
           "# in CLAUDE.md section 8). comparison: per outlet the state against the current rule and how many paywalled and",
           "# free sample pages the current and the proposed rule flag (a good rule flags every paywalled one and no free one).",
           "# Only css_selectors and meta_tags are checked by the articles stage; script_blocks are kept as the thesis learner",
           "# found them (Q-27).", "")
  writeLines(c(hdr, yaml::as.yaml(list(run_id = run_id, source = source, rules = rules, comparison = rows),
                                  indent.mapping.sequence = TRUE)), path, useBytes = TRUE)
  path
}

#' One learning run: sample pages (live through the VPN gate, or the thesis's stored ones), proposal, comparison
#'
#' @param source "live" (fetch the sample URLs today) or "thesis" (the pages the thesis learner fetched, offline)
#' @param outlets domains of config/rules/paywall_samples.yaml (NULL: all)
#' @param load_thesis the loader of the thesis pages (replaceable in tests)
#' @return list(run_id, status, proposal, comparison, file) or, for a dry run, the plan per outlet
articles_paywall_learn_run <- function(con, source = c("live", "thesis"), outlets = NULL, dry_run = FALSE, started_by = "terminal",
                                       lookup = vpn_lookup, spool_dir = NULL, raw_root_dir = NULL, out_dir = NULL,
                                       settings = config_read_settings(), load_thesis = articles_paywall_thesis_pages,
                                       samples = articles_paywall_samples(), cfg = articles_paywall_learning_config()) {
  source <- match.arg(source)
  s <- settings
  if (!is.null(outlets)) {
    unknown <- setdiff(outlets, samples$outlets$domain)
    if (length(unknown)) stop("Not in config/rules/paywall_samples.yaml: ", paste(unknown, collapse = ", "))
  }
  so <- if (is.null(outlets)) samples$outlets else samples$outlets[samples$outlets$domain %in% outlets, , drop = FALSE]
  pages <- samples$pages[samples$pages$domain %in% so$domain, , drop = FALSE]
  if (dry_run) {
    plan <- so
    plan$paywalled <- vapply(so$domain, function(d) sum(pages$domain == d & pages$label == "paywalled"), 1L)
    plan$free <- vapply(so$domain, function(d) sum(pages$domain == d & pages$label == "free"), 1L)
    return(list(plan = plan, requests = if (source == "live") nrow(pages) else 0L))
  }
  spool_dir <- spool_dir %||% here::here(s$buffer$spool_dir)
  raw_root_dir <- raw_root_dir %||% raw_root(s)
  out_dir <- out_dir %||% here::here("data", "logs", "paywall")
  if (source == "live") buffer_recover(con, spool_dir, s$buffer$keep_days)
  config_sync(con)
  ol <- DBI::dbGetQuery(con, "SELECT outlet_id, domain, homepage_url FROM config.outlets")
  r <- run_start(con, "paywall_setup", label = sprintf("Paywall learning (%s)", source),
                 parameters = list(source = source, outlets = outlets), outlets = sort(unique(pages$domain)), started_by = started_by)
  run_id <- r$run_id
  counts <- NULL
  fail <- function(msg) {
    run_finish(con, run_id, "failed", counts = counts, error_message = msg)
    list(run_id = run_id, status = "failed", error = msg)
  }
  if (source == "live") {
    buf <- buffer_open(run_id, spool_dir)
    on.exit(buffer_close(buf), add = TRUE)
    run_power_warning(buf)
    upload <- function() {
      rec <- tryCatch(buffer_reconcile(buf, con), error = function(e) list(ok = FALSE, error = conditionMessage(e)))
      counts <<- list(buffer = rec$buffer, database = rec$database)
      rec
    }
    disk <- run_disk_check(c(raw_root_dir, spool_dir), s$raw_files$min_free_disk_gb)
    if (!disk$ok) { upload(); return(fail(run_disk_text(disk))) }
    gate <- vpn_check(buf, s, con = con, outlet_ids = ol$outlet_id[ol$domain %in% pages$domain], lookup = lookup)
    if (!gate$ok) { upload(); return(fail(sprintf("VPN gate refused (%s): no request was sent", gate$result))) }
    ua <- DBI::dbGetQuery(con, "SELECT user_agent_id, user_agent, browser, is_mobile FROM config.user_agents
                                WHERE pool = 'articles' AND active ORDER BY pool_index")
    ctx <- list(buf = buf, settings = s, identity_ip = gate$ip, identity_org = gate$org, user_agents = ua,
                headers_cfg = config_read_headers(), raw_root = raw_root_dir, bot = articles_load_rules()$bot)
    pages <- tryCatch(articles_paywall_fetch(pages, ol, ctx), error = function(e) e)
    rec <- upload()
    if (inherits(pages, "error")) return(fail(paste("fetching the samples failed:", conditionMessage(pages))))
    if (!isTRUE(rec$ok)) return(fail(rec$error %||% "buffer and database counts differ after the final upload"))
  } else {
    pages <- tryCatch(load_thesis(pages), error = function(e) e)
    if (inherits(pages, "error")) return(fail(conditionMessage(pages)))
  }
  usable <- pages[!is.na(pages$html), , drop = FALSE]
  res <- tryCatch({
    proposal <- articles_paywall_propose(usable, samples, cfg, so$domain)
    current <- config_read_yaml(here::here("config", "rules", "paywall.yaml"))$rules
    comparison <- articles_paywall_compare(proposal, current, usable)
    file <- articles_paywall_proposal_write(proposal, comparison, run_id, source, out_dir)
    list(proposal = proposal, comparison = comparison, file = file)
  }, error = function(e) e)
  if (inherits(res, "error")) return(fail(paste("learning failed:", conditionMessage(res))))
  summary <- list(pages = nrow(pages), usable = nrow(usable), outcomes = as.list(table(pages$outcome)),
                  decisions = as.list(table(res$proposal$overview$decision)), states = as.list(table(res$comparison$state)),
                  proposal = res$file)
  run_finish(con, run_id, "done", counts = c(counts, list(summary = summary)))
  c(list(run_id = run_id, status = "done", pages = pages[, setdiff(names(pages), "html")]), res)
}
