# ==============================================================================
# pipeline/2_articles/reparse.R: repair parse failures without new requests (TODO ART-5)
# ==============================================================================
#
# Purpose:   Translates old parsing_debug/01_parse_error_inspector.R onto the
#            database. Every parse failure points to its stored page
#            (articles.parse_failures.html_file_id -> ops.raw_files), so:
#            - inspect: open failures per outlet and which fields were missing
#              (old create_parse_error_overview + analyze_parse_error);
#            - sample: write a few failed pages to a folder to open in a
#              browser (old sample_htmls);
#            - test: re-parse stored pages with the outlet's parser or another
#              one (thesis_2025, paperboy, custom = an edited copy in
#              config/parsers/custom/) through the SAME routing as a live run
#              (articles_route_response: bot page, paywall rules, A-30), and
#              report what would become an article (old parse_html_local);
#            - compare: thesis and paperboy parser side by side on the same
#              stored pages (old compare_results, which re-fetched every URL
#              live; here nothing is fetched);
#            - apply: write the repaired pages as article versions (source
#              offline_reparse, real paywall detection, the parser version
#              recorded), mark the failures resolved and raise the link to
#              done, in one transaction (old fill_results, which appended to
#              final_data.rds and re-ran the de-duplication). Q-38: the old
#              paperboy fallback set paywall = FALSE without logs; here every
#              page goes through the paywall rules.
#            The old contradiction Q-37 (which links 13/14 selected) does not
#            arise: the tools select explicitly (open failures by default,
#            --ids / --outlets to narrow), and the old "missing links" list is
#            the link status itself (dashboard.queue_by_outlet).
# Inputs:    a connection, the raw-file root, config/rules, config/parsers.
# Outputs:   data.frames; articles_reparse_apply() writes articles,
#            parse_failures.resolved_* and links.links.status.
# Side effects: none when sourced.
# ==============================================================================

#' Parse failures to look at or repair, with their stored page and fetch time
#'
#' @param outlets domains to restrict to (NULL = all)
#' @param failure_ids failure ids to restrict to (NULL = all)
#' @param include_resolved also failures that were repaired already
#' @return data.frame: failure_id, link_id, url, outlet_id, domain, parser_choice, paperboy_file,
#'   reason, request_id, fetched_at (request time; NA if unknown), rel_path, failed fields, created_at
articles_reparse_candidates <- function(con, outlets = NULL, failure_ids = NULL, include_resolved = FALSE, limit = NULL) {
  DBI::dbGetQuery(con, "
    SELECT f.failure_id, f.link_id, l.url, o.outlet_id, o.domain, o.parser_choice, o.paperboy_file, f.reason, f.request_id,
           coalesce(q.requested_at, x.t) AS fetched_at, rf.rel_path, rf.sha256 AS html_sha256,
           f.published_at, f.headline, f.author, f.text, f.paywall, f.missing_fields::text AS missing_fields,
           f.resolved_article_id, f.created_at
    FROM articles.parse_failures f
    JOIN links.links l ON l.link_id = f.link_id
    JOIN config.outlets o ON o.outlet_id = l.outlet_id
    JOIN ops.raw_files rf ON rf.file_id = f.html_file_id
    LEFT JOIN ops.requests q ON q.request_id = f.request_id
    LEFT JOIN LATERAL (SELECT max(q2.requested_at) AS t FROM ops.requests q2
                       WHERE f.request_id IS NULL AND q2.link_id = f.link_id AND q2.status_code = 200) x ON true
    WHERE ($1 OR f.resolved_article_id IS NULL)
      AND ($2::text[] IS NULL OR o.domain = ANY ($2::text[]))
      AND ($3::bigint[] IS NULL OR f.failure_id = ANY ($3::bigint[]))
    ORDER BY o.domain, f.failure_id
    LIMIT $4",
    params = list(include_resolved,
                  if (is.null(outlets)) NA_character_ else paste0("{", paste(outlets, collapse = ","), "}"),
                  if (is.null(failure_ids)) NA_character_ else paste0("{", paste(failure_ids, collapse = ","), "}"),
                  if (is.null(limit)) NA_integer_ else as.integer(limit)))
}

#' Open failures per outlet and how often each field was missing (old overview + analyze_parse_error)
articles_reparse_overview <- function(cand) {
  if (!nrow(cand)) return(data.frame())
  miss <- function(field) grepl(field, cand$missing_fields, fixed = TRUE)
  d <- data.frame(domain = cand$domain, failures = 1, no_date = miss("published_at"), no_headline = miss("headline"),
                  no_author = miss("author"), no_text = miss("text"), fetch_time_known = !is.na(cand$fetched_at))
  out <- stats::aggregate(. ~ domain, d, sum)
  out[order(-out$failures), ]
}

#' Re-parse stored pages through the normal routing of a live run
#'
#' @param cand rows of articles_reparse_candidates()
#' @param parser_choice NULL = each outlet's configured parser; or thesis_2025 / paperboy / custom
#' @param raw_root the raw-file root (raw_root(settings))
#' @return cand with outcome, route, parser_path and the new fields (new_published_at, new_headline,
#'   new_author, new_text, new_paywall)
articles_reparse <- function(cand, raw_root, parser_choice = NULL, rules = articles_load_rules()) {
  if (!nrow(cand)) return(cand)
  if (!is.null(parser_choice)) {
    if (!parser_choice %in% c("thesis_2025", "paperboy", "custom")) stop("Unknown parser: ", parser_choice)
    cand$parser_choice <- parser_choice
  }
  outlets <- unique(cand[, c("domain", "parser_choice", "paperboy_file")])
  custom <- outlets$domain[outlets$parser_choice %in% "custom"]
  missing <- custom[!file.exists(file.path(here::here("config", "parsers", "custom"), paste0(sub("[.].*$", "", custom), rep(".R", length(custom)))))]
  if (length(missing)) {
    stop("No custom parser for ", paste(missing, collapse = ", "), ": copy config/parsers/thesis_2025/<name>.R to ",
         "config/parsers/custom/<name>.R and edit it there")
  }
  parsers <- articles_load_parsers(outlets)
  for (k in c("outcome", "route", "parser_path", "new_headline", "new_author", "new_text")) cand[[k]] <- NA_character_
  cand$new_published_at <- as.POSIXct(NA, tz = "UTC")
  cand$new_paywall <- NA
  for (i in seq_len(nrow(cand))) {
    outlet <- as.list(cand[i, c("domain", "parser_choice", "paperboy_file")])
    html <- tryCatch(raw_read(cand$rel_path[i], raw_root), error = function(e) NULL)
    resp <- if (is.null(html)) list(success = TRUE, status_code = 200L, body = NA_character_)
            else list(success = TRUE, status_code = 200L, body = html)
    r <- articles_route_response(resp, cand$url[i], outlet, parsers, rules)
    if (is.null(html)) r$outcome <- "stored_page_missing"
    cand$outcome[i] <- r$outcome; cand$route[i] <- r$route; cand$parser_path[i] <- r$parser_path
    cand$new_published_at[i] <- r$fields$published_at
    cand$new_headline[i] <- r$fields$headline; cand$new_author[i] <- r$fields$author; cand$new_text[i] <- r$fields$text
    cand$new_paywall[i] <- r$paywall
  }
  cand
}

#' What a re-parse would do, per outlet: pages, fields found, routes
articles_reparse_summary <- function(res) {
  if (!nrow(res)) return(data.frame())
  d <- data.frame(domain = res$domain, pages = 1, date = !is.na(res$new_published_at), headline = !is.na(res$new_headline),
                  author = !is.na(res$new_author), text = !is.na(res$new_text),
                  article = res$route %in% "article", paywalled_teaser = res$route %in% "article" & res$new_paywall %in% TRUE,
                  error = res$route %in% "error", still_failing = res$route %in% "parse_failure",
                  other = !res$route %in% c("article", "error", "parse_failure"),
                  no_fetch_time = res$route %in% "article" & is.na(res$fetched_at))
  out <- stats::aggregate(. ~ domain, d, sum)
  out[order(-out$pages), ]
}

#' Two parsers side by side on the same stored pages (old compare_results, offline)
#' @return list(pages = per-page fields of both, summary = match rate per field)
articles_reparse_compare <- function(cand, raw_root, a = "thesis_2025", b = "paperboy", rules = articles_load_rules()) {
  ra <- articles_reparse(cand, raw_root, a, rules); rb <- articles_reparse(cand, raw_root, b, rules)
  same <- function(x, y) (is.na(x) & is.na(y)) | (!is.na(x) & !is.na(y) & x == y)
  pages <- data.frame(failure_id = cand$failure_id, url = cand$url,
                      route_a = ra$route, route_b = rb$route,
                      date = same(format(ra$new_published_at), format(rb$new_published_at)),
                      headline = same(ra$new_headline, rb$new_headline), author = same(ra$new_author, rb$new_author),
                      text = same(ra$new_text, rb$new_text))
  names(pages)[3:4] <- paste0("route_", c(a, b))
  pages$all_same <- pages$date & pages$headline & pages$author & pages$text
  summary <- data.frame(field = c("date", "headline", "author", "text", "all"),
                        same_share = round(c(mean(pages$date), mean(pages$headline), mean(pages$author),
                                             mean(pages$text), mean(pages$all_same)), 3))
  summary$articles_a <- sum(ra$route == "article"); summary$articles_b <- sum(rb$route == "article")
  list(pages = pages, summary = summary)
}

#' Write repaired pages as articles, resolve their failures, raise the links to done (one transaction)
#'
#' Only pages that now route to article and whose fetch time is known; per
#' link the newest failure. The article is a new version (source
#' offline_reparse, paywall from the rules); it becomes current only if the
#' link has no current article yet.
#' @param res result of articles_reparse()
#' @return list(articles, failures_resolved, links_done, skipped_no_fetch_time)
articles_reparse_apply <- function(con, res, run_id) {
  ok <- res[res$route %in% "article", ]
  skipped <- sum(is.na(ok$fetched_at))
  ok <- ok[!is.na(ok$fetched_at), ]
  ok <- ok[order(ok$link_id, -ok$failure_id), ]
  ok <- ok[!duplicated(ok$link_id), ]
  if (!nrow(ok)) return(list(articles = 0, failures_resolved = 0, links_done = 0, skipped_no_fetch_time = skipped))
  up <- data.frame(failure_id = ok$failure_id, link_id = ok$link_id, request_id = ok$request_id,
                   accessed_at = format(ok$fetched_at, "%Y-%m-%d %H:%M:%OS3+00", tz = "UTC"),
                   published_at = format(ok$new_published_at, "%Y-%m-%d %H:%M:%OS3+00", tz = "UTC"),
                   headline = ok$new_headline, author = ok$new_author, text = ok$new_text,
                   paywall = as.integer(ok$new_paywall), parser_path = ok$parser_path)
  db_transaction(con, {
    DBI::dbWriteTable(con, "rp_up", up, temporary = TRUE, overwrite = TRUE)
    art <- DBI::dbGetQuery(con, "
      INSERT INTO articles.articles (link_id, run_id, request_id, accessed_at, published_at, headline, author, text, paywall,
                                     paywall_source, parser_version_id, paywall_rule_version_id, source, is_current)
      SELECT u.link_id, $1, u.request_id, u.accessed_at::timestamptz, u.published_at::timestamptz, u.headline, u.author, u.text,
             u.paywall::boolean, 'rule',
             (SELECT rule_version_id FROM config.rule_versions rv WHERE rv.path = u.parser_path ORDER BY rule_version_id DESC LIMIT 1),
             (SELECT rule_version_id FROM config.rule_versions rv WHERE rv.path = 'config/rules/paywall.yaml' ORDER BY rule_version_id DESC LIMIT 1),
             'offline_reparse',
             NOT EXISTS (SELECT 1 FROM articles.articles a WHERE a.link_id = u.link_id AND a.is_current)
      FROM rp_up u
      ON CONFLICT (link_id, run_id) DO NOTHING
      RETURNING article_id, link_id", params = list(run_id))
    DBI::dbWriteTable(con, "rp_art", art, temporary = TRUE, overwrite = TRUE)
    resolved <- DBI::dbExecute(con, "
      UPDATE articles.parse_failures f SET resolved_article_id = a.article_id, resolved_at = now()
      FROM rp_art a WHERE f.link_id = a.link_id AND f.resolved_article_id IS NULL")
    done <- DBI::dbExecute(con, "
      UPDATE links.links l SET status = 'done', status_reason = 'offline_reparse'
      FROM rp_art a
      WHERE l.link_id = a.link_id AND links.status_rank('done') > links.status_rank(l.status)
        AND EXISTS (SELECT 1 FROM articles.articles x WHERE x.link_id = l.link_id AND x.is_current)")
    DBI::dbExecute(con, "DROP TABLE rp_up; DROP TABLE rp_art", immediate = TRUE)
    list(articles = nrow(art), failures_resolved = resolved, links_done = done, skipped_no_fetch_time = skipped)
  })
}

#' A re-parse run: dry run (report only) or apply (writes, as run kind 'reparse')
#'
#' @return list(run_id (NULL for a dry run), results, summary, applied)
articles_reparse_run <- function(con, outlets = NULL, failure_ids = NULL, parser_choice = NULL, apply = FALSE,
                                 started_by = Sys.getenv("NEWS_STARTED_BY", "terminal"), label = NULL,
                                 settings = config_read_settings()) {
  cand <- articles_reparse_candidates(con, outlets, failure_ids)
  res <- articles_reparse(cand, raw_root(settings), parser_choice)
  summary <- articles_reparse_summary(res)
  if (!apply) return(list(run_id = NULL, results = res, summary = summary, applied = NULL))
  r <- run_start(con, "reparse", label = label, outlets = outlets, started_by = started_by,
                 parameters = list(parser = parser_choice %||% "configured", failure_ids = failure_ids, candidates = nrow(cand)))
  applied <- tryCatch(articles_reparse_apply(con, res, r$run_id), error = function(e) {
    run_finish(con, r$run_id, "failed", error_message = conditionMessage(e)); stop(e)
  })
  run_finish(con, r$run_id, "done", c(list(candidates = nrow(cand)), applied))
  list(run_id = r$run_id, results = res, summary = summary, applied = applied)
}
