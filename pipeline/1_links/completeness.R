# ==============================================================================
# pipeline/1_links/completeness.R: is every newspaper of a links run complete? (LINKS-8)
# ==============================================================================
#
# Purpose:   Zorbey, 2026-12-10: a newspaper never counts as collected for a
#            window unless its links are certainly complete. When a links run
#            ends (and again when a retry pass of it ends), every newspaper of
#            the main run gets a verdict, stored in links.completeness_checks:
#            complete / incomplete / failed / unverified, with reasons and the
#            evidence (the SQL is links.completeness() in
#            database/views/15_links_completeness.sql; the volume is judged for
#            the whole window, every week and every month, Zorbey 2026-12-11).
#            Only complete newspapers
#            (and ones Zorbey accepted by hand) count as collected in the
#            dashboard. Replaces the old human look at the per-domain overview
#            and the zero-day heatmap (L-35). Holiday weeks pass (Zorbey
#            2026-12-11, LINKS-12): links_holidays turns
#            links.completeness.holiday_weeks into the holiday days around the
#            window; weeks containing one are not judged (warning only).
#            Wayback only with a reason (Zorbey 2026-12-12, WB-1/WB-7): open
#            Wayback lookups are a reason (wayback_required) only for the
#            outlets in links.completeness.wayback_required_outlets, with low
#            volume or days without links, or when the run started more than
#            wayback_required_after_days after the window; otherwise a warning.
#            - links_completeness_check: run the check, store one row per newspaper;
#            - links_completeness_report: the newest verdicts with explanations;
#            - links_completeness_print: the report for the terminal;
#            - links_completeness_accept: Zorbey accepts a newspaper despite its
#              reasons (a new row, verdict accepted, with his note).
# Inputs:    a connection (writer for the writes), a main links run id, settings.
# Outputs:   data frames of checks.
# Side effects: inserts into links.completeness_checks.
# ==============================================================================

#' Thresholds of the check (links.completeness in config/settings.yaml, with the defaults of links.completeness())
links_completeness_settings <- function(settings) {
  d <- list(min_share = 0.5, week_min_share = 0.5, month_min_share = 0.5, zero_day_min_expected = 20,
            reference_days = 60L, min_reference_days = 14L, dates_after_share = 0.25,
            wayback_required_outlets = character(), wayback_required_after_days = 90L)
  th <- utils::modifyList(d, settings$links$completeness %||% list())
  th$wayback_required_outlets <- as.character(unlist(th$wayback_required_outlets))
  th[names(d)]                                       # only the thresholds links.completeness() takes
}

#' Easter Sunday of a year (anonymous Gregorian algorithm)
links_easter_sunday <- function(year) {
  a <- year %% 19; b <- year %/% 100; c <- year %% 100; d <- b %/% 4; e <- b %% 4
  f <- (b + 8) %/% 25; g <- (b - f + 1) %/% 3; h <- (19 * a + b - d - g + 15) %% 30
  i <- c %/% 4; k <- c %% 4; l <- (32 + 2 * e + 2 * i - h - k) %% 7; m <- (a + 11 * h + 22 * l) %/% 451
  n <- h + l - 7 * m + 114
  as.Date(sprintf("%04d-%02d-%02d", year, n %/% 31, n %% 31 + 1))
}

#' Holiday days from a year before the window to a year after it (links.completeness.holiday_weeks)
#'
#' @param cfg list(dates = "MM-DD" every year, easter_offsets = days from Easter Sunday); NULL: none
#' @return sorted Date vector
links_holidays <- function(window_from, window_to, cfg) {
  if (is.null(cfg)) return(as.Date(character()))
  years <- seq(as.integer(format(as.Date(window_from), "%Y")) - 1L, as.integer(format(as.Date(window_to), "%Y")) + 1L)
  fixed <- as.Date(as.vector(outer(years, unlist(cfg$dates), paste, sep = "-")), "%Y-%m-%d")
  off <- as.integer(unlist(cfg$easter_offsets))
  easter <- if (length(off)) do.call(c, lapply(years, function(y) links_easter_sunday(y) + off)) else as.Date(character())
  sort(unique(stats::na.omit(c(fixed, easter))))
}

#' Judge every newspaper of a main links run and store the verdicts
#'
#' @param run_id the main links run (a retry pass is judged with its main run: pass that one)
#' @param checked_by the run whose end triggers the check (NULL when a tool checks)
#' @return the stored rows (data.frame; zero rows for a run that crawled nothing)
links_completeness_check <- function(con, run_id, settings = config_read_settings(), checked_by = NULL) {
  th <- links_completeness_settings(settings)
  hcfg <- settings$links$completeness$holiday_weeks
  w <- DBI::dbGetQuery(con, "SELECT window_from, window_to FROM ops.runs WHERE run_id = $1", params = list(as.numeric(run_id)))
  hol <- if (nrow(w) && !anyNA(w[1, ])) links_holidays(w$window_from[1], w$window_to[1], hcfg) else as.Date(character())
  DBI::dbGetQuery(con, "
    INSERT INTO links.completeness_checks (
      run_id, outlet_id, checked_by_run_id, verdict, reasons, warnings, window_from, window_to,
      sitemaps, sitemaps_ok, sitemaps_retry, sitemaps_failed, roots_failed, files_failed, wayback_lookups, wayback_failed,
      links_window, links_dated, links_undated, links_after, links_edited, per_day, expected_per_day, reference_days,
      reference_from, reference_to, share, zero_days, low_weeks, low_months, details, settings)
    SELECT $1::bigint, c.outlet_id, $2::bigint, c.verdict, c.reasons, c.warnings, c.window_from, c.window_to,
           c.sitemaps, c.sitemaps_ok, c.sitemaps_retry, c.sitemaps_failed, c.roots_failed, c.files_failed,
           c.wayback_lookups, c.wayback_failed, c.links_window, c.links_dated, c.links_undated, c.links_after,
           c.links_edited, c.per_day, c.expected_per_day, c.reference_days, c.reference_from, c.reference_to, c.share,
           c.zero_days, c.low_weeks, c.low_months, c.details, $10::jsonb
    FROM links.completeness($1::bigint, $3::numeric, $4::numeric, $5::numeric, $6::numeric, $7::integer, $8::integer, $9::numeric,
                            $11::date[], $12::text[], $13::integer) c
    RETURNING check_id, outlet_id, verdict",
    params = list(as.numeric(run_id), if (is.null(checked_by)) NA_real_ else as.numeric(checked_by),
                  th$min_share, th$week_min_share, th$month_min_share, th$zero_day_min_expected,
                  as.integer(th$reference_days), as.integer(th$min_reference_days), th$dates_after_share,
                  as.character(jsonlite::toJSON(c(th, list(holiday_weeks = hcfg)), auto_unbox = TRUE)),
                  paste0("{", paste(format(hol), collapse = ","), "}"),
                  paste0("{", paste(th$wayback_required_outlets, collapse = ","), "}"),
                  as.integer(th$wayback_required_after_days)))
}

#' The newest verdict per newspaper of a run, with the explanation
#' @return data.frame(domain, verdict, collected, per_day, expected_per_day, share, explanation, ...)
links_completeness_report <- function(con, run_id) {
  DBI::dbGetQuery(con, "
    SELECT domain, verdict, collected, links_window, links_dated, links_undated, per_day, expected_per_day, share,
           zero_days, wayback_lookups, wayback_failed, explanation, check_id, checked_at
    FROM dashboard.links_completeness WHERE run_id = $1::bigint ORDER BY collected, verdict, domain",
    params = list(as.numeric(run_id)))
}

#' Print the verdicts of a run for the terminal (jobs/run_links.R, tools/links_completeness.R)
links_completeness_print <- function(con, run_id) {
  r <- tryCatch(links_completeness_report(con, run_id), error = function(e) {
    cat(sprintf("\nCompleteness check of run %s could not be read: %s\n", run_id, conditionMessage(e)))
    NULL
  })
  if (is.null(r)) return(invisible(NULL))
  if (!nrow(r)) {
    cat(sprintf("\nRun %s has no completeness check (no crawl, or not checked yet).\n", run_id))
    return(invisible(r))
  }
  tab <- table(factor(r$verdict, levels = c("complete", "accepted", "unverified", "incomplete", "failed")))
  cat(sprintf("\nCompleteness of run %s: %s.\n", run_id, paste(sprintf("%s %d", names(tab), as.integer(tab))[tab > 0], collapse = ", ")))
  cat("Only complete (and accepted) newspapers count as collected for this window.\n")
  bad <- r[!r$collected, ]
  for (i in seq_len(nrow(bad))) {
    cat(sprintf("  %-26s %-10s %s\n", bad$domain[i], bad$verdict[i], bad$explanation[i] %||% ""))
  }
  invisible(r)
}

#' Accept a newspaper of a run despite its reasons (Zorbey's decision, recorded with his note)
#'
#' Copies the newest check of (run, newspaper) with verdict accepted. The reasons stay visible.
#' @return the new check id
links_completeness_accept <- function(con, run_id, domain, note) {
  if (is.null(note) || !nzchar(trimws(note))) stop("A note is required: why is this newspaper complete after all?")
  res <- DBI::dbGetQuery(con, "
    INSERT INTO links.completeness_checks (
      run_id, outlet_id, checked_by_run_id, verdict, reasons, warnings, window_from, window_to,
      sitemaps, sitemaps_ok, sitemaps_retry, sitemaps_failed, roots_failed, files_failed, wayback_lookups, wayback_failed,
      links_window, links_dated, links_undated, links_after, links_edited, per_day, expected_per_day, reference_days,
      reference_from, reference_to, share, zero_days, low_weeks, low_months, details, settings, note)
    SELECT k.run_id, k.outlet_id, NULL, 'accepted', k.reasons, k.warnings, k.window_from, k.window_to,
           k.sitemaps, k.sitemaps_ok, k.sitemaps_retry, k.sitemaps_failed, k.roots_failed, k.files_failed,
           k.wayback_lookups, k.wayback_failed, k.links_window, k.links_dated, k.links_undated, k.links_after,
           k.links_edited, k.per_day, k.expected_per_day, k.reference_days, k.reference_from, k.reference_to, k.share,
           k.zero_days, k.low_weeks, k.low_months, k.details, k.settings, $3
    FROM links.completeness_checks k JOIN config.outlets o ON o.outlet_id = k.outlet_id
    WHERE k.run_id = $1::bigint AND o.domain = $2
    ORDER BY k.check_id DESC LIMIT 1
    RETURNING check_id",
    params = list(as.numeric(run_id), domain, trimws(note)))
  if (!nrow(res)) stop(sprintf("Run %s has no completeness check for %s.", run_id, domain))
  res$check_id
}
