# ==============================================================================
# core/wayback.R: what the links stage and the dashboard both need about Wayback runs (WB-3)
# ==============================================================================
#
# Purpose:   Since WB-1/WB-2 (Zorbey 2026-12-12) the Wayback check is its own
#            run, started per window and outlets when there is a reason. Two
#            rules about such runs are needed by the links stage
#            (pipeline/1_links/run.R, wayback_pass.R), by tools/links_preflight.R
#            and by the dashboard's Wayback form (app/tabs/scrape_wayback.R), so
#            they live here once:
#            - wayback_busy: the runs that read from archive.org now. One
#              archive.org job at a time: two double the request rate, and
#              archive.org answers 429 (runs 166, 172);
#            - wayback_estimate: requests and hours a Wayback run needs for a
#              number of open lookups (one CDX call plus about 8 archived
#              versions each, run 166; one request every 3 s).
# Inputs:    a connection (any login that can read ops.runs); settings.
# Outputs:   data frames.
# Side effects: none (reads ops.runs).
# ==============================================================================

#' Runs that read from archive.org now: a Wayback pass, a links run with its own Wayback steps,
#' or a save to the Wayback Machine (WB-6)
#' @param except a run id not to count (the caller's own run)
#' @return data.frame(run_id, kind, label)
wayback_busy <- function(con, except = NULL) {
  DBI::dbGetQuery(con, "
    SELECT run_id, kind, label FROM ops.runs
    WHERE status = 'running' AND run_id IS DISTINCT FROM $1::bigint
      AND ((kind = 'links' AND (parameters->>'pass' = 'wayback'
                                OR (coalesce(parameters->>'pass', 'main') = 'main'
                                    AND coalesce((parameters->>'wayback')::boolean, false))))
           OR kind = 'wayback_save')
    ORDER BY run_id", params = list(if (is.null(except)) NA_real_ else as.numeric(except)))
}

#' How long a Wayback run takes: every open lookup is one CDX call plus the archived versions it
#' reads (about links.wayback.estimate_versions_per_lookup each; 7.9 in run 166), at one Wayback
#' request every links.wayback.min_interval_seconds
#' @param open number of open lookups (vector)
#' @return data.frame(requests, hours)
wayback_estimate <- function(open, settings = config_read_settings()) {
  w <- settings$links$wayback
  per <- as.numeric(w$estimate_versions_per_lookup %||% 8)
  requests <- round(as.numeric(open) * (1 + per))
  data.frame(requests = requests, hours = round(requests * as.numeric(w$min_interval_seconds %||% 3) / 3600, 1))
}
