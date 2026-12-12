# ==============================================================================
# tools/links_diagnosis.R: what went right and wrong in a links run (TODO LINKS-17)
# ==============================================================================
#
# Purpose:   A report on one finished links run, for the morning after an
#            unattended run. Flags first, evidence after:
#              RED    act on it (run not done, blocks, failed crawls, failed or
#                     missing completeness verdicts, outlets without links);
#              AMBER  look at it (incomplete or unverified verdicts, missing
#                     sitemap files, IP changes, monthly dips, links an earlier
#                     run found and this one did not, discovery proposals);
#            each with the command that addresses it where there is one.
#            Sections: run record; VPN identity; run events; HTTP results per
#            outlet (outlet requests and Wayback requests apart); blocks;
#            crawl statuses; completeness verdicts (LINKS-8); links per outlet
#            and month; comparison with earlier runs of an overlapping window
#            (--compare) and with the thesis link set (run 4, automatic when
#            the window overlaps 2025-01-01..2025-02-23: the live check of
#            LINKS-2; differences from sitemaps changed since 2025 are expected);
#            a discovery run (--discovery); database integrity checks.
#            Links are dated as links.population() dates them (sitemap_date).
# Inputs:    --run RUN_ID            a main links run
#            [--compare ID,ID]       earlier links runs to compare with
#            [--discovery RUN_ID]    a discovery run to summarise
#            [--out FILE]            write the report as Markdown (default: terminal only)
#            [--db main|test]
# Outputs:   the flags on the terminal; the full report in --out.
#            Exit status 0 when the report was written, 1 if it failed.
# Side effects: read-only on the database; writes only the --out file.
# Usage:     Rscript tools/links_diagnosis.R --run 170 --compare 166 --discovery 171 --out report.md
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default

THESIS_RUN <- 4
THESIS_FROM <- as.Date("2025-01-01")
THESIS_TO <- as.Date("2025-02-23")

#' A data.frame as a Markdown table (NA shown empty); "(none)" when it has no rows
diag_md_table <- function(d, max_rows = 200) {
  if (is.null(d) || !nrow(d)) return("(none)")
  d <- utils::head(d, max_rows)
  cells <- vapply(d, function(x) { x <- as.character(x); x[is.na(x)] <- ""; gsub("|", "/", x, fixed = TRUE) },
                  character(nrow(d)))
  if (is.null(dim(cells))) cells <- matrix(cells, nrow = 1)
  c(paste0("| ", paste(names(d), collapse = " | "), " |"),
    paste0("|", paste(rep("---", ncol(d)), collapse = "|"), "|"),
    apply(cells, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
}

#' Pivot long (domain, key, value) to wide, one row per domain
diag_wide <- function(d, key, value, fill = 0L) {
  if (!nrow(d)) return(d)
  keys <- sort(unique(d[[key]]))
  doms <- sort(unique(d$domain))
  w <- data.frame(domain = doms)
  for (k in keys) {
    sub <- d[d[[key]] == k, ]
    w[[as.character(k)]] <- sub[[value]][match(doms, sub$domain)]
    w[[as.character(k)]][is.na(w[[as.character(k)]])] <- fill
  }
  w
}

#' The run row, or stop
diag_run_row <- function(con, run_id) {
  r <- DBI::dbGetQuery(con, "
    SELECT run_id, kind, status, label, window_from, window_to, started_at, finished_at, heartbeat_at,
           round(extract(epoch FROM coalesce(finished_at, now()) - started_at) / 3600, 2) AS hours,
           error_message, git_commit, git_dirty, host, parent_run_id,
           parameters->>'pass' AS pass, parameters->>'wayback' AS wayback, parameters->>'sitemaps' AS sitemaps,
           cardinality(outlets) AS outlets
    FROM ops.runs WHERE run_id = $1::bigint", params = list(run_id))
  if (!nrow(r) || r$kind != "links") stop(sprintf("Run %s is not a links run.", run_id))
  r
}

#' HTTP results per outlet, outlet requests and Wayback requests apart
diag_requests <- function(con, run_id) {
  DBI::dbGetQuery(con, "
    WITH r AS (
      SELECT o.domain, q.status_code, q.outcome, q.total_ms, q.url ~ '^https?://web\\.archive\\.org' AS wb
      FROM ops.requests q LEFT JOIN config.outlets o USING (outlet_id) WHERE q.run_id = $1::bigint)
    SELECT coalesce(domain, '(none)') AS domain,
           count(*) FILTER (WHERE NOT wb) AS requests,
           count(*) FILTER (WHERE NOT wb AND status_code BETWEEN 200 AND 299) AS ok_2xx,
           count(*) FILTER (WHERE NOT wb AND status_code = 403) AS s403,
           count(*) FILTER (WHERE NOT wb AND status_code = 404) AS s404,
           count(*) FILTER (WHERE NOT wb AND status_code = 429) AS s429,
           count(*) FILTER (WHERE NOT wb AND status_code >= 500) AS s5xx,
           count(*) FILTER (WHERE NOT wb AND status_code IS NULL) AS no_answer,
           count(*) FILTER (WHERE NOT wb AND outcome IN ('xml_parse_error', 'unsupported_root_tag')) AS bad_xml,
           round(avg(total_ms) FILTER (WHERE NOT wb)) AS avg_ms,
           count(*) FILTER (WHERE wb) AS wayback,
           count(*) FILTER (WHERE wb AND (status_code IS NULL OR status_code = 429 OR status_code >= 500)) AS wayback_failed
    FROM r GROUP BY 1 ORDER BY 1", params = list(run_id))
}

#' Links of the run per outlet and month (dated as links.population() dates them), plus totals
diag_volume <- function(con, run_id, from, to) {
  monthly <- DBI::dbGetQuery(con, "
    SELECT o.domain, to_char(s.sitemap_date, 'YYYY-MM') AS month, count(DISTINCT s.link_id) AS n
    FROM links.link_sightings s JOIN links.links l USING (link_id) JOIN config.outlets o ON o.outlet_id = l.outlet_id
    WHERE s.run_id = $1::bigint AND s.sitemap_date BETWEEN $2::date AND $3::date
    GROUP BY 1, 2", params = list(run_id, from, to))
  totals <- DBI::dbGetQuery(con, "
    SELECT o.domain,
           count(DISTINCT s.link_id) AS links_seen,
           count(DISTINCT s.link_id) FILTER (WHERE s.sitemap_date BETWEEN $2::date AND $3::date) AS in_window,
           count(DISTINCT s.link_id) FILTER (WHERE s.sitemap_date IS NULL) AS undated,
           count(DISTINCT s.link_id) FILTER (WHERE l.first_seen_run_id = $1::bigint) AS new_links
    FROM links.link_sightings s JOIN links.links l USING (link_id) JOIN config.outlets o ON o.outlet_id = l.outlet_id
    WHERE s.run_id = $1::bigint GROUP BY 1 ORDER BY 1", params = list(run_id, from, to))
  list(monthly = monthly, totals = totals)
}

#' Links per outlet found by both runs, only by this run, only by the other run, over [from, to]
diag_compare <- function(con, run_id, other_id, from, to) {
  DBI::dbGetQuery(con, "
    WITH a AS (SELECT DISTINCT link_id FROM links.link_sightings
               WHERE run_id = $1::bigint AND (sitemap_date BETWEEN $3::date AND $4::date)),
         b AS (SELECT DISTINCT link_id FROM links.link_sightings
               WHERE run_id = $2::bigint AND (sitemap_date BETWEEN $3::date AND $4::date)),
         j AS (SELECT coalesce(a.link_id, b.link_id) AS link_id, a.link_id IS NOT NULL AS in_a, b.link_id IS NOT NULL AS in_b
               FROM a FULL JOIN b ON a.link_id = b.link_id)
    SELECT o.domain, count(*) FILTER (WHERE in_a AND in_b) AS both_runs,
           count(*) FILTER (WHERE in_a AND NOT in_b) AS only_this_run,
           count(*) FILTER (WHERE in_b AND NOT in_a) AS only_other_run
    FROM j JOIN links.links l USING (link_id) JOIN config.outlets o ON o.outlet_id = l.outlet_id
    GROUP BY 1 ORDER BY 1", params = list(run_id, other_id, from, to))
}

main <- function() {
  run_id <- suppressWarnings(as.numeric(arg_value("--run")))
  if (length(run_id) != 1 || is.na(run_id)) stop("--run RUN_ID is required (a main links run)")
  db <- arg_value("--db", "main")
  con <- db_connect("reader", db)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  flags <- list()
  flag <- function(level, topic, message, action = NA_character_) {
    flags[[length(flags) + 1L]] <<- data.frame(level = level, topic = topic, message = message, action = action)
  }
  md <- character()
  section <- function(title, ...) md <<- c(md, "", paste("##", title), "", ...)

  run <- diag_run_row(con, run_id)
  from <- run$window_from; to <- run$window_to
  retry_cmd <- sprintf("switch the VPN server, then: Rscript jobs/run_links.R --from %s --to %s --retry-of %s", from, to, run_id)
  if (run$pass %in% c("retry", "wayback")) flag("AMBER", "run", sprintf("this is a %s pass: its completeness verdicts belong to its main run", run$pass),
                                                 sprintf("Rscript tools/links_diagnosis.R --run %s", run$parent_run_id))

  # 1. Run record
  if (run$status != "done") {
    flag("RED", "run", sprintf("run status is '%s'%s", run$status,
                               if (is.na(run$error_message)) "" else paste(":", run$error_message)),
         if (run$status == "running") "still running: wait, or read the dashboard's live progress" else
           sprintf("read the job log in data/logs/jobs/; restart the window: Rscript jobs/run_links.R --from %s --to %s", from, to))
  }
  if (isTRUE(run$git_dirty)) flag("AMBER", "run", "the run used uncommitted code (git_dirty): commit before you cite it")
  section("Run", diag_md_table(run[, c("run_id", "status", "window_from", "window_to", "started_at", "finished_at", "hours",
                                       "pass", "wayback", "sitemaps", "outlets", "git_commit", "git_dirty", "error_message")]))

  # 2. VPN identity
  idc <- DBI::dbGetQuery(con, "
    SELECT result, count(*) AS checks, count(DISTINCT ip_address) AS ips, min(checked_at) AS first, max(checked_at) AS last
    FROM ops.identity_checks WHERE run_id = $1::bigint GROUP BY 1 ORDER BY 1", params = list(run_id))
  ips <- DBI::dbGetQuery(con, "
    SELECT host(i.ip_address) AS ip, d.provider, d.country, count(*) AS checks, min(i.checked_at) AS first, max(i.checked_at) AS last
    FROM ops.identity_checks i LEFT JOIN ops.identities d USING (identity_id)
    WHERE i.run_id = $1::bigint AND i.ip_address IS NOT NULL GROUP BY 1, 2, 3 ORDER BY min(i.checked_at)", params = list(run_id))
  refused <- idc[grepl("^refused", idc$result), ]
  if (nrow(refused)) flag("RED", "vpn", sprintf("VPN gate refused %d time(s): %s", sum(refused$checks), paste(refused$result, collapse = ", ")),
                          "check the VPN app (auto-connect, same provider); a refused_changed means it reconnected to another provider")
  if (any(idc$result == "ok_changed")) flag("AMBER", "vpn", sprintf("the VPN reconnected to another IP of the same provider %d time(s) (followed)",
                                                                    sum(idc$checks[idc$result == "ok_changed"])))
  if (!nrow(idc)) flag("RED", "vpn", "no identity check recorded: the run sent no request or its buffer was not uploaded")
  section("VPN identity", diag_md_table(idc), "", diag_md_table(ips))

  # 3. Run events
  ev <- DBI::dbGetQuery(con, "
    SELECT e.level, e.kind, coalesce(o.domain, '') AS domain, count(*) AS n, min(left(e.message, 220)) AS example
    FROM ops.run_events e LEFT JOIN config.outlets o USING (outlet_id) WHERE e.run_id = $1::bigint
    GROUP BY 1, 2, 3 ORDER BY CASE e.level WHEN 'error' THEN 1 WHEN 'warning' THEN 2 ELSE 3 END, 4 DESC", params = list(run_id))
  for (k in unique(ev$kind[ev$level == "error"])) {
    flag("RED", "events", sprintf("error event '%s' (%s)", k, paste(unique(ev$domain[ev$kind == k & nzchar(ev$domain)]), collapse = ", ")))
  }
  hints <- c(network_lost = "the connection dropped; see whether the run waited it out (run_stopped follows if not)",
             run_stopped = "the run stopped early: restart the window",
             wayback_unavailable = "the Wayback Machine failed repeatedly; its lookups are missing (wayback_failed in the verdicts)",
             sitemap_busy = "another run held these sitemaps: they were skipped",
             on_battery = "the run started on battery",
             vpn_not_changed = "the retry pass ran from the main run's IP",
             completeness_check_failed = "no completeness verdict: run Rscript tools/links_completeness.R --run <id>",
             wayback_error = "single Wayback lookups failed")
  for (k in intersect(names(hints), unique(ev$kind[ev$level == "warning"]))) {
    flag("AMBER", "events", sprintf("warning '%s' x%d: %s", k, sum(ev$n[ev$kind == k]), hints[[k]]))
  }
  section("Run events", diag_md_table(ev))

  # 4. HTTP results per outlet and blocks
  rq <- diag_requests(con, run_id)
  blocked <- rq[rq$s403 + rq$s429 > 0, ]
  if (nrow(blocked)) flag("RED", "blocked", sprintf("403/429 answers from: %s", paste(sprintf("%s (%d)", blocked$domain, blocked$s403 + blocked$s429), collapse = ", ")),
                          retry_cmd)
  missing <- rq[rq$s404 > 0, ]
  if (nrow(missing)) flag("AMBER", "http", sprintf("404 sitemap files at: %s", paste(sprintf("%s (%d)", missing$domain, missing$s404), collapse = ", ")),
                          "if a top-level sitemap is 404 (roots_failed below), it moved: see the discovery section")
  silent <- rq[rq$requests > 0 & rq$no_answer / pmax(rq$requests, 1) > 0.05, ]
  if (nrow(silent)) flag("AMBER", "http", sprintf("more than 5%% of requests without an answer: %s", paste(silent$domain, collapse = ", ")))
  badxml <- rq[rq$bad_xml > 0, ]
  if (nrow(badxml)) flag("AMBER", "http", sprintf("unreadable XML at: %s", paste(sprintf("%s (%d)", badxml$domain, badxml$bad_xml), collapse = ", ")))
  wbf <- sum(rq$wayback_failed); wbn <- sum(rq$wayback)
  if (wbn > 0 && wbf / wbn > 0.1) flag("AMBER", "wayback", sprintf("%d of %d Wayback requests failed", wbf, wbn))
  bl <- DBI::dbGetQuery(con, "
    SELECT o.domain, b.kind, count(*) AS n, min(b.detected_at) AS first, max(b.detected_at) AS last
    FROM ops.blocks b JOIN config.outlets o USING (outlet_id) WHERE b.run_id = $1::bigint GROUP BY 1, 2 ORDER BY 1, 2",
    params = list(run_id))
  if (nrow(bl)) flag("RED", "blocked", sprintf("block records: %s", paste(sprintf("%s %s", bl$domain, bl$kind), collapse = ", ")), retry_cmd)
  section("HTTP results per outlet", "Outlet requests and Wayback requests counted apart.", "", diag_md_table(rq), "", "Blocks:", "", diag_md_table(bl))

  # 5. Crawl statuses
  cr <- DBI::dbGetQuery(con, "
    SELECT o.domain, c.status, count(*) AS n
    FROM links.sitemap_crawls c JOIN config.sitemaps s USING (sitemap_id) JOIN config.outlets o ON o.outlet_id = s.outlet_id
    WHERE c.run_id = $1::bigint GROUP BY 1, 2", params = list(run_id))
  bad <- cr[cr$status %in% c("total_error", "in_progress"), ]
  if (nrow(bad)) flag("RED", "crawls", sprintf("crawls not finished (total_error / in_progress): %s",
                                               paste(sprintf("%s %s x%d", bad$domain, bad$status, bad$n), collapse = ", ")),
                      "see the reasons in the run events and the verdicts; a lost connection needs a rerun of the window")
  rt <- cr[cr$status == "partially_processed_and_moved_to_retry", ]
  if (nrow(rt)) flag("AMBER", "crawls", sprintf("crawls moved to retry: %s", paste(sprintf("%s x%d", rt$domain, rt$n), collapse = ", ")), retry_cmd)
  section("Crawl statuses (top-level sitemaps)", diag_md_table(diag_wide(cr, "status", "n")))

  # 6. Completeness verdicts (LINKS-8): what counts as collected
  judged <- if (run$pass %in% c("retry", "wayback")) run$parent_run_id else run_id
  cv <- DBI::dbGetQuery(con, "
    SELECT domain, verdict, collected, links_window, round(per_day, 1) AS per_day, round(expected_per_day, 1) AS usual_per_day,
           round(share, 2) AS share, zero_days, array_to_string(low_months, ' ') AS low_months,
           array_length(low_weeks, 1) AS low_weeks, sitemaps, sitemaps_failed, roots_failed, files_failed, wayback_failed,
           array_to_string(reasons, ', ') AS reasons, array_to_string(warnings, ', ') AS warnings, explanation
    FROM dashboard.links_completeness WHERE run_id = $1::bigint ORDER BY collected, verdict, domain", params = list(judged))
  if (!nrow(cv)) {
    flag("RED", "completeness", "no completeness verdict stored for this run, so no outlet counts as collected",
         sprintf("Rscript tools/links_completeness.R --run %s", judged))
  } else {
    tab <- table(factor(cv$verdict, levels = c("complete", "accepted", "unverified", "incomplete", "failed")))
    for (v in c("failed", "incomplete", "unverified")) {
      d <- cv[cv$verdict == v, ]
      if (!nrow(d)) next
      flag(if (v == "failed") "RED" else "AMBER", "completeness",
           sprintf("%d outlet(s) %s: %s", nrow(d), v, paste(sprintf("%s (%s)", d$domain, d$reasons), collapse = "; ")),
           if (v == "unverified") "no reference volume yet, or undated sitemaps: compare the monthly table by eye, then accept or rerun" else
             sprintf("per outlet: fix the cause, rerun, or accept a real gap: Rscript tools/links_completeness.R --run %s --accept <domain> --note \"why\"", judged))
    }
    # Wayback only with a reason (WB-1, WB-5): which outlets need a Wayback run, which were left unchecked on purpose
    due <- cv[grepl("wayback_required|wayback_failed", cv$reasons), ]
    if (nrow(due)) {
      flag("AMBER", "wayback", sprintf("a Wayback run is due for %d outlet(s): %s", nrow(due), paste(due$domain, collapse = ", ")),
           sprintf("Rscript jobs/run_links.R --wayback-of %s --outlets %s --dry-run (then without --dry-run; or the dashboard: Scrape > Links > Wayback)",
                   judged, paste(due$domain, collapse = ",")))
    }
    unchecked <- cv$domain[grepl("wayback_not_checked", cv$warnings)]
    section("Completeness verdicts", paste(sprintf("%s %d", names(tab), as.integer(tab)), collapse = " · "), "",
            if (length(unchecked)) paste0("Wayback Machine not checked, not required (WB-1): ", paste(unchecked, collapse = ", "), ".") else NULL,
            "",
            diag_md_table(cv[, setdiff(names(cv), "explanation")]), "", "Explanations:", "",
            sprintf("- **%s** (%s): %s", cv$domain, cv$verdict, ifelse(is.na(cv$explanation), "", cv$explanation)))
  }

  # 7. Volume per outlet and month (dips relative to the outlet's own median month in this run)
  vol <- diag_volume(con, run_id, from, to)
  if (nrow(vol$totals)) {
    none <- vol$totals[vol$totals$in_window == 0, ]
    if (nrow(none)) flag("RED", "volume", sprintf("no link in the window: %s", paste(none$domain, collapse = ", ")),
                         "check the outlet's sitemaps (discovery section) and crawl status")
  }
  outlets <- DBI::dbGetQuery(con, "SELECT unnest(outlets) AS domain FROM ops.runs WHERE run_id = $1::bigint", params = list(run_id))$domain
  absent <- setdiff(outlets, vol$totals$domain)
  if (length(absent)) flag("RED", "volume", sprintf("outlets of the run without any link: %s", paste(absent, collapse = ", ")))
  months <- format(seq(as.Date(format(from, "%Y-%m-01")), to, by = "month"), "%Y-%m")
  full <- months[-c(1, length(months))]                                   # first and last month may be partial
  dips <- character()
  for (d in unique(vol$monthly$domain)) {
    m <- vol$monthly[vol$monthly$domain == d, ]
    n <- m$n[match(full, m$month)]; n[is.na(n)] <- 0L
    med <- stats::median(n)
    if (length(n) >= 3 && med >= 100) {
      low <- full[n < 0.3 * med]
      if (length(low)) dips <- c(dips, sprintf("%s %s (median %d/month)", d, paste(low, collapse = " "), as.integer(med)))
    }
  }
  if (length(dips)) flag("AMBER", "volume", sprintf("months below 30%% of the outlet's median month: %s", paste(dips, collapse = "; ")),
                         "compare with the verdicts (low_months); real gaps, moved sitemaps or lastmods rewritten later")
  section("Links per outlet", sprintf("Window %s to %s. Dated as links.population() dates them (sitemap_date).", from, to), "",
          diag_md_table(vol$totals), "", "Links per outlet and month (in the window):", "",
          diag_md_table(diag_wide(vol$monthly, "month", "n")))

  # 8. Comparisons with earlier runs and the thesis link set
  cmp_ids <- arg_value("--compare")
  cmp_ids <- if (is.null(cmp_ids)) numeric() else as.numeric(strsplit(cmp_ids, ",", fixed = TRUE)[[1]])
  if (from <= THESIS_TO && to >= THESIS_FROM) cmp_ids <- unique(c(THESIS_RUN, cmp_ids))
  cmp_md <- character()
  for (other in cmp_ids[cmp_ids != run_id]) {
    o <- DBI::dbGetQuery(con, "SELECT run_id, status, window_from, window_to, label FROM ops.runs WHERE run_id = $1::bigint AND kind = 'links'",
                         params = list(other))
    if (!nrow(o)) { cmp_md <- c(cmp_md, sprintf("Run %s is not a links run: skipped.", other), ""); next }
    f <- max(from, o$window_from); t <- min(to, o$window_to)
    if (f > t) { cmp_md <- c(cmp_md, sprintf("Run %s (%s to %s) does not overlap: skipped.", other, o$window_from, o$window_to), ""); next }
    cmp <- diag_compare(con, run_id, other, f, t)
    cmp$missed_share <- round(cmp$only_other_run / pmax(cmp$both_runs + cmp$only_other_run, 1), 3)
    miss <- cmp[cmp$only_other_run >= 50 & cmp$missed_share > 0.02, ]
    if (nrow(miss)) {
      flag("AMBER", "compare", sprintf("vs run %s%s (%s to %s): this run misses links the other found at %s", other,
                                       if (other == THESIS_RUN) " (thesis link set)" else "", f, t,
                                       paste(sprintf("%s (%d, %.0f%%)", miss$domain, miss$only_other_run, 100 * miss$missed_share), collapse = ", ")),
           if (other == THESIS_RUN) "expected where sitemaps changed since 2025 (LINKS-2); look for outlets that should not differ" else
             "an unstable sitemap, a failed crawl in this run, or links dropped from the sitemap since")
    }
    cmp_md <- c(cmp_md, sprintf("**Run %s** (%s, %s, %s to %s), compared over %s to %s:", other, o$label, o$status,
                                o$window_from, o$window_to, f, t), "", diag_md_table(cmp), "")
  }
  section("Comparison with earlier runs", if (length(cmp_md)) cmp_md else "(no run to compare with)")

  # 9. Discovery run
  disc_id <- suppressWarnings(as.numeric(arg_value("--discovery")))
  if (length(disc_id) == 1 && !is.na(disc_id)) {
    dr <- DBI::dbGetQuery(con, "SELECT status, error_message FROM ops.runs WHERE run_id = $1::bigint AND kind = 'discovery'", params = list(disc_id))
    ds <- DBI::dbGetQuery(con, "
      SELECT d.domain, d.decision, count(*) AS n,
             count(*) FILTER (WHERE d.decision = 'accepted' AND s.sitemap_id IS NULL) AS accepted_not_in_config
      FROM links.sitemap_discovery d LEFT JOIN config.sitemaps s ON s.url = d.candidate_url
      WHERE d.run_id = $1::bigint GROUP BY 1, 2 ORDER BY 1, 2", params = list(disc_id))
    if (!nrow(dr) || dr$status != "done") flag("AMBER", "discovery", sprintf("discovery run %s did not finish (%s)", disc_id,
                                                                             if (nrow(dr)) dr$status else "missing"))
    new <- ds[ds$accepted_not_in_config > 0, ]
    if (nrow(new)) flag("AMBER", "discovery", sprintf("sitemaps found that config/sitemaps.yaml does not have: %s",
                                                      paste(sprintf("%s (%d)", new$domain, new$accepted_not_in_config), collapse = ", ")),
                        sprintf("read data/logs/discovery/run_%s_proposal.yaml; adopting it is your decision", disc_id))
    fl <- ds[ds$decision == "failed", ]
    if (nrow(fl)) flag("AMBER", "discovery", sprintf("discovery failed for: %s", paste(fl$domain, collapse = ", ")))
    section(sprintf("Discovery run %s", disc_id), diag_md_table(ds))
  }

  # 10. Database integrity
  ic <- tryCatch(DBI::dbGetQuery(con, "SELECT check_name, severity, count(*) AS n FROM dashboard.integrity_checks GROUP BY 1, 2 ORDER BY 2, 1"),
                 error = function(e) data.frame(check_name = paste("could not run:", conditionMessage(e)), severity = "error", n = NA))
  if (nrow(ic)) {
    flag("AMBER", "integrity",
         sprintf("integrity checks report: %s", paste(sprintf("%s (%s, %s)", ic$check_name, ic$severity, ic$n), collapse = ", ")),
         "Rscript tools/db_check.R (link_host_not_outlet_domain is the known bild.de issue, LINKS-10)")
  }
  section("Database integrity checks", diag_md_table(ic))

  # Flags first
  fl <- if (length(flags)) do.call(rbind, flags) else data.frame(level = character(), topic = character(), message = character(), action = character())
  fl <- fl[order(match(fl$level, c("RED", "AMBER"))), ]
  head_md <- c(sprintf("# Links run %s: diagnosis", run_id), "",
               sprintf("Generated %s. Window %s to %s, status **%s**, %s h.", format(Sys.time(), "%Y-%m-%d %H:%M"), from, to, run$status, run$hours), "",
               sprintf("**%d RED** (act) · **%d AMBER** (look)", sum(fl$level == "RED"), sum(fl$level == "AMBER")), "", "## Flags", "",
               if (nrow(fl)) sprintf("- **%s** · %s: %s%s", fl$level, fl$topic, fl$message,
                                     ifelse(is.na(fl$action), "", paste0("  \n  → ", fl$action))) else "No flags.")
  report <- c(head_md, md)
  cat(sprintf("Links run %s (%s to %s): status %s, %d RED, %d AMBER\n", run_id, from, to, run$status,
              sum(fl$level == "RED"), sum(fl$level == "AMBER")))
  for (i in seq_len(nrow(fl))) {
    cat(sprintf("[%-5s] %-12s %s\n", fl$level[i], fl$topic[i], fl$message[i]))
    if (!is.na(fl$action[i])) cat(sprintf("%22s-> %s\n", "", fl$action[i]))
  }
  path <- arg_value("--out")
  if (!is.null(path)) {
    writeLines(report, path, useBytes = TRUE)
    cat(sprintf("Report: %s\n", path))
  }
  0L
}

status <- tryCatch(main(), error = function(e) { message("Diagnosis failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
