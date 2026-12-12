# Live progress of a run (APP-8): a dialog that opens from a running-job chip in the status
# strip (app/components.R, app/www/dashboard.js) and that the start dialog (app/job_watch.R)
# shows too. Refreshes while the run is running.
#
# Links runs: one row per newspaper with a progress bar of the sitemap files fetched, the
# clean article links found (date window + exclusion rules, Zorbey 2026-12-10), the links
# in the window, and its state; a check mark once the newspaper is fully done (live
# sitemaps, Wayback steps and second crawl) and its completeness check says complete
# (LINKS-8): once the run has ended, the state comes from that check (incomplete, failed,
# not verified), with the reason in the last column. The run writes these numbers itself
# (pipeline/1_links/progress.R, ops.runs.progress). For runs started before that, the
# numbers come from the crawl tables (app_links_progress_db()), without clean links.
# Articles runs (APP-9) show the summary only, for now.
#
# Inputs: a run from app_run_progress(). Outputs: UI. Side effects: database reads.

#' Set up the dialog in the app's server: opens on input$open_run (a run id).
app_run_progress_watcher <- function(input, output, session) {
  current <- reactiveVal(NULL)

  output$run_progress <- renderUI({
    id <- current()
    if (is.null(id)) return(NULL)
    run <- app_run_progress(id)
    if (is.null(run)) return(tags$p(class = "nm-empty", "This run could not be read from the database."))
    live <- !is.null(run$progress$outlets)
    if (identical(run$status, "running")) invalidateLater(if (live || run$kind != "links") 3000 else 15000)
    app_run_progress_body(run)
  })

  observeEvent(input$open_run, {
    id <- suppressWarnings(as.numeric(input$open_run))
    if (length(id) != 1 || is.na(id)) return()
    current(id)
    run <- app_run_progress(id)
    showModal(modalDialog(
      title = tagList(icon("chart-bar"), sprintf("%s run %s", app_fmt_kind(run$kind %||% "Job"), format(id, scientific = FALSE))),
      if (!is.null(run$label) && !is.na(run$label)) tags$p(class = "nm-hint", run$label),
      uiOutput("run_progress"),
      size = "xl", easyClose = TRUE, footer = modalButton("Close")))
  })
  invisible(current)
}

#' The dialog's content for one run (also used by the start dialog).
app_run_progress_body <- function(run) {
  if (is.null(run)) return(NULL)
  p <- run$progress
  tagList(
    app_run_progress_state(run),
    if (!is.null(p$progress_error)) tags$p(class = "nm-hint", "The run could not compute its progress: ", p$progress_error),
    if (identical(run$kind, "links")) app_links_progress_ui(run)
    else tags$p(class = "nm-hint", "Per-outlet progress is shown for links runs; articles runs follow (APP-9).")
  )
}

#' State line: run status (or the links phase while it runs), heartbeat, window.
app_run_progress_state <- function(run) {
  p <- run$progress
  running <- identical(run$status, "running")
  badge <- if (running) app_status_badge("info", if (identical(run$kind, "links")) app_links_phase_label(p$phase) else "Running")
           else app_run_status_badge(run$status)
  div(class = "nm-watch-state",
      badge,
      if (!is.null(run$window_from) && !is.na(run$window_from))
        tags$span(class = "nm-watch-run", sprintf("Window %s to %s", app_fmt_date(run$window_from), app_fmt_date(run$window_to))),
      tags$span(class = "nm-watch-run", if (running) paste("Heartbeat", app_fmt_ago(run$heartbeat_at))
                                       else paste("Ended", app_fmt_time(run$finished_at))),
      if (!running && !is.null(run$error_message) && !is.na(run$error_message))
        tags$span(class = "nm-watch-run", run$error_message))
}

#' What a links run is doing now, from its phase (pipeline/1_links/progress.R).
app_links_phase_label <- function(phase) {
  switch(phase %||% "",
         crawl = "Crawling the live sitemaps",
         wayback_backfill = "Wayback Machine: archived sitemap indexes",
         wayback_recheck = "Wayback Machine: re-checking urlsets outside the window",
         second_crawl = "Second crawl: entries found in the Wayback Machine",
         finished = "Finished",
         "Running")
}

#' The per-newspaper rows of a links run: from its own progress, else from the crawl tables;
#' once the run has ended, the state and a reason come from its completeness check (LINKS-8).
#' @return data.frame(domain, state, sitemaps, sitemaps_done, files, files_done, files_failed,
#'   links_window, links_clean, why) with attribute "source" ("run" or "database"), or NULL
app_links_progress_rows <- function(run) {
  rows <- app_links_progress_rows_raw(run)
  if (is.null(rows) || identical(run$status, "running")) return(rows)
  parent <- run$parameters$retry_of %||% run$parameters$wayback_of             # a retry or Wayback pass: its main run's verdicts
  judged <- if (isTRUE(run$parameters$pass %in% c("retry", "wayback")) && !is.null(parent)) parent else run$run_id
  app_links_apply_verdicts(rows, app_links_completeness(judged))
}

#' Replace the states of a finished run's rows by their completeness verdicts.
#' complete and accepted keep the check mark ("done"); the others show what the check found.
app_links_apply_verdicts <- function(rows, chk) {
  rows$why <- NA_character_
  if (is.null(chk) || !nrow(chk)) return(rows)
  m <- match(rows$domain, chk$domain)
  has <- !is.na(m)
  v <- chk$verdict[m[has]]
  src <- attr(rows, "source")
  rows$state[has] <- ifelse(v %in% c("complete", "accepted"), "done", v)
  rows$why[has] <- ifelse(v == "accepted", paste("Accepted by hand.", chk$explanation[m[has]]), chk$explanation[m[has]])
  attr(rows, "source") <- src
  attr(rows, "checked") <- TRUE
  rows
}

#' The per-newspaper rows as the run or its crawl tables give them (before the verdicts).
app_links_progress_rows_raw <- function(run) {
  o <- run$progress$outlets
  if (is.data.frame(o) && nrow(o)) {
    attr(o, "source") <- "run"
    return(o)
  }
  db <- app_links_progress_db(run$run_id, run$window_from, run$window_to)
  if (is.null(db) || !nrow(db)) return(NULL)
  wayback <- isTRUE(run$parameters$wayback) && identical(run$parameters$pass, "main")
  db$state <- vapply(seq_len(nrow(db)), function(i) {
    app_links_state_from_db(db$statuses[i], db$files_done[i], db$files_failed[i], db$requests[i],
                            running = identical(run$status, "running"), wayback = wayback)
  }, "")
  db$links_clean <- NA_real_
  attr(db, "source") <- "database"
  db
}

#' A newspaper's state from its crawl statuses alone (runs without their own progress).
#'
#' Without the run's phase it cannot tell whether the Wayback steps have passed a newspaper
#' yet, so while such a run is running, a newspaper whose live sitemaps are all done shows
#' "wayback" (they may still reopen it) instead of a check mark.
app_links_state_from_db <- function(statuses, files_done, files_failed, requests, running, wayback) {
  s <- if (is.na(statuses) || !nzchar(statuses)) character() else strsplit(statuses, ",", fixed = TRUE)[[1]]
  if (!length(s) || all(s == "excluded_at_input")) return("skipped")
  if (any(s == "in_progress")) return(if (requests == 0 && files_done == 0) "waiting" else "crawling")
  if (running && wayback) return("wayback")
  if (any(s == "total_error")) return("failed")
  if (any(s == "partially_processed_and_moved_to_retry") || files_failed > 0) return("done_errors")
  "done"
}

#' Status badge of one newspaper in a links run (short: it sits in a table cell; the
#' legend under the table explains the states).
#' @param phase the run's phase: "wayback" means "being checked" only during the Wayback steps
app_links_state_badge <- function(state, phase = NULL) {
  switch(state,
         done = app_status_badge("success", "Done"),
         done_errors = app_status_badge("warning", "Done with errors"),
         incomplete = app_status_badge("warning", "Incomplete"),
         unverified = app_status_badge("neutral", "Not verified"),
         failed = app_status_badge("error", "Failed"),
         crawling = app_status_badge("info", "Crawling"),
         wayback = app_status_badge("info", if (isTRUE(phase %in% c("wayback_backfill", "wayback_recheck"))) "Wayback check"
                                            else "Live sitemaps done"),
         waiting = app_status_badge("neutral", "Waiting"),
         skipped = app_status_badge("neutral", "Skipped"),
         app_status_badge("neutral", state))
}

#' Tiles and the per-newspaper table of a links run.
app_links_progress_ui <- function(run) {
  rows <- app_links_progress_rows(run)
  if (is.null(rows)) {
    return(tags$p(class = "nm-empty", "No sitemap crawled yet. The first numbers appear after the VPN check."))
  }
  from_run <- identical(attr(rows, "source"), "run")
  n_done <- sum(rows$state %in% app_links_final_states())
  tiles <- div(
    class = "nm-tiles",
    app_stat_tile("Newspapers done", sprintf("%s of %s", app_fmt_int(n_done), app_fmt_int(nrow(rows))),
                  sprintf("%s with a check mark", app_fmt_int(sum(rows$state == "done")))),
    app_stat_tile("Sitemap files", sprintf("%s of %s", app_fmt_int(sum(rows$files_done)), app_fmt_int(sum(rows$files))),
                  if (sum(rows$files_failed) > 0) sprintf("%s failed", app_fmt_int(sum(rows$files_failed))) else "fetched so far"),
    app_stat_tile("Clean article links", if (from_run) app_fmt_int(sum(rows$links_clean)) else "–",
                  sprintf("%s in the date window", app_fmt_int(sum(rows$links_window)))),
    app_stat_tile("Requests", app_fmt_int(run$progress$requests %||% sum(rows$requests %||% 0)), "sitemaps and Wayback")
  )
  table <- data.frame(domain = rows$domain, stringsAsFactors = FALSE)
  table$files <- lapply(seq_len(nrow(rows)), function(i) app_progress_bar(rows$files_done[i], rows$files[i], rows$files_failed[i]))
  table$links_clean <- rows$links_clean
  table$links_window <- rows$links_window
  table$state <- lapply(rows$state, app_links_state_badge, phase = run$progress$phase)
  checked <- isTRUE(attr(rows, "checked"))
  cols <- c(domain = "Newspaper", files = "Sitemap files fetched", links_clean = "Clean article links",
            links_window = "In the window", state = "State")
  if (checked) {
    table$why <- ifelse(is.na(rows$why), "", rows$why)
    cols <- c(cols, why = "Why not complete")
    if (all(is.na(rows$links_clean))) cols <- cols[names(cols) != "links_clean"]   # not counted by older runs: room for the reason
  }
  table <- table[app_domain_order(table$domain), , drop = FALSE]                    # alphabetical (Zorbey 2026-12-12)
  tagList(
    tiles,
    if (!from_run) tags$p(class = "nm-hint",
      "This run started before the live counter existed: the numbers come from its crawl tables, clean links are not counted, ",
      "and a newspaper gets its check mark only when the run has finished (the Wayback steps can still reopen it)."),
    if (!identical(run$status, "running") && !checked) tags$p(class = "nm-hint",
      "This run has no completeness check, so none of its newspapers counts as collected. ",
      "Check it with: Rscript tools/links_completeness.R --run ", format(run$run_id, scientific = FALSE)),
    div(class = if (checked) "nm-table-checked-wrap",
        app_table(table, cols, numeric = c("links_clean", "links_window"), wrap = "why")),
    tags$ul(
      class = "nm-legend nm-legend--states",
      tags$li(tags$strong("Clean article links:"), " unique links dated inside the window (or undated) that no exclusion rule hits."),
      tags$li(tags$strong("Sitemap files:"), " the total grows while sitemap indexes are opened; failed files (red) go to the retry pass."),
      if (isTRUE(run$progress$wayback) || isTRUE(run$parameters$wayback))
        tags$li(tags$strong("Live sitemaps done:"), " the Wayback steps after all live sitemaps can still add entries, so the check mark comes after them."),
      tags$li(tags$strong("Done with errors:"), " some sitemap files failed or were blocked; run the retry pass after a VPN change."),
      tags$li(tags$strong("After the run:"), " every newspaper is checked. Done (check mark) means complete: every sitemap file read, ",
              "about as many links a day as usual, and the Wayback lookups made where they are required (a listed outlet, ",
              "low volume, or a window crawled long after it ended; WB-1). Incomplete, Failed and Not verified ",
              "newspapers do not count as collected; the last column says why."),
      tags$li(tags$strong("Skipped:"), " every top-level sitemap was outside the window, or another run was crawling it.")
    )
  )
}

#' Badge of a completeness verdict (LINKS-8).
app_links_verdict_badge <- function(verdict) {
  switch(verdict,
         complete = app_status_badge("success", "Complete"),
         accepted = app_status_badge("success", "Accepted"),
         incomplete = app_status_badge("warning", "Incomplete"),
         failed = app_status_badge("error", "Failed"),
         unverified = app_status_badge("neutral", "Not verified"),
         app_status_badge("neutral", verdict))
}

#' The completeness verdicts of a links run as a table (analytics run report), by outlet (alphabetical).
#' @param chk app_links_completeness() rows
app_links_completeness_ui <- function(chk) {
  if (is.null(chk) || !nrow(chk)) return(NULL)
  n_ok <- sum(chk$collected)
  chk$badge <- lapply(chk$verdict, app_links_verdict_badge)
  chk$wayback <- lapply(seq_len(nrow(chk)), function(i)
    app_links_wayback_badge(chk$reasons[i], chk$warnings[i], chk$wayback_failed[i], chk$wayback_lookups[i]))
  chk$why <- ifelse(is.na(chk$explanation), "", chk$explanation)
  tagList(
    tags$p(class = "nm-hint", sprintf(
      "Completeness: %s of %s newspapers are complete and count as collected for this window. The others are offered again by the links form.",
      app_fmt_int(n_ok), app_fmt_int(nrow(chk)))),
    app_table(chk, c(domain = "Outlet", badge = "Completeness", wayback = "Wayback", links_window = "Links in the window",
                     per_day = "Links a day", expected_per_day = "Usually a day", why = "Why not complete"),
              numeric = c("links_window", "per_day", "expected_per_day"), wrap = "why"))
}

#' The Wayback state of one completeness check (WB-5): due (the rule requires a Wayback run:
#' reason wayback_required, or wayback_failed of checks before WB-7), not checked (lookups open,
#' not required: warning wayback_not_checked), checked (every lookup done), or none to make.
#' @param reasons,warnings the check's codes as text ("{a,b}")
app_links_wayback_badge <- function(reasons, warnings, open, lookups) {
  has <- function(x, code) !is.na(x) && grepl(code, x, fixed = TRUE)
  if (has(reasons, "wayback_required") || has(reasons, "wayback_failed")) {
    return(app_status_badge("warning_strong", "due", sprintf("%s open", app_fmt_int(open %||% 0))))
  }
  if (has(warnings, "wayback_not_checked") || isTRUE(open > 0)) return(app_status_badge("neutral", "not checked"))
  if (isTRUE(lookups > 0)) return(app_status_badge("success", "checked"))
  "–"
}
