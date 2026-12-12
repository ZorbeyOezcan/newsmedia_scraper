# Follow a job the dashboard started (APP-4): a dialog with the job's state, its run
# (once the job has recorded it) and the last lines of its log, refreshed every two
# seconds while the process runs. Closing the dialog (or the whole dashboard) does
# not stop the job: it runs as its own process (core/launch.R).
#
# Inputs: what app_start_*() returned. Outputs: a modal dialog. Side effects: none
# (reads the job's log file and ops.runs).

#' Set up the watcher inside a module server; returns watch(job, kind, title, dry_run, since, note).
#' `note`: an extra sentence for the dialog (e.g. the links form: the Wayback check is a separate step, WB-4).
#'
#' @param output,session the module's output and session (the dialog's output lives in
#'   the module's namespace)
app_job_watcher <- function(output, session) {
  current <- reactiveVal(NULL)

  output$job_watch <- renderUI({
    j <- current()
    if (is.null(j)) return(NULL)
    running <- app_job_running(j$pid)
    if (running) invalidateLater(2000)
    run <- if (isTRUE(j$dry_run)) NULL else app_run_started_since(j$kind, j$since)
    progress <- if (!is.null(run) && identical(j$kind, "links")) app_run_progress(run$run_id)   # APP-8
    log <- app_job_log(j$log, 30)
    state <- if (running) app_status_badge("info", "Running", "in the background")
             else if (!is.null(run) && run$status == "done") app_status_badge("success", "Finished")
             else if (!is.null(run) && run$status %in% c("failed", "crashed")) app_status_badge("error", "Failed", run$error_message)
             else if (isTRUE(j$dry_run)) app_status_badge("success", "Plan ready", "nothing was requested")
             else app_status_badge("neutral", "Ended")
    tagList(
      div(class = "nm-watch-state", state,
          if (!is.null(run)) tags$span(class = "nm-watch-run", sprintf("Run %s (%s)", run$run_id, run$status))),
      if (!is.null(progress)) app_links_progress_ui(progress),
      if (length(log)) tags$pre(class = "nm-code nm-log", paste(log, collapse = "\n"))
      else tags$p(class = "nm-hint", "Waiting for the first lines of the log…"),
      tags$p(class = "nm-hint", "Log file: ", tags$code(basename(j$log)), " in data/logs/jobs/")
    )
  })

  function(job, kind, title, dry_run = FALSE, since = Sys.time(), note = NULL) {
    if (!isTRUE(job$started)) {
      showModal(modalDialog(
        title = tagList(icon("circle-xmark"), "The job could not be started"),
        tags$p(job$error %||% "Unknown error."), easyClose = TRUE, footer = modalButton("Close")))
      return(invisible(FALSE))
    }
    current(c(job[c("pid", "log", "command")], list(kind = kind, since = since, dry_run = dry_run)))
    showModal(modalDialog(
      title = tagList(icon(if (dry_run) "list-check" else "play"), title),
      tags$p(if (dry_run) "A dry run: it shows the plan and sends no request." else
               "The job runs in the background. You can close this window or the whole dashboard; the job keeps going and its progress shows in the strip at the top."),
      if (!is.null(note)) tags$p(class = "nm-hint", note),
      uiOutput(session$ns("job_watch")),
      size = if (identical(kind, "links") && !dry_run) "xl" else "l", easyClose = TRUE, footer = modalButton("Close")))
    invisible(TRUE)
  }
}
