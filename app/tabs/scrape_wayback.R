# Scrape tab, page "Backfill from the Wayback Machine": the form that starts a Wayback run (WB-4).
#
# Zorbey, 2026-12-12 (WB-1): a sitemap run reads only the live sitemaps; checking the Wayback
# Machine for what they no longer list is its own run, started per domain only when there is a
# reason. The completeness check of each sitemap run says where one is required (WB-7: a listed
# outlet whose sitemaps cannot reach back, too few links or days without links, or a window crawled
# long after it ended); everywhere else the lookups stay open on purpose.
#
# Inputs: a finished sitemap run (its window and its sitemap files), the domains (checklist,
# preselected where the rule requires a Wayback run), and the recovery option (also the archived
# versions of the files inside the window, LINKS-19, methodological). Per domain the form shows
# the open lookups, an estimate of requests and hours (core/wayback.R), whether the rule requires
# them and the last Wayback pass; then a check list and one start button.
# Reads: app_wayback_runs(), app_wayback_plan(), app_wayback_busy(). Starts:
# app_start_wayback_job() -> jobs/run_links.R --wayback-of <run> --outlets ... [--all-files], a
# Wayback pass of that run (one archive.org job at a time: the button is blocked while another
# runs); the dry-run link starts it with --dry-run. The live progress shows in the job dialog and
# from the status strip (the phases wayback_backfill, wayback_recheck, second_crawl; APP-8).

scrape_wayback_ui <- function(id, breadcrumb = NULL) {
  ns <- NS(id)
  app_page(
    app_page_header(
      "Backfill from the Wayback Machine",
      "Reads archived versions of the sitemap files a finished sitemap run could not see back far enough, then the files they list. Slow (one request every few seconds), so only where it is needed.",
      breadcrumb = breadcrumb
    ),

    app_form_section(
      1, "Which Sitemap Run",
      div(class = "nm-field-row",
          tags$label(class = "nm-field-label", `for` = ns("run"), "Sitemap run"),
          div(class = "nm-field nm-field--wide", selectInput(ns("run"), NULL, choices = character(), width = "100%"))),
      div(class = "nm-hint",
          "The Wayback run does the lookups this run left open, in its window and for its sitemap files. ",
          "Sitemap runs leave all of them open since WB-2; the run's completeness check says where they are required.")
    ),

    app_form_section(
      2, "Domains",
      aside = textOutput(ns("outlet_count"), inline = TRUE),
      div(
        class = "nm-toolbar",
        actionButton(ns("select_due"), "Select where required", icon = icon("clock-rotate-left"), class = "nm-btn-secondary"),
        actionButton(ns("select_all"), "Select all", icon = icon("check-double"), class = "nm-btn-secondary"),
        actionButton(ns("select_none"), "Deselect all", icon = icon("xmark"), class = "nm-btn-secondary")
      ),
      div(class = "nm-outlets", checkboxGroupInput(ns("outlets"), label = NULL, choices = character(), width = "100%")),
      div(
        class = "nm-legend",
        tags$span(icon("clock-rotate-left", class = "nm-wb-due-icon"), "A Wayback run is required (completeness check)"),
        tags$span(icon("circle-check"), "Every lookup done"),
        tags$span("No mark: lookups open, not required")
      )
    ),

    app_form_section(
      3, "What to Look Up",
      div(class = "nm-outlets nm-checklist-single",
          checkboxInput(ns("all_files"), width = "100%",
                        tags$span(class = "nm-outlet-name",
                                  "Recovery: also the archived versions of the files inside the window ",
                                  app_status_badge("warning", "methodological")))),
      div(class = "nm-hint",
          "Without it, the run reads the archived versions of the sitemap indexes and of the files dated outside the window (the thesis steps). ",
          "Recovery also reads those of the files inside the window, for outlets that took articles out of their sitemaps after the window (LINKS-19: tagesspiegel.de, ndr.de). ",
          "Those links count for the window by the dates the archived files give them.")
    ),

    app_form_section(4, "Plan per Domain", uiOutput(ns("plan_summary")), uiOutput(ns("plan_table"))),

    app_form_section(5, "Check Before Starting", uiOutput(ns("checks"))),

    div(
      class = "nm-start",
      actionButton(ns("start"), "Start the Wayback Run", icon = icon("play"), class = "nm-btn-start", disabled = NA),
      div(class = "nm-start-hint", textOutput(ns("start_hint"), inline = TRUE)),
      div(class = "nm-start-secondary",
          actionLink(ns("dry_run"), tagList(icon("list-check"), "Preview the plan first (dry run, no requests)")))
    )
  )
}

scrape_wayback_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    watch <- app_job_watcher(output, session)
    settings <- config_read_settings()
    vpn_ready <- !is.null(tryCatch(vpn_home(), error = function(e) NULL))

    runs <- reactiveVal(app_wayback_runs())
    observe({
      r <- runs()
      if (is.null(r) || !nrow(r)) return()
      cur <- isolate(input$run)                          # "" while the list is empty: keep only a run that exists
      updateSelectInput(session, "run", choices = scrape_wayback_run_choices(r),
                        selected = if (length(cur) && cur %in% as.character(r$run_id)) cur else as.character(r$run_id[1]))
    })

    run_id <- reactive({ v <- suppressWarnings(as.numeric(input$run)); if (length(v) != 1 || is.na(v)) NA_real_ else v })
    plan_inputs <- debounce(reactive(list(run = run_id(), all_files = isTRUE(input$all_files))), 400)
    plan <- reactive({
      p <- plan_inputs()
      if (is.na(p$run)) return(NULL)
      app_wayback_plan(p$run, p$all_files)
    })
    busy <- reactive({ invalidateLater(30000); app_wayback_busy() })
    selected <- reactive(if (is.null(input$outlets)) character(0) else input$outlets)

    # A new run: its domains, preselected where the rule requires a Wayback run
    last_run <- reactiveVal(NA_real_)
    observe({
      p <- plan()
      if (is.null(p)) return()
      if (identical(isolate(last_run()), isolate(run_id()))) return()           # recovery switched: keep the choice
      last_run(isolate(run_id()))
      p <- p[app_domain_order(p$domain), , drop = FALSE]
      states <- scrape_wayback_states(p)                 # built into the labels: a message would arrive before them
      updateCheckboxGroupInput(session, "outlets", choiceNames = Map(scrape_wayback_outlet_label, p$domain, states),
                               choiceValues = p$domain, selected = p$domain[p$due & p$open > 0])
    })
    observe({                                                                    # the marks after a change of the plan
      p <- plan()
      if (is.null(p)) return()
      marks <- stats::setNames(as.list(scrape_wayback_states(p)), p$domain)
      session$sendCustomMessage("nm-coverage-marks", list(
        group = session$ns("outlets"), selector = ".nm-wbmark", marks = marks,
        titles = list(due = "A Wayback run is required (completeness check)", done = "Every Wayback lookup done")))
    })
    observeEvent(input$select_due, {
      p <- plan(); if (is.null(p)) return()
      updateCheckboxGroupInput(session, "outlets", selected = p$domain[p$due & p$open > 0])
    })
    observeEvent(input$select_all, { p <- plan(); if (!is.null(p)) updateCheckboxGroupInput(session, "outlets", selected = p$domain) })
    observeEvent(input$select_none, updateCheckboxGroupInput(session, "outlets", selected = character(0)))

    chosen <- reactive({
      p <- plan()
      if (is.null(p)) return(NULL)
      p <- p[p$domain %in% selected(), , drop = FALSE]
      cbind(p, wayback_estimate(p$open, settings))
    })
    output$outlet_count <- renderText({
      p <- plan()
      sprintf("%d of %d selected", length(selected()), if (is.null(p)) 0L else nrow(p))
    })

    output$plan_summary <- renderUI({
      p <- chosen()
      if (is.null(p)) return(tags$p(class = "nm-empty", scrape_wayback_unreadable()))
      div(class = "nm-hint nm-alloc-summary", scrape_wayback_summary(p, settings))
    })
    output$plan_table <- renderUI({
      p <- plan()
      if (is.null(p) || !nrow(p)) return(NULL)
      p <- cbind(p, wayback_estimate(p$open, settings))
      p <- p[app_domain_order(p$domain), , drop = FALSE]
      p$required <- lapply(seq_len(nrow(p)), function(i) scrape_wayback_required_badge(p$due[i], p$open[i], p$lookups[i], p$required_by[i]))
      p$last <- ifelse(is.na(p$last_pass), "–", app_fmt_time(p$last_pass))
      p$hours_txt <- ifelse(p$open > 0, sprintf("%.1f h", p$hours), "–")
      cols <- c(domain = "Domain", open = "Open lookups", open_backfill = "Indexes", open_recheck = "Out of range",
                open_recovery = "Inside (recovery)", requests = "Requests (est.)", hours_txt = "Time (est.)",
                required = "Required?", last = "Last Wayback run")
      if (!isTRUE(input$all_files)) cols <- cols[names(cols) != "open_recovery"]
      div(class = "nm-alloc", app_table(p, cols, numeric = c("open", "open_backfill", "open_recheck", "open_recovery", "requests")))
    })

    checks <- reactive(scrape_wayback_checks(run_id(), chosen(), busy(), vpn_ready, settings))
    output$checks <- renderUI(tags$ul(class = "nm-checks", lapply(checks()$items, function(i) app_check_item(i$state, i$label, i$detail))))
    observe(session$sendCustomMessage("nm-set-disabled", list(id = session$ns("start"), disabled = !checks()$ok)))
    output$start_hint <- renderText(checks()$hint)

    start <- function(dry_run) {
      p <- chosen()
      doms <- p$domain[p$open > 0]                     # only domains with open lookups (the others have nothing to do)
      since <- Sys.time() - 2
      job <- app_start_wayback_job(run_id(), doms, all_files = isTRUE(input$all_files), dry_run = dry_run)
      watch(job, "links", dry_run = dry_run, since = since,
            title = sprintf("%s: Wayback %s, %s lookups for %d domain%s of run %s", if (dry_run) "Dry run" else "Started",
                            if (isTRUE(input$all_files)) "recovery" else "run", app_fmt_int(sum(p$open)), length(doms),
                            if (length(doms) == 1) "" else "s", app_fmt_id(run_id())))
    }
    observeEvent(input$start, { if (checks()$ok) start(dry_run = FALSE) })
    observeEvent(input$dry_run, {
      p <- chosen()
      if (is.null(p) || !sum(p$open > 0)) {
        showNotification("Choose a sitemap run and at least one domain with open lookups first.", type = "warning")
        return()
      }
      start(dry_run = TRUE)
    })
  })
}

# ---- helpers (pure functions; tested in tests/testthat/test-app.R) ---------------

#' Choices of the run selector: "Run 166 · 2025-03-01 to 2025-12-31 · 48 outlets" -> run id
scrape_wayback_run_choices <- function(runs) {
  stats::setNames(as.character(runs$run_id),
                  sprintf("Run %s · %s to %s · %s outlet%s%s", runs$run_id, app_fmt_date(runs$window_from), app_fmt_date(runs$window_to),
                          runs$outlets, ifelse(runs$outlets == 1, "", "s"), ifelse(runs$with_wayback, " · with Wayback steps", "")))
}

#' Label of one domain in the checklist, with its Wayback mark.
scrape_wayback_outlet_label <- function(outlet, state = "none") {
  tags$span(class = "nm-outlet", tags$span(class = "nm-outlet-name", outlet), scrape_wayback_mark(outlet, state))
}

#' The mark of each domain of a plan: due (the rule requires a Wayback run), done (every lookup
#' done), none (lookups open, not required, or nothing to look up)
scrape_wayback_states <- function(p) {
  ifelse(p$due & p$open > 0, "due", ifelse(p$lookups > 0 & p$open == 0, "done", "none"))
}

#' The Wayback mark of a domain (WB-5), filled in by app/www/dashboard.js (nm-coverage-marks with
#' selector .nm-wbmark): "due" (the completeness check requires a Wayback run), "open" (lookups
#' open, not required), "done" (every lookup done), "none". Used by this form and the links form.
scrape_wayback_mark <- function(outlet, state = "none") {
  tags$span(class = "nm-wbmark", `data-outlet` = outlet, `data-state` = state,
            icon("clock-rotate-left", class = "nm-wbmark-due"), icon("clock-rotate-left", class = "nm-wbmark-open"),
            icon("circle-check", class = "nm-wbmark-done"))
}

#' Why the rule requires a Wayback run, in words (details.wayback_required_by of the check, WB-7)
#' @param required_by JSON text like '["listed", "late_crawl"]', or NA (checks before WB-7)
scrape_wayback_why <- function(required_by) {
  if (is.null(required_by) || is.na(required_by) || !nzchar(required_by)) return(NULL)
  why <- tryCatch(as.character(jsonlite::fromJSON(required_by)), error = function(e) character())
  words <- c(listed = "sitemap does not reach back", volume = "low volume", late_crawl = "crawled late")
  out <- unname(ifelse(why %in% names(words), words[why], why))
  if (length(out)) paste(out, collapse = ", ") else NULL
}

#' The "Required?" cell: required (and why) / every lookup done / open but not required / nothing to look up
scrape_wayback_required_badge <- function(due, open, lookups, required_by = NA) {
  if (isTRUE(due) && open > 0) return(app_status_badge("warning_strong", "required", scrape_wayback_why(required_by)))
  if (lookups > 0 && open == 0) return(app_status_badge("success", "done"))
  if (open > 0) return(app_status_badge("neutral", "not required"))
  "–"
}

#' One sentence on the chosen domains: lookups, requests, time at the pacing
#' @param p the chosen rows of app_wayback_plan() with wayback_estimate() columns
scrape_wayback_summary <- function(p, settings) {
  with_open <- sum(p$open > 0)
  if (!nrow(p)) return("No domain selected.")
  if (!with_open) return("The selected domains have no open Wayback lookups.")
  sprintf("%s open lookups for %d domain%s: about %s requests, %.1f h at one Wayback request every %s s (archive.org's limit).",
          app_fmt_int(sum(p$open)), with_open, if (with_open == 1) "" else "s", app_fmt_int(sum(p$requests)), sum(p$hours),
          settings$links$wayback$min_interval_seconds %||% 3)
}

#' The text when the plan cannot be read: the database is not reachable, or the views of WB-7
#' (links.wayback_lookups with its kind column) are not applied yet.
scrape_wayback_unreadable <- function() {
  paste("The Wayback lookups could not be read: is the database reachable? If the views are not applied yet (WB-7),",
        "apply them: Rscript tools/db_migrate.R --db main")
}

#' Everything the Wayback check list shows, and whether the job may start
#' @param chosen the chosen rows of the plan with estimates (NULL: not readable)
#' @param busy wayback_busy() rows (NULL: unknown)
#' @return list(items, ok, hint)
scrape_wayback_checks <- function(run_id, chosen, busy, vpn_ready = TRUE, settings = list()) {
  item <- function(state, label, detail) list(state = state, label = label, detail = detail)
  run_ok <- !is.na(run_id)
  run_item <- if (run_ok) item("success", "Sitemap run", sprintf("Run %s.", app_fmt_id(run_id)))
              else item("neutral", "Sitemap run", "Choose a finished sitemap run.")
  read_ok <- !is.null(chosen)
  n_dom <- if (read_ok) nrow(chosen) else 0L
  open <- if (read_ok) sum(chosen$open) else 0
  work_ok <- read_ok && open > 0
  work_item <- if (!run_ok) NULL
    else if (!read_ok) item("warning", "Open lookups", scrape_wayback_unreadable())
    else if (!n_dom) item("neutral", "Domains", "Select at least one domain.")
    else if (open == 0) item("warning_strong", "Nothing to look up", "Every Wayback lookup of the selected domains is done.")
    else item("success", "Open lookups", sprintf("%s for %d domain%s.", app_fmt_int(open), sum(chosen$open > 0),
                                                 if (sum(chosen$open > 0) == 1) "" else "s"))
  not_due <- if (work_ok) chosen$domain[chosen$open > 0 & !chosen$due] else character()
  due_item <- if (length(not_due)) item("info", "Not required", sprintf(
    "The completeness check does not require a Wayback run for %s. Fine to run anyway; it changes nothing that counts unless links are found.",
    paste(not_due, collapse = ", "))) else NULL
  long_item <- if (work_ok && sum(chosen$hours) > 8) item("info", "Long run", sprintf(
    "About %.1f h: more than a night. You can split it by domains; a later run only does what is still open.", sum(chosen$hours))) else NULL
  busy_ok <- is.null(busy) || !nrow(busy)
  busy_item <- if (busy_ok) item("success", "archive.org", "No other run reads from the Wayback Machine.")
    else item("warning_strong", "archive.org is busy", sprintf(
      "Run %s (%s) reads from the Wayback Machine now. One archive.org job at a time: two double the request rate and archive.org answers 429.",
      busy$run_id[1], busy$label[1]))
  runtime_item <- scrape_runtime_check(vpn_ready)
  ok <- run_ok && work_ok && busy_ok && vpn_ready
  hint <- if (ok) "Runs in the background. You can close the dashboard while it works."
    else if (!run_ok) "Choose a sitemap run to continue."
    else if (!work_ok) "Select domains with open lookups to continue."
    else if (!busy_ok) "Wait until the other archive.org run has ended."
    else "Register the home network first (see the check above). A dry run works without it."
  list(items = Filter(Negate(is.null), list(run_item, work_item, due_item, long_item, busy_item, runtime_item)), ok = ok, hint = hint)
}
