# Scrape tab, page "Links from Sitemaps": the form that starts a links job.
#
# Inputs: date range (From/To, calendar pickers), domains (checklist), then a check
# list and one start button that is enabled only when everything is valid.
# Reads: app_outlets(), app_link_coverage(), app_link_collection_summary().
# Starts: app_start_links_job() (a placeholder until TODO APP-4).
#
# Already collected: if every selected domain already has links for every chosen
# day, the check says so and, with `block_if_collected = TRUE`, the button stays
# disabled. Whether to block or only warn is Zorbey's decision (open, 2026-12-05);
# it is one argument, set in app/app.R.

scrape_links_ui <- function(id, breadcrumb = NULL) {
  ns <- NS(id)
  outlets <- app_outlets()
  links <- app_link_collection_summary()
  today <- scrape_links_today()

  app_page(
    app_page_header(
      "Scrape Links from Sitemaps",
      "Collects the article links that the selected domains list in their sitemaps for every day in the date range. Only sitemap files are downloaded, no articles.",
      breadcrumb = breadcrumb
    ),

    app_form_section(
      1, "Date Range",
      div(
        class = "nm-date-row",
        scrape_links_date_field(ns("from"), "From", today),
        div(class = "nm-date-sep", `aria-hidden` = "true", icon("arrow-right")),
        scrape_links_date_field(ns("to"), "To", today)
      ),
      div(
        class = "nm-hint",
        "Calendar days in German time, both included.",
        if (!is.na(links$last)) tagList(
          " Links are collected up to ",
          tags$strong(paste0(app_fmt_date(links$last), ".")),
          actionLink(ns("continue"), paste("Start from", app_fmt_date(links$last + 1)))
        )
      )
    ),

    app_form_section(
      2, "Domains",
      aside = textOutput(ns("outlet_count"), inline = TRUE),
      div(
        class = "nm-toolbar",
        actionButton(ns("select_all"), "Select all", icon = icon("check-double"),
                     class = "nm-btn-secondary"),
        actionButton(ns("select_none"), "Deselect all", icon = icon("xmark"),
                     class = "nm-btn-secondary")
      ),
      div(
        class = "nm-outlets",
        checkboxGroupInput(
          ns("outlets"), label = NULL, width = "100%",
          choiceNames = lapply(outlets, scrape_links_outlet_label),
          choiceValues = outlets,
          selected = outlets
        )
      ),
      div(
        class = "nm-legend",
        tags$span(icon("circle-check"), "Links for all chosen days already collected"),
        tags$span(icon("circle-half-stroke"), "Links for some of the chosen days already collected")
      )
    ),

    app_form_section(3, "Check Before Starting", uiOutput(ns("checks"))),

    div(
      class = "nm-start",
      actionButton(ns("start"), "Start Scraping Now", icon = icon("play"),
                   class = "nm-btn-start", disabled = NA),
      div(class = "nm-start-hint", textOutput(ns("start_hint"), inline = TRUE))
    )
  )
}

scrape_links_server <- function(id, block_if_collected = TRUE) {
  moduleServer(id, function(input, output, session) {
    outlets <- app_outlets()

    from <- reactive(scrape_links_as_date(input$from))
    to <- reactive(scrape_links_as_date(input$to))
    selected <- reactive(if (is.null(input$outlets)) character(0) else input$outlets)

    # Keep the two calendars consistent: days before From are greyed out in To,
    # days after To (or after today) in From.
    observeEvent(from(), {
      if (!is.na(from())) updateDateInput(session, "to", min = from())
    })
    observeEvent(to(), {
      if (!is.na(to())) updateDateInput(session, "from", max = min(to(), scrape_links_today()))
    })

    observeEvent(input$continue, {
      updateDateInput(session, "from", value = app_link_collection_summary()$last + 1)
    })
    observeEvent(input$select_all, {
      updateCheckboxGroupInput(session, "outlets", selected = outlets)
    })
    observeEvent(input$select_none, {
      updateCheckboxGroupInput(session, "outlets", selected = character(0))
    })

    output$outlet_count <- renderText({
      sprintf("%d of %d selected", length(selected()), length(outlets))
    })

    # Coverage for every listed domain, so the markers also show on unticked ones.
    coverage <- reactive({
      if (!scrape_links_dates_valid(from(), to(), scrape_links_today())) return(NULL)
      app_link_coverage(from(), to(), outlets)
    })

    observe({
      cov <- coverage()
      marks <- if (is.null(cov)) list() else
        stats::setNames(as.list(scrape_links_coverage_state(cov)), cov$outlet)
      session$sendCustomMessage("nm-coverage-marks", list(
        group = session$ns("outlets"),
        marks = marks,
        titles = list(full = "Links for all chosen days already collected",
                      partial = "Links for some of the chosen days already collected")
      ))
    })

    checks <- reactive({
      scrape_links_checks(
        from = from(), to = to(), selected = selected(), n_outlets = length(outlets),
        coverage = coverage(), today = scrape_links_today(),
        block_if_collected = block_if_collected
      )
    })

    output$checks <- renderUI({
      tags$ul(class = "nm-checks", lapply(checks()$items, function(i) {
        app_check_item(i$state, i$label, i$detail)
      }))
    })

    observe({
      session$sendCustomMessage("nm-set-disabled", list(
        id = session$ns("start"), disabled = !checks()$ok
      ))
    })

    output$start_hint <- renderText(checks()$hint)

    observeEvent(input$start, {
      # The button is disabled when the checks fail, but never trust the browser.
      if (!checks()$ok) return()
      job <- app_start_links_job(from(), to(), selected())
      showModal(scrape_links_preview_modal(job, from(), to(), selected()))
    })
  })
}

# ---- helpers (pure functions; candidates for tests in tests/testthat) ------------

#' Today in German time, so "today" matches the outlets' publication dates.
scrape_links_today <- function() as.Date(format(Sys.time(), tz = "Europe/Berlin"))

#' A date input's value as one Date, NA when empty.
scrape_links_as_date <- function(x) {
  if (length(x) == 0 || is.na(x[1])) as.Date(NA) else as.Date(x[1])
}

scrape_links_dates_valid <- function(from, to, today) {
  !is.na(from) && !is.na(to) && from <= to && to <= today
}

#' Coverage state per domain: "full", "partial" or "none".
scrape_links_coverage_state <- function(coverage) {
  ifelse(coverage$days_collected >= coverage$days_requested, "full",
         ifelse(coverage$days_collected > 0, "partial", "none"))
}

#' Everything the check list shows, and whether the job may start.
#'
#' @return list(items = list of list(state, label, detail), ok = logical,
#'   hint = character shown under the start button).
scrape_links_checks <- function(from, to, selected, n_outlets, coverage, today,
                                block_if_collected = TRUE) {
  item <- function(state, label, detail) list(state = state, label = label, detail = detail)

  # 1 Date range
  dates_ok <- scrape_links_dates_valid(from, to, today)
  date_item <- if (is.na(from) && is.na(to)) {
    item("neutral", "Date range", "Choose a start and an end date.")
  } else if (is.na(from)) {
    item("neutral", "Date range", "Choose a start date.")
  } else if (is.na(to)) {
    item("neutral", "Date range", "Choose an end date.")
  } else if (from > to) {
    item("warning", "Date range", "The start date is after the end date.")
  } else if (to > today) {
    item("warning", "Date range",
         "The end date is in the future. Sitemaps only list articles that are already published.")
  } else {
    n_days <- as.integer(to - from) + 1L
    item("success", "Date range", sprintf("%s %s, %s to %s.", app_fmt_int(n_days),
                                          if (n_days == 1) "day" else "days",
                                          app_fmt_date(from), app_fmt_date(to)))
  }

  # 2 Domains
  n_sel <- length(selected)
  outlets_ok <- n_sel > 0
  outlet_item <- if (outlets_ok) {
    item("success", "Domains", sprintf("%d of %d selected.", n_sel, n_outlets))
  } else {
    item("neutral", "Domains", "Select at least one domain.")
  }

  # 3 Already collected (needs both of the above)
  all_collected <- FALSE
  coverage_item <- if (!dates_ok || !outlets_ok || is.null(coverage)) {
    item("neutral", "Already collected?",
         "Checked against the collected links once dates and domains are set.")
  } else {
    state <- scrape_links_coverage_state(coverage[coverage$outlet %in% selected, , drop = FALSE])
    n_full <- sum(state == "full")
    n_partial <- sum(state == "partial")
    n_none <- sum(state == "none")
    if (n_full == n_sel) {
      all_collected <- TRUE
      item(
        if (block_if_collected) "warning_strong" else "warning",
        "Already collected",
        paste(
          "Every selected domain already has links for every day in this range.",
          if (block_if_collected) "Change the date range or the domains to start a run."
          else "Starting now collects them a second time."
        )
      )
    } else if (n_full + n_partial == 0) {
      item("success", "Not collected yet", "None of these days have links yet for the selected domains.")
    } else {
      domains <- function(n) sprintf("%d %s", n, if (n == 1) "domain" else "domains")
      have <- c(
        if (n_full > 0) paste("every day for", domains(n_full)),
        if (n_partial > 0) paste("some days for", domains(n_partial))
      )
      item("warning", "Partly collected", paste0(
        "Already collected: ", paste(have, collapse = ", "), " (marked in the list).",
        if (n_none > 0) paste0(" ", domains(n_none), if (n_none == 1) " has" else " have",
                               " no links for these days yet.")
      ))
    }
  }

  # 4 What is checked only when the run starts (CORE-4 VPN guard, database).
  runtime_item <- item(
    "neutral", "VPN and database",
    "Checked when the run starts. It stops before the first request if the VPN is off or the database can't be reached."
  )

  blocked <- all_collected && block_if_collected
  ok <- dates_ok && outlets_ok && !blocked
  hint <- if (ok) {
    "Runs in the background. You can close the dashboard while it works."
  } else if (!dates_ok) {
    "Choose a valid date range to continue."
  } else if (!outlets_ok) {
    "Select at least one domain to continue."
  } else {
    "Everything in this range is already collected."
  }

  list(items = list(date_item, outlet_item, coverage_item, runtime_item), ok = ok, hint = hint)
}

# ---- small UI builders ------------------------------------------------------------

scrape_links_date_field <- function(id, label, today) {
  # value = NA gives an empty field; dateInput() warns about NA but supports it.
  input <- suppressWarnings(dateInput(
    id, label, value = NA, max = today, format = "yyyy-mm-dd",
    weekstart = 1, startview = "month", autoclose = TRUE
  ))
  input <- htmltools::tagQuery(input)$find("input")$addAttrs(
    placeholder = "YYYY-MM-DD", autocomplete = "off"
  )$allTags()
  div(class = "nm-date-field", input,
      tags$span(class = "nm-date-icon", `aria-hidden` = "true", icon("calendar")))
}

# Label of one domain in the checklist, with an (initially empty) coverage marker
# that app/www/dashboard.js fills in.
scrape_links_outlet_label <- function(outlet) {
  tags$span(
    class = "nm-outlet",
    tags$span(class = "nm-outlet-name", outlet),
    tags$span(
      class = "nm-cov", `data-outlet` = outlet, `data-state` = "none",
      icon("circle-check", class = "nm-cov-full"),
      icon("circle-half-stroke", class = "nm-cov-partial")
    )
  )
}

scrape_links_preview_modal <- function(job, from, to, outlets) {
  n_days <- as.integer(to - from) + 1L
  modalDialog(
    title = tagList(icon("circle-info"), "Design Preview: Nothing Was Started"),
    tags$p("Once the database and the links job exist, this button records the run and starts it in the background with:"),
    tags$pre(class = "nm-code", job$command),
    tags$p(sprintf("%s days (%s to %s), %d domains.", app_fmt_int(n_days),
                   app_fmt_date(from), app_fmt_date(to), length(outlets))),
    easyClose = TRUE,
    footer = modalButton("Close")
  )
}
