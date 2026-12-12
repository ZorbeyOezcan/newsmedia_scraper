# Analytics tab: how the pipeline is doing.
#
# Five pages, switched with pills:
#   Alerts           what needs attention now (APP-5): dashboard.alerts_current, plus an
#                    on-demand database integrity check
#   What Is Missing  per outlet and window: never attempted, retry, error, parse failure,
#                    the reasons, and a CSV export of every open link (APP-3)
#   Domain Completeness  chosen domains and days in a full-screen chart: links, raw and clean
#                    articles per day, week or month, the averages and the holes (APP-15,
#                    tabs/analytics_completeness.R)
#   Runs             run history and the report of one run per outlet
#   Parsers          the latest parser check per outlet, offline and live, and the
#                    buttons that start the checks (APP-6, ART-9)
# Reads and starts only through app/data_access.R.

analytics_ui <- function(id) {
  ns <- NS(id)
  win <- app_default_window()
  app_page(
    wide = TRUE,
    app_page_header("Analytics", "How the pipeline is doing: alerts, what is still missing, how complete each domain is, past runs and the parsers."),
    app_pills(ns("page"), choices = c("Alerts" = "alerts", "What Is Missing" = "missing",
                                      "Domain Completeness" = "completeness", "Runs" = "runs", "Parsers" = "parsers")),
    bslib::navset_hidden(
      id = ns("pages"),
      bslib::nav_panel_hidden("alerts",
        app_panel("Alerts", aside = textOutput(ns("alert_count"), inline = TRUE),
                  lead = "Checked every time this page is opened, and every 5 minutes.",
                  uiOutput(ns("alerts"))),
        app_panel("Database Integrity",
                  lead = "Checks the stored data for drift the constraints cannot catch (it should find nothing). Takes a few seconds.",
                  actionButton(ns("run_integrity"), "Check now", icon = icon("stethoscope"), class = "nm-btn-secondary"),
                  uiOutput(ns("integrity")))),
      bslib::nav_panel_hidden("missing",
        app_panel("What Is Missing",
                  aside = div(class = "nm-inline-dates",
                              scrape_links_date_field(ns("m_from"), "From", app_today(), value = win$from),
                              scrape_links_date_field(ns("m_to"), "To", app_today(), value = win$to)),
                  lead = "Links of the window that are not done, per outlet. Never attempted and retry links are picked up by the next articles runs; errors are final (404, empty page, paywall without text).",
                  uiOutput(ns("missing")),
                  div(class = "nm-toolbar nm-toolbar--end",
                      downloadButton(ns("export"), "Export open links (CSV)", class = "nm-btn-secondary"))),
        app_panel("Why Links Failed", lead = "The outcome of the latest attempt, per outlet.", uiOutput(ns("reasons")))),
      bslib::nav_panel_hidden("completeness",
        tags$p(class = "nm-page-lead nm-dc-lead",
               "Choose domains and days, then see them in full screen: links, raw articles (everything scraped) and clean articles (the corpus) per day, week or month, each domain's average per day, week and month, and the periods that look like holes."),
        analytics_completeness_ui(ns("completeness"))),
      bslib::nav_panel_hidden("runs",
        app_panel("Run History", lead = "The latest 50 runs. Choose one to see what it did per outlet.",
                  uiOutput(ns("runs")),
                  div(class = "nm-field-row",
                      tags$label(class = "nm-field-label", `for` = ns("run_id"), "Report of run"),
                      div(class = "nm-field", selectInput(ns("run_id"), NULL, choices = character()))),
                  uiOutput(ns("report")))),
      bslib::nav_panel_hidden("parsers",
        app_panel("Parser Checks",
                  lead = "The offline check compares the parsing rules with paperboy and tests them on stored 2025 pages. The live check fetches 3 current pages per outlet through the VPN and tests today's HTML.",
                  div(class = "nm-toolbar",
                      actionButton(ns("check_offline"), "Run offline check", icon = icon("list-check"), class = "nm-btn-secondary"),
                      actionButton(ns("check_live"), "Run live check (VPN)", icon = icon("globe"), class = "nm-btn-secondary")),
                  uiOutput(ns("parsers"))))
    )
  )
}

analytics_server <- function(id, main_tab = reactive("analytics")) {
  moduleServer(id, function(input, output, session) {
    watch <- app_job_watcher(output, session)
    observeEvent(input$page, bslib::nav_select("pages", input$page))
    tick <- reactive({ main_tab(); invalidateLater(300000); Sys.time() })
    analytics_completeness_server("completeness")      # Domain Completeness page (APP-15)

    # ---- alerts
    alerts <- reactive({ tick(); app_alerts() })
    output$alert_count <- renderText({
      a <- alerts()
      if (is.null(a)) "" else if (!nrow(a)) "none" else sprintf("%d open", nrow(a))
    })
    output$alerts <- renderUI({
      a <- alerts()
      if (is.null(a)) return(tags$p(class = "nm-empty", "The database is not reachable."))
      if (!nrow(a)) return(tags$ul(class = "nm-checks", app_check_item("success", "No alerts",
        "No stalled run, no unusual error or parse-failure rate, no empty sitemap, no recent blocks.")))
      tags$ul(class = "nm-checks", lapply(seq_len(nrow(a)), function(i) {
        app_alert_item(a$severity[i], a$message[i], app_fmt_ago(a$detected_at[i]), a$rule[i])
      }))
    })
    integrity <- eventReactive(input$run_integrity, app_integrity())
    output$integrity <- renderUI({
      p <- integrity()
      if (is.null(p)) return(tags$p(class = "nm-empty", "The check could not run (database not reachable)."))
      if (!nrow(p)) return(tags$ul(class = "nm-checks", app_check_item("success", "No problems", "Every check came back empty.")))
      tagList(
        tags$ul(class = "nm-checks", app_check_item("warning_strong", sprintf("%d problems found", nrow(p)),
          "Details below (at most 500 rows). Integrity problems mean the stored data drifted; ask before fixing anything.")),
        app_table(p, c(check_name = "Check", severity = "Severity", table_name = "Table", row_id = "Row", details = "Details"),
                  numeric = "row_id"))
    })

    # ---- what is missing
    m_from <- reactive(scrape_links_as_date(input$m_from))
    m_to <- reactive(scrape_links_as_date(input$m_to))
    m_ok <- reactive(!is.na(m_from()) && !is.na(m_to()) && m_from() <= m_to())
    output$missing <- renderUI({
      tick()
      validate(need(m_ok(), "Choose a valid date range."))
      q <- app_queue(m_from(), m_to())
      if (is.null(q)) return(tags$p(class = "nm-empty", "The database is not reachable."))
      q$open <- q$pending + q$retry + q$error + q$parse_failure
      q <- q[q$open > 0, , drop = FALSE]
      q <- q[app_domain_order(q$domain), , drop = FALSE]                 # alphabetical (Zorbey 2026-12-12)
      app_table(q, c(domain = "Outlet", open = "Not done", pending = "Never attempted", retry = "Retry",
                     parse_failure = "Parse failure", error = "Error", links = "Links in window"),
                numeric = c("open", "pending", "retry", "parse_failure", "error", "links"),
                empty = "Nothing is missing in this window.")
    })
    output$reasons <- renderUI({
      tick()
      validate(need(m_ok(), "Choose a valid date range."))
      r <- app_failure_reasons(m_from(), m_to())
      if (is.null(r)) return(tags$p(class = "nm-empty", "The database is not reachable."))
      r$reason <- gsub("_", " ", r$reason)
      r <- r[app_domain_order(r$domain), , drop = FALSE]                 # by outlet; largest reason first within one
      app_table(r, c(domain = "Outlet", status = "State", reason = "Reason", links = "Links"),
                numeric = "links", empty = "No failed links in this window.")
    })
    output$export <- downloadHandler(
      filename = function() sprintf("open_links_%s_%s.csv", app_fmt_date(m_from()), app_fmt_date(m_to())),
      content = function(file) {
        d <- if (m_ok()) app_missing_links(m_from(), m_to()) else data.frame()
        utils::write.csv(d, file, row.names = FALSE, fileEncoding = "UTF-8", na = "")
      }
    )

    # ---- runs
    runs <- reactive({ tick(); app_runs(50) })
    output$runs <- renderUI({
      r <- runs()
      if (is.null(r)) return(tags$p(class = "nm-empty", "The database is not reachable."))
      overview_runs_table(r)
    })
    observe({
      r <- runs()
      if (is.null(r) || !nrow(r)) return()
      choices <- stats::setNames(as.character(r$run_id), sprintf("%s · %s · %s", r$run_id, r$kind, r$status))
      updateSelectInput(session, "run_id", choices = choices, selected = isolate(input$run_id) %||% choices[[1]])
    })
    output$report <- renderUI({
      req(input$run_id)
      rep <- app_run_report(input$run_id)
      if (is.null(rep)) return(tags$p(class = "nm-empty", "The database is not reachable."))
      rep$baseline <- rep$baseline_success_rate
      tagList(
        app_links_completeness_ui(app_links_completeness(input$run_id)),   # links runs (LINKS-8)
        app_table(rep, c(domain = "Outlet", requests = "Requests", succeeded = "Succeeded", retries = "Retry",
                         errors = "Error", parse_failures = "Parse failure", articles = "Articles", new_links = "New links",
                         blocks = "Blocks", success_rate = "Success", baseline = "Usually"),
                  numeric = c("requests", "succeeded", "retries", "errors", "parse_failures", "articles", "new_links", "blocks"),
                  percent = c("success_rate", "baseline"), empty = "This run sent no request."))
    })

    # ---- parsers
    output$parsers <- renderUI({
      tick(); input$check_offline; input$check_live
      p <- app_parser_checks()
      if (is.null(p)) return(tags$p(class = "nm-empty", "The database is not reachable."))
      if (!nrow(p)) return(tags$p(class = "nm-empty", "No parser check yet. Run the offline check."))
      p$live <- lapply(p$live_verdict, function(v) {
        if (is.na(v)) return("not tested live")
        app_status_badge(switch(v, ok = "success", partial = "warning", broken = "error", not_fetched = "neutral", "neutral"),
                         gsub("_", " ", v))
      })
      p$live_ok <- ifelse(is.na(p$live_fetched), "–", sprintf("%s of %s", p$live_ok_chosen, p$live_fetched))
      # the stored-page result of the parser the outlet really uses (thesis parser or today's paperboy)
      ok_chosen <- ifelse(p$parser_choice == "thesis_2025", p$sample_ok_thesis, p$sample_ok_paperboy)
      p$offline_ok <- ifelse(is.na(p$sample_pages), "–", sprintf("%s of %s", ok_chosen, p$sample_pages))
      p$upstream <- ifelse(is.na(p$upstream), "–", gsub("_", " ", p$upstream))
      p$parser_choice <- ifelse(p$parser_choice == "thesis_2025", "thesis 2025", p$parser_choice)
      p$checked <- app_fmt_time(p$checked_at)
      p <- p[app_domain_order(p$domain), ]                               # alphabetical (Zorbey 2026-12-12)
      app_table(p, c(domain = "Outlet", parser_choice = "Parser", live = "Live verdict", live_ok = "Live: article found",
                     offline_ok = "Stored 2025 pages: article found", upstream = "Upstream", checked = "Checked"))
    })
    observeEvent(input$check_offline, {
      since <- Sys.time() - 2
      watch(app_start_parser_check(live = FALSE), "parser_check", "Parser check (offline)", since = since)
    })
    observeEvent(input$check_live, {
      if (is.null(tryCatch(vpn_home(), error = function(e) NULL))) {
        showModal(modalDialog(title = tagList(icon("circle-exclamation"), "Home network not registered"),
          tags$p("The live check fetches pages from the news sites, so it needs the VPN gate, and the gate needs your home network registered first. With the VPN off, run in a terminal:"),
          tags$pre(class = "nm-code", "Rscript tools/register_home_network.R"),
          easyClose = TRUE, footer = modalButton("Close")))
        return()
      }
      since <- Sys.time() - 2
      watch(app_start_parser_check(live = TRUE), "parser_check", "Parser check (live, 3 pages per outlet)", since = since)
    })
  })
}
