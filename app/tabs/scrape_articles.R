# Scrape tab, page "Articles from Links": the form that starts an articles job (APP-4, ART-11).
#
# Inputs: the date window of the links (From/To), the domains (checklist), which open
# links (never attempted / retry / parse failures) and which of a domain first (random,
# oldest, newest), how many links and how they are spread over the domains
# (proportional, equal, or a number per domain, with a per-domain preview), the run
# settings (aggressiveness 1–5, pause after each request), then a check list and one
# start button that is enabled only when there is something to scrape.
# Reads: app_outlets("articles"), app_articles_plan(), app_articles_defaults().
# Starts: app_start_articles_job() -> jobs/run_articles.R in the background; the
# dry-run link starts it with --dry-run (the plan per domain, no request).
# Which links a run may take is the database's rule (links.eligible_links: pending and
# retry links of the window, not excluded, not claimed, not waiting in the retry
# back-off). How many each domain gets is quota_allocate() (core/quotas.R), the same
# function the job uses, so the preview shows what the run takes (the proportional
# spread can differ by one link per domain: its rounding gap is drawn at random).

# Pause choices (seconds after every request; "none" = the thesis setting).
scrape_articles_pauses <- c("None" = "none", "1–3 s" = "1,3", "3–8 s" = "3,8", "5–15 s" = "5,15")
scrape_articles_spreads <- c("Proportional" = "proportional", "Equal per domain" = "equal", "Custom per domain" = "custom")
scrape_articles_orders <- c("Random" = "random", "Oldest first" = "oldest", "Newest first" = "newest")
scrape_articles_statuses <- c(pending = "Never attempted",
                              retry = "Retry: failed before (blocked, server error, no answer)",
                              parse_failure = "Parse failures: fetched, but the parser found no date or text")

scrape_articles_ui <- function(id, breadcrumb = NULL) {
  ns <- NS(id)
  outlets <- app_outlets("articles")
  defaults <- app_articles_defaults()
  links <- app_link_collection_summary()
  today <- app_today()
  check_list <- function(id, choices, selected) {
    checkboxGroupInput(id, label = NULL, width = "100%",
                       choiceNames = lapply(unname(choices), function(x) tags$span(class = "nm-outlet-name", x)),
                       choiceValues = names(choices), selected = selected)
  }

  app_page(
    app_page_header(
      "Scrape Articles from Links",
      "Downloads and parses collected links that are not scraped yet: text, headline, author, date and paywall flag. Choose the days, the domains, which open links, how many, and how they are spread over the domains.",
      breadcrumb = breadcrumb
    ),

    app_form_section(
      1, "Links of Which Days",
      div(
        class = "nm-date-row",
        scrape_links_date_field(ns("from"), "From", today),
        div(class = "nm-date-sep", `aria-hidden` = "true", icon("arrow-right")),
        scrape_links_date_field(ns("to"), "To", today)
      ),
      div(
        class = "nm-hint",
        "By the date the sitemaps gave each link. Links without any date belong to every window, as in the thesis.",
        if (!is.na(links$last)) tagList(
          " ", actionLink(ns("use_collected"),
                          paste("Use the collected window,", app_fmt_date(links$first), "to", app_fmt_date(links$last)))
        )
      )
    ),

    app_form_section(
      2, "Domains",
      aside = textOutput(ns("outlet_count"), inline = TRUE),
      div(
        class = "nm-toolbar",
        actionButton(ns("select_all"), "Select all", icon = icon("check-double"), class = "nm-btn-secondary"),
        actionButton(ns("select_none"), "Deselect all", icon = icon("xmark"), class = "nm-btn-secondary")
      ),
      div(
        class = "nm-outlets",
        checkboxGroupInput(ns("outlets"), label = NULL, width = "100%",
                           choiceNames = lapply(outlets, function(o) tags$span(class = "nm-outlet", tags$span(class = "nm-outlet-name", o))),
                           choiceValues = outlets, selected = outlets)
      )
    ),

    app_form_section(
      3, "Which Open Links",
      div(class = "nm-field-row nm-outlets nm-checklist-single",
          tags$span(class = "nm-field-label", "Take links that are"),
          check_list(ns("statuses"), scrape_articles_statuses, defaults$statuses),
          div(class = "nm-hint", "A retry link that failed 5 times waits 7 days after its latest attempt before it comes back (back-off).")),
      div(class = "nm-field-row",
          tags$span(class = "nm-field-label", "Which links of a domain first"),
          app_pills(ns("order"), choices = scrape_articles_orders, selected = defaults$order),
          div(class = "nm-hint", textOutput(ns("order_text"), inline = TRUE)))
    ),

    app_form_section(
      4, "How Many, and How Spread",
      div(class = "nm-field-row",
          tags$span(class = "nm-field-label", "Spread over the domains"),
          app_pills(ns("spread"), choices = scrape_articles_spreads, selected = defaults$spread),
          div(class = "nm-hint", textOutput(ns("spread_text"), inline = TRUE))),
      conditionalPanel(
        "input.spread != 'custom'", ns = ns,
        div(class = "nm-field-row",
            tags$label(class = "nm-field-label", `for` = ns("size"), "Links in this run"),
            div(class = "nm-field", numericInput(ns("size"), NULL, value = defaults$size, min = 1, max = 1000000, step = 100)),
            div(class = "nm-hint", "The thesis used 200 per run; overnight runs can take 1,000 or more."))
      ),
      conditionalPanel(
        "input.spread == 'custom'", ns = ns,
        div(class = "nm-field-row",
            tags$label(class = "nm-field-label", `for` = ns("every"), "Same number for every domain"),
            div(class = "nm-toolbar nm-toolbar--inline",
                div(class = "nm-field nm-alloc-every", numericInput(ns("every"), NULL, value = 100, min = 0, step = 10)),
                actionButton(ns("apply_every"), "Apply to all", icon = icon("arrow-down"), class = "nm-btn-secondary")),
            div(class = "nm-hint", "Or type a number per domain in the table. A domain never gives more than its open links."))
      ),
      uiOutput(ns("alloc_summary")),
      uiOutput(ns("alloc_table"))
    ),

    app_form_section(
      5, "Run Settings",
      div(class = "nm-field-row",
          tags$span(class = "nm-field-label", "Aggressiveness"),
          app_pills(ns("level"), choices = stats::setNames(as.character(1:5), as.character(1:5)),
                    selected = as.character(defaults$aggressiveness)),
          div(class = "nm-hint", textOutput(ns("level_text"), inline = TRUE))),
      div(class = "nm-field-row",
          tags$span(class = "nm-field-label", "Pause after each request"),
          app_pills(ns("pause"), choices = scrape_articles_pauses, selected = "none"),
          div(class = "nm-hint", "Domains are interleaved, so one domain rarely gets two requests in a row. A pause makes the run slower and gentler."))
    ),

    app_form_section(6, "Check Before Starting", uiOutput(ns("checks"))),

    div(
      class = "nm-start",
      actionButton(ns("start"), "Start Scraping Now", icon = icon("play"), class = "nm-btn-start", disabled = NA),
      div(class = "nm-start-hint", textOutput(ns("start_hint"), inline = TRUE)),
      div(class = "nm-start-secondary",
          actionLink(ns("dry_run"), tagList(icon("list-check"), "Preview the chunk first (dry run, no requests)")))
    )
  )
}

scrape_articles_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    outlets <- app_outlets("articles")
    defaults <- app_articles_defaults()
    watch <- app_job_watcher(output, session)
    vpn_ready <- !is.null(tryCatch(vpn_home(), error = function(e) NULL))

    from <- reactive(scrape_links_as_date(input$from))
    to <- reactive(scrape_links_as_date(input$to))
    selected <- reactive(if (is.null(input$outlets)) character(0) else input$outlets)
    statuses <- reactive(if (is.null(input$statuses)) character(0) else input$statuses)
    spread <- reactive(input$spread %||% defaults$spread)
    dates_ok <- reactive(!is.na(from()) && !is.na(to()) && from() <= to())

    observeEvent(input$use_collected, {
      s <- app_link_collection_summary()
      updateDateInput(session, "from", value = s$first)
      updateDateInput(session, "to", value = s$last)
    })
    observeEvent(input$select_all, updateCheckboxGroupInput(session, "outlets", selected = outlets))
    observeEvent(input$select_none, updateCheckboxGroupInput(session, "outlets", selected = character(0)))
    output$outlet_count <- renderText(sprintf("%d of %d selected", length(selected()), length(outlets)))

    output$order_text <- renderText(switch(input$order %||% "random",
      random = "A random sample of each domain's open links, as in the thesis.",
      oldest = "Each domain's oldest open links first, by the date the sitemaps gave them; links without a date last.",
      newest = "Each domain's newest open links first, by the date the sitemaps gave them; links without a date last."))
    output$spread_text <- renderText(switch(spread(),
      proportional = "Each domain's share follows its number of open links (the thesis rule): big domains get more.",
      equal = "Every domain gets the same number. A domain with fewer open links gives all of them; the rest is shared among the others.",
      custom = "You set the number per domain in the table below; the run takes their sum."))

    # What happens (Q-20 fixed 2026-12-11): a domain is out once it reaches the level's kill limit or has
    # used up its sessions, and the run ends early once every domain is out.
    output$level_text <- renderText({
      lv <- defaults$levels[[input$level %||% "4"]]
      stop_after <- min(c(lv$kill_limit, defaults$sessions))
      domain <- sprintf("a domain is out for this run after %d killed sessions", stop_after)
      sprintf("Level %s: a session is replaced after %d identical errors in a row; %s. The run ends early once every domain is out. The thesis used level 4.",
              input$level, lv$error_limit, domain)
    })

    # Open links per selected domain, by kind (debounced: the query takes up to a second).
    plan_inputs <- debounce(reactive(list(from = from(), to = to(), outlets = selected())), 600)
    plan <- reactive({
      p <- plan_inputs()
      if (is.na(p$from) || is.na(p$to) || p$from > p$to || !length(p$outlets)) return(NULL)
      app_articles_plan(p$from, p$to, p$outlets)
    })
    open_counts <- reactive({
      p <- plan()
      if (is.null(p)) return(NULL)
      scrape_articles_open(p, statuses())
    })

    size <- reactive({
      v <- suppressWarnings(as.integer(input$size))
      if (length(v) == 0 || is.na(v) || v < 1) NA_integer_ else v
    })

    # Custom numbers per domain. Each fresh start of the table (switching to Custom,
    # "Apply to all") gets new input ids (generation), so the inputs take the new start
    # values; a new date or domain choice keeps what was typed.
    custom_gen <- reactiveVal(0L)
    custom_start <- reactiveVal(NULL)
    last_spread <- reactiveVal(if (defaults$spread == "custom") "equal" else defaults$spread)
    custom_id <- function(domain) paste0("n", custom_gen(), "_", gsub("[^A-Za-z0-9]", "_", domain))
    observeEvent(input$spread, {
      if (input$spread != "custom") { last_spread(input$spread); return() }
      o <- open_counts(); sz <- size()
      if (!is.null(o) && length(o) && !is.na(sz)) custom_start(quota_allocate(o, sz, last_spread(), random = FALSE))
      custom_gen(custom_gen() + 1L)
    })
    observe({                                        # Custom chosen before the counts arrived: start from the last spread
      if (spread() != "custom" || !is.null(custom_start())) return()
      o <- open_counts(); sz <- size()
      if (is.null(o) || !length(o) || is.na(sz)) return()
      custom_start(quota_allocate(o, sz, last_spread(), random = FALSE))
      custom_gen(isolate(custom_gen()) + 1L)
    })
    observeEvent(input$apply_every, {
      o <- open_counts()
      v <- suppressWarnings(as.numeric(input$every))
      if (is.null(o) || !length(o) || is.na(v) || v < 0) return()
      custom_start(stats::setNames(pmin(floor(v), o), names(o)))
      custom_gen(custom_gen() + 1L)
    })
    custom_value <- function(domain) {
      v <- suppressWarnings(as.numeric(input[[custom_id(domain)]]))
      if (length(v) == 1 && !is.na(v)) return(v)
      start <- custom_start()
      if (!is.null(start) && domain %in% names(start)) start[[domain]] else 0
    }

    # What each domain gives this run (named integers), or NULL when it cannot be computed yet.
    alloc <- reactive({
      o <- open_counts()
      if (is.null(o) || !length(o)) return(NULL)
      if (spread() == "custom") {
        vals <- vapply(names(o), custom_value, numeric(1))
        return(quota_allocate(o, spread = "custom", custom = pmax(vals, 0)))
      }
      if (is.na(size())) return(NULL)
      quota_allocate(o, size(), spread(), random = FALSE)
    })
    run_size <- reactive(if (spread() == "custom") { a <- alloc(); if (is.null(a)) NA_integer_ else as.integer(sum(a)) } else size())

    output$alloc_summary <- renderUI({
      a <- alloc(); o <- open_counts()
      if (is.null(a) || is.null(o)) return(NULL)
      div(class = "nm-hint nm-alloc-summary", scrape_articles_alloc_text(a, o, spread()))
    })
    output$alloc_table <- renderUI({
      p <- plan()
      if (is.null(p) || !nrow(p)) return(NULL)
      p$open <- scrape_articles_open(p, statuses())
      p <- p[app_domain_order(p$domain), ]                               # alphabetical (Zorbey 2026-12-12)
      if (spread() == "custom") {
        custom_gen()                                   # re-render on a fresh start
        p$this_run <- lapply(p$domain, function(d) {
          div(class = "nm-field nm-alloc-input",
              numericInput(session$ns(custom_id(d)), NULL, value = isolate(custom_value(d)), min = 0,
                           max = p$open[p$domain == d], step = 10))
        })
      } else {
        a <- alloc()
        p$this_run <- if (is.null(a)) NA else unname(a[p$domain])
      }
      cols <- c(domain = "Domain", pending = "Never attempted", retry = "Retry", parse_failure = "Parse failures",
                open = "Open", this_run = "This run")
      div(class = "nm-alloc",
          app_table(p, cols, numeric = c("pending", "retry", "parse_failure", "open", "this_run")))
    })

    checks <- reactive(scrape_articles_checks(from(), to(), selected(), length(outlets), run_size(), plan(), vpn_ready,
                                              statuses = statuses(), spread = spread(), alloc = alloc()))

    output$checks <- renderUI({
      tags$ul(class = "nm-checks", lapply(checks()$items, function(i) app_check_item(i$state, i$label, i$detail)))
    })

    observe({
      session$sendCustomMessage("nm-set-disabled", list(id = session$ns("start"), disabled = !checks()$ok))
    })
    output$start_hint <- renderText(checks()$hint)

    sleep_value <- reactive(if (identical(input$pause, "none")) NULL else as.numeric(strsplit(input$pause, ",")[[1]]))
    start <- function(dry_run) {
      since <- Sys.time() - 2
      a <- alloc()
      custom <- spread() == "custom"
      doms <- if (custom) names(a)[a > 0] else selected()
      job <- app_start_articles_job(from(), to(), doms, size = if (custom) NULL else size(), aggressiveness = input$level,
                                    sleep = sleep_value(), statuses = statuses(), spread = spread(),
                                    per_outlet = if (custom) quota_format(a) else NULL, order = input$order,
                                    dry_run = dry_run)
      watch(job, "articles", dry_run = dry_run, since = since,
            title = sprintf("%s: %s links from %d domains, %s", if (dry_run) "Dry run" else "Started",
                            app_fmt_int(run_size()), length(doms),
                            tolower(names(scrape_articles_spreads)[scrape_articles_spreads == spread()])))
    }
    observeEvent(input$start, { if (checks()$ok) start(dry_run = FALSE) })
    observeEvent(input$dry_run, {
      if (!dates_ok() || !length(selected()) || !length(statuses()) || is.na(run_size()) || run_size() < 1) {
        showNotification("Choose a valid date range, at least one domain, which links, and how many first.", type = "warning")
        return()
      }
      start(dry_run = TRUE)
    })
  })
}

#' Open links per domain counting only the chosen kinds (named numbers, plan order)
#' @param plan data.frame(domain, pending, retry, parse_failure, ...) from app_articles_plan()
scrape_articles_open <- function(plan, statuses) {
  kinds <- intersect(statuses, c("pending", "retry", "parse_failure"))
  n <- if (length(kinds)) rowSums(as.matrix(plan[, kinds, drop = FALSE])) else rep(0, nrow(plan))
  stats::setNames(as.numeric(n), plan$domain)
}

#' One sentence on what the run takes, and how it is spread
#' @param alloc named numbers: links per domain; open: open links per domain (same names)
scrape_articles_alloc_text <- function(alloc, open, spread) {
  taking <- sum(alloc > 0)
  base <- sprintf("This run takes %s of %s open links, from %d of %d domains.", app_fmt_int(sum(alloc)),
                  app_fmt_int(sum(open)), taking, length(open))
  detail <- if (!taking) "" else if (spread == "equal") {
    full <- sum(alloc > 0 & alloc == open & alloc < max(alloc))
    sprintf(" Up to %s each%s.", app_fmt_int(max(alloc)),
            if (full) sprintf("; %d domain%s with fewer open links give%s all of them", full, if (full == 1) "" else "s",
                              if (full == 1) "s" else "") else "")
  } else {
    sprintf(" Between %s and %s per domain%s.", app_fmt_int(min(alloc[alloc > 0])), app_fmt_int(max(alloc)),
            if (spread == "proportional") " (the run may differ by one link per domain: rounding)" else "")
  }
  paste0(base, detail)
}

#' Requests at the end of a run that all go to one domain: with round-robin
#' interleaving, once every other domain is used up only the biggest is left.
#' @return list(domain, n) or NULL when the tail is short
scrape_articles_tail <- function(alloc, min_requests = 50, min_share = 0.2) {
  a <- sort(alloc[alloc > 0], decreasing = TRUE)
  if (length(a) < 1 || sum(a) == 0) return(NULL)
  n <- if (length(a) == 1) a[[1]] else a[[1]] - a[[2]]
  if (length(a) == 1 || n < min_requests || n < min_share * sum(a)) return(NULL)
  list(domain = names(a)[1], n = n)
}

#' Everything the articles check list shows, and whether the job may start.
#' @param size links in this run (custom spread: the sum of the numbers per domain)
#' @param plan data.frame from app_articles_plan() or NULL
#' @param statuses which open links (pending, retry, parse_failure)
#' @param alloc named numbers per domain from quota_allocate(), or NULL
#' @return list(items, ok, hint)
scrape_articles_checks <- function(from, to, selected, n_outlets, size, plan, vpn_ready = TRUE,
                                   statuses = c("pending", "retry"), spread = "proportional", alloc = NULL) {
  item <- function(state, label, detail) list(state = state, label = label, detail = detail)
  dates_ok <- !is.na(from) && !is.na(to) && from <= to
  date_item <- if (is.na(from) || is.na(to)) item("neutral", "Date range", "Choose the days whose links to scrape.")
    else if (from > to) item("warning", "Date range", "The start date is after the end date.")
    else item("success", "Date range", sprintf("Links of %s to %s.", app_fmt_date(from), app_fmt_date(to)))
  outlets_ok <- length(selected) > 0
  outlet_item <- if (outlets_ok) item("success", "Domains", sprintf("%d of %d selected.", length(selected), n_outlets))
    else item("neutral", "Domains", "Select at least one domain.")
  kinds_ok <- length(statuses) > 0
  kinds_item <- if (kinds_ok) NULL else item("warning", "Which open links", "Choose at least one kind of open link.")
  size_ok <- !is.na(size) && size >= 1
  size_item <- if (size_ok) NULL
    else if (spread == "custom") item("warning", "Links in this run", "Enter a number for at least one domain with open links.")
    else item("warning", "Links in this run", "Enter a number of links (at least 1).")

  kind_names <- c(pending = "never attempted", retry = "retry", parse_failure = "parse failures")
  eligible <- if (is.null(plan)) NA else sum(scrape_articles_open(plan, statuses))
  waiting <- if (is.null(plan) || !"retry" %in% statuses) 0 else sum(plan$waiting_backoff)
  work_ok <- !is.na(eligible) && eligible > 0
  work_item <- if (!dates_ok || !outlets_ok) {
    item("neutral", "Open links", "Counted once dates and domains are set.")
  } else if (is.null(plan)) {
    item("neutral", "Open links", "Counting… (or the database is not reachable).")
  } else if (!kinds_ok) {
    NULL
  } else if (eligible == 0) {
    item("warning_strong", "Nothing to scrape",
         paste("Every link of these kinds and days is done, in error, excluded, claimed by a running job or waiting in the retry back-off.",
               if (waiting > 0) sprintf("%s retry links wait in the back-off.", app_fmt_int(waiting)) else ""))
  } else {
    parts <- vapply(intersect(names(kind_names), statuses),
                    function(k) paste(app_fmt_int(sum(plan[[k]])), kind_names[[k]]), character(1))
    take <- if (!is.null(alloc)) sum(alloc) else if (size_ok) min(size, eligible) else eligible
    item("success", "Open links", sprintf(
      "%s links can be scraped (%s); this run takes %s.%s",
      app_fmt_int(eligible), paste(parts, collapse = ", "), app_fmt_int(take),
      if (waiting > 0) sprintf(" %s retry links wait in the back-off (5 failed attempts: 7 days' wait).", app_fmt_int(waiting)) else ""))
  }
  tail <- if (is.null(alloc)) NULL else scrape_articles_tail(alloc)
  tail_item <- if (is.null(tail)) NULL else item("info", "End of the run", sprintf(
    "The last %s requests all go to %s, because the other domains run out first. A pause after each request, or the equal spread, is gentler on it.",
    app_fmt_int(tail$n), tail$domain))
  runtime_item <- scrape_runtime_check(vpn_ready)
  ok <- dates_ok && outlets_ok && kinds_ok && size_ok && work_ok && vpn_ready
  hint <- if (ok) "Runs in the background. You can close the dashboard while it works."
    else if (!dates_ok) "Choose a valid date range to continue."
    else if (!outlets_ok) "Select at least one domain to continue."
    else if (!kinds_ok) "Choose which open links to take."
    else if (!size_ok) "Enter how many links this run takes."
    else if (!vpn_ready) "Register the home network first (see the check above). A dry run works without it."
    else "There is nothing to scrape for these days and domains."
  list(items = Filter(Negate(is.null), list(date_item, outlet_item, kinds_item, size_item, work_item, tail_item, runtime_item)),
       ok = ok, hint = hint)
}
