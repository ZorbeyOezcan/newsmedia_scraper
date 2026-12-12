# Analytics -> Domain Completeness (APP-15, Zorbey 2026-12-12).
#
# Choose one or more domains and a date range; "Show completeness" opens a full-screen view
# with a chart of only those domains (bars per day, week or month: one row per domain, one
# column per measure) and summary statistics per domain: the average per day, week and month,
# and the days, weeks and months that look like holes.
#
# Measures:
#   Links           links without an active exclusion label, by the day their sitemap gave
#                   them (dashboard.link_day; undated links have no day and are listed apart)
#   Raw articles    every current article (articles.articles), by publication day, German time
#   Clean articles  the corpus (cleaning.corpus: current articles whose link is not excluded),
#                   by publication day; paywalled teasers included, as in the corpus
# A hole is a period with nothing, or with under half of what it usually has (the yardstick of
# the links completeness check, LINKS-8/LINKS-11: half the usual volume). Days are compared with
# the average of the same weekday in the range (weekends are quieter; with fewer than 14 days,
# with the average day), weeks and months with the average complete week or month of the range.
# Not judged: weeks and months cut by the start or end of the range, and periods expected to
# have fewer than 10 (too few for a gap to stand out from chance). Holiday weeks are not treated
# apart here (the links completeness check does that, LINKS-12).
#
# Reads (app/data_access.R): app_outlets(), app_domain_daily(): one query set per "Show"; the
# day, week and month views are computed here from the daily counts. Chart and table follow
# VISUAL_STYLING_GUIDE.md (assets/r/nm_style.R); layout classes .nm-dc-* in
# assets/css/nm_dashboard.css. Domains alphabetical everywhere (Zorbey 2026-12-12).

# What the page can show, in the order of the chart's columns.
analytics_completeness_measures <- c("Links" = "links", "Raw articles" = "raw_articles",
                                     "Clean articles" = "clean_articles")
analytics_completeness_units <- c("Per day" = "day", "Per week" = "week", "Per month" = "month")

# When a period counts as a hole (see the header).
analytics_completeness_rules <- list(
  thin_share = 0.5,          # under this share of the usual -> thin (links.completeness: half the usual volume)
  min_expected = 10,         # periods expected to have fewer are not judged
  weekday_min_days = 14      # ranges at least this long compare a day with the same weekday
)

# ---- page and dialog ---------------------------------------------------------------------

analytics_completeness_ui <- function(id) {
  ns <- NS(id)
  win <- app_default_window()
  outlets <- analytics_completeness_outlets()
  tagList(
    app_form_section(
      1, "Date Range",
      div(class = "nm-date-row",
          scrape_links_date_field(ns("from"), "From", app_today(), value = win$from),
          div(class = "nm-date-sep", `aria-hidden` = "true", icon("arrow-right")),
          scrape_links_date_field(ns("to"), "To", app_today(), value = win$to)),
      div(class = "nm-hint", "Calendar days in German time, both included. Weeks run from Monday to Sunday.")
    ),
    app_form_section(
      2, "Domains",
      aside = textOutput(ns("domain_count"), inline = TRUE),
      div(class = "nm-toolbar",
          actionButton(ns("select_all"), "Select all", icon = icon("check-double"), class = "nm-btn-secondary"),
          actionButton(ns("select_none"), "Deselect all", icon = icon("xmark"), class = "nm-btn-secondary")),
      div(class = "nm-outlets",
          checkboxGroupInput(ns("domains"), label = NULL, width = "100%",
                             choiceNames = lapply(outlets, function(o) tags$span(class = "nm-outlet-name", o)),
                             choiceValues = outlets, selected = character(0)))
    ),
    div(class = "nm-start",
        actionButton(ns("show"), "Show completeness", icon = icon("expand"), class = "nm-btn-start")),
    uiOutput(ns("page_result"))
  )
}

analytics_completeness_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    outlets <- analytics_completeness_outlets()
    observeEvent(input$select_all, updateCheckboxGroupInput(session, "domains", selected = outlets))
    observeEvent(input$select_none, updateCheckboxGroupInput(session, "domains", selected = character(0)))
    output$domain_count <- renderText(sprintf("%d of %d selected", length(input$domains), length(outlets)))

    shown <- reactiveVal(NULL)            # what "Show completeness" loaded: list(from, to, domains, grid, undated, checks)
    unit <- reactiveVal("day")            # the unit pill; every new range starts at its own default
    observeEvent(input$unit, unit(input$unit))
    open_dialog <- function() {
      showModal(analytics_completeness_dialog(ns, shown(), unit = isolate(unit()),
                                              show = isolate(input$measures) %||% "all"))
    }
    observeEvent(input$show, {
      from <- scrape_links_as_date(input$from)
      to <- scrape_links_as_date(input$to)
      domains <- app_sort_domains(input$domains %||% character(0))
      problem <- analytics_completeness_check(from, to, domains)
      if (!is.null(problem)) return(showNotification(problem, type = "warning"))
      res <- app_domain_daily(from, to, domains)
      if (is.null(res)) return(showNotification("The database is not reachable.", type = "error"))
      shown(list(from = from, to = to, domains = domains,
                 grid = analytics_completeness_grid(res$daily, from, to, domains),
                 undated = res$undated, checks = res$checks))
      unit(analytics_completeness_unit_default(from, to))
      open_dialog()
    })
    observeEvent(input$reopen, if (!is.null(shown())) open_dialog())

    measures <- reactive({
      m <- input$measures %||% "all"
      if (identical(m, "all")) unname(analytics_completeness_measures) else m
    })
    periods <- reactive({ req(shown()); analytics_completeness_periods(shown()$grid, unit()) })
    stats <- reactive({ req(shown()); analytics_completeness_stats(shown()$grid) })

    output$chart <- renderPlot({
      s <- shown()
      req(s)
      analytics_completeness_chart(periods(), s$from, s$to, unit(), measures())
    }, height = function() analytics_completeness_chart_height(length(shown()$domains)), res = 96, bg = "transparent")
    output$legend <- renderUI(analytics_completeness_legend(unit()))
    output$stats <- renderUI(analytics_completeness_table(stats(), periods(), unit(), measures()))
    output$notes <- renderUI({ req(shown()); analytics_completeness_notes(shown()) })
    output$page_result <- renderUI({
      s <- shown()
      if (is.null(s)) return(NULL)
      app_panel(
        "Summary Statistics",
        aside = actionButton(ns("reopen"), "Full screen", icon = icon("expand"), class = "nm-btn-secondary"),
        lead = sprintf("%s, %s to %s, as last shown. The full-screen view has the chart and where the holes are.",
                       analytics_completeness_domains_text(s$domains), app_fmt_date(s$from), app_fmt_date(s$to)),
        analytics_completeness_table(stats(), periods(), unit(), measures(), where = FALSE),
        analytics_completeness_notes(s))
    })
  })
}

#' The full-screen view (Bootstrap's own .modal-fullscreen): pills for the unit and the
#' measures, the chart, its legend, the statistics and the notes. The outputs live in the
#' page's module (ns), so closing and reopening keeps the loaded data.
#' @param s the loaded result (shown() in the server)
#' @param unit,show the pills' current choices ("day"/"week"/"month"; "all" or one measure)
analytics_completeness_dialog <- function(ns, s, unit, show = "all") {
  m <- modalDialog(
    title = tagList(icon("chart-column"), "Domain Completeness",
                    tags$span(class = "nm-dc-sub", sprintf("%s · %s to %s", analytics_completeness_domains_text(s$domains),
                                                           app_fmt_date(s$from), app_fmt_date(s$to)))),
    div(class = "nm-dc-toolbar",
        app_pills(ns("unit"), analytics_completeness_units, selected = unit),
        app_pills(ns("measures"), c("All three" = "all", analytics_completeness_measures), selected = show)),
    div(class = "nm-chart nm-dc-chart", plotOutput(ns("chart"), height = "auto")),
    uiOutput(ns("legend")),
    tags$h3(class = "nm-dc-heading", "Summary Statistics"),
    div(class = "nm-dc-stats", uiOutput(ns("stats"))),
    uiOutput(ns("notes")),
    size = "m", easyClose = TRUE, footer = modalButton("Close")
  )
  htmltools::tagQuery(m)$find(".modal-dialog")$addClass("modal-fullscreen nm-dc-dialog")$allTags()
}

#' Explanation of the chart's marks, under the chart (guide §6: never colour alone).
analytics_completeness_legend <- function(unit) {
  per <- switch(unit, day = "day", week = "week", month = "month")
  usual <- switch(unit,
                  day = "the average of the same weekday in the range (weekends are quieter)",
                  week = "the average complete week of the range",
                  month = "the average complete month of the range, per day of the month")
  tags$ul(
    class = "nm-legend nm-legend--states",
    tags$li(tags$strong("Bars:"), sprintf(" links, raw or clean articles per %s.", per),
            if (unit != "day") sprintf(" A hollow bar is a %s cut by the start or end of the range (not judged).", per)),
    tags$li(tags$strong("Dashed line:"), sprintf(" the average per %s%s.", per,
                                                 if (unit == "day") "" else sprintf(" (complete %ss only)", per))),
    tags$li(tags$strong("▲ under the axis:"), sprintf(" under half the usual, compared with %s.", usual)),
    tags$li(tags$strong("× under the axis:"), sprintf(" nothing at all, although at least %d were expected.",
                                                      analytics_completeness_rules$min_expected)),
    tags$li(tags$strong("Not judged:"), sprintf(" %ss expected to have fewer than %d. Weeks with holidays (Christmas, New Year, Easter) can be thin without a gap in the data.",
                                               per, analytics_completeness_rules$min_expected))
  )
}

#' The statistics table: one row per domain and measure (domains alphabetical).
#' @param st analytics_completeness_stats(); p analytics_completeness_periods() at the chart's unit
#' @param where with the column that lists the holes (the full-screen view; the page leaves it out)
analytics_completeness_table <- function(st, p, unit, measures = unname(analytics_completeness_measures), where = TRUE) {
  st <- st[st$measure %in% measures, , drop = FALSE]
  if (!nrow(st)) return(tags$p(class = "nm-empty", "Nothing to show."))
  st <- st[order(match(st$domain, app_sort_domains(unique(st$domain))), match(st$measure, analytics_completeness_measures)), ]
  num <- function(x) lapply(x, function(v) tags$span(analytics_completeness_fmt(v)))   # tags keep decimals; right-aligned
  first <- !duplicated(st$domain)
  st$domain_shown <- ifelse(first, st$domain, "")
  st$measure_label <- names(analytics_completeness_measures)[match(st$measure, analytics_completeness_measures)]
  for (k in c("per_day", "per_week", "per_month")) st[[paste0(k, "_txt")]] <- num(st[[k]])
  cols <- c(domain_shown = "Domain", measure_label = "Shows", total = "Total", per_day_txt = "Average a day",
            per_week_txt = "Average a week", per_month_txt = "Average a month", empty_days = "Empty days",
            thin_days = "Thin days", thin_weeks = "Thin weeks", thin_months = "Thin months")
  if (where) {
    st$where <- vapply(seq_len(nrow(st)), function(i) {
      analytics_completeness_where(p[p$domain == st$domain[i] & p$measure == st$measure[i], , drop = FALSE], unit)
    }, "")
    cols <- c(cols, where = sprintf("Holes per %s", unit))
  }
  div(class = "nm-dc-stats",
      app_table(st, cols,
                numeric = c("total", "per_day_txt", "per_week_txt", "per_month_txt", "empty_days", "thin_days",
                            "thin_weeks", "thin_months"),
                wrap = "where"))
}

#' Notes under the statistics: undated links (not in the chart) and the links completeness
#' checks whose window overlaps the range (LINKS-8).
analytics_completeness_notes <- function(s) {
  und <- s$undated
  und <- if (is.null(und)) und else und[und$links > 0, , drop = FALSE]
  chk <- s$checks
  tagList(
    if (!is.null(und) && nrow(und)) tags$p(class = "nm-hint", tags$strong("Undated links"),
      " are not in the chart (they have no day; the links stage counts them for every window): ",
      paste(sprintf("%s %s", und$domain, app_fmt_int(und$links))[app_domain_order(und$domain)], collapse = ", "), "."),
    if (!is.null(chk) && nrow(chk)) tagList(
      tags$h3(class = "nm-dc-heading", "Links Completeness Checks in This Range"),
      tags$p(class = "nm-hint", "The verdict of the newest links run of every window that overlaps the range (LINKS-8): ",
             "Complete means every sitemap file was read and the volume was as usual."),
      {
        chk <- chk[app_domain_order(chk$domain), , drop = FALSE]
        chk$badge <- lapply(chk$verdict, app_links_verdict_badge)
        chk$window <- paste(app_fmt_date(chk$window_from), "to", app_fmt_date(chk$window_to))
        chk$run <- vapply(chk$run_id, app_fmt_id, "")
        app_table(chk, c(domain = "Domain", run = "Links run", window = "Window", badge = "Verdict"))
      })
  )
}

# ---- logic (pure functions; tested in tests/testthat/test-app.R) ---------------------------

#' The domains the page offers: active outlets whose links or articles are collected (A-Z).
analytics_completeness_outlets <- function() app_sort_domains(unique(c(app_outlets("links"), app_outlets("articles"))))

#' Why the chosen range and domains cannot be shown, or NULL when they can.
analytics_completeness_check <- function(from, to, domains) {
  if (is.na(from) || is.na(to)) return("Choose a start and an end date.")
  if (from > to) return("The start date is after the end date.")
  if (!length(domains)) return("Choose at least one domain.")
  NULL
}

#' The unit a range opens with: days up to about three months, weeks up to two years, else months.
analytics_completeness_unit_default <- function(from, to) {
  n <- as.integer(to - from) + 1L
  if (n <= 92) "day" else if (n <= 731) "week" else "month"
}

#' "spiegel.de", "spiegel.de and zeit.de", "5 domains".
analytics_completeness_domains_text <- function(domains) {
  if (length(domains) == 1) domains else if (length(domains) == 2) paste(domains, collapse = " and ")
  else sprintf("%d domains", length(domains))
}

#' Daily counts as a full grid: every domain x measure x day of the range, zero where the
#' database has nothing.
#' @param daily data.frame(domain, day, links, raw_articles, clean_articles), days with something
#' @return data.frame(domain, measure, day, n)
analytics_completeness_grid <- function(daily, from, to, domains) {
  days <- seq(from, to, by = "day")
  ms <- unname(analytics_completeness_measures)
  out <- expand.grid(day = days, measure = ms, domain = domains, stringsAsFactors = FALSE)[, c("domain", "measure", "day")]
  out$n <- 0
  if (!is.null(daily) && nrow(daily)) {
    d <- daily[daily$domain %in% domains, , drop = FALSE]
    d$day <- as.Date(d$day)
    d <- d[d$day >= from & d$day <= to, , drop = FALSE]
    for (m in ms) {
      hit <- match(paste(out$domain, out$measure, out$day), paste(d$domain, m, d$day))
      take <- out$measure == m & !is.na(hit)
      out$n[take] <- as.numeric(d[[m]][hit[take]])
    }
  }
  out
}

#' The first day of a day's period: the day, the Monday of its week, the first of its month.
analytics_completeness_period_start <- function(day, unit) {
  switch(unit,
         day = day,
         week = day - (as.integer(format(day, "%u")) - 1L),
         month = as.Date(format(day, "%Y-%m-01")))
}

#' Length in days of the whole periods that start on `start`.
analytics_completeness_period_days <- function(start, unit) {
  switch(unit,
         day = rep(1L, length(start)),
         week = rep(7L, length(start)),
         month = as.integer(as.Date(format(start + 31, "%Y-%m-01")) - start))
}

#' Counts per period of every domain and measure, each period judged (see the header).
#' @param grid analytics_completeness_grid()
#' @param unit "day", "week" or "month"
#' @return data.frame(domain, measure, start, end (both inside the range), days_in, n, expected, share,
#'   average, state). state: "ok", "thin" (under half the usual), "none" (nothing although expected),
#'   "partial" (a week or month cut by the range), "few" (fewer than min_expected expected); the last
#'   two are not judged. average = the average per period (the chart's dashed line): per day over
#'   every day, per week or month over the complete ones (NA when there is none).
analytics_completeness_periods <- function(grid, unit = c("day", "week", "month"), rules = analytics_completeness_rules) {
  unit <- match.arg(unit)
  if (!nrow(grid)) {                                     # (paste() of nothing would still give one group)
    return(data.frame(domain = character(), measure = character(), start = as.Date(character()), end = as.Date(character()),
                      days_in = integer(), n = numeric(), expected = numeric(), share = numeric(), average = numeric(),
                      state = character()))
  }
  parts <- split(grid, paste(grid$domain, grid$measure, sep = "\r"))
  res <- lapply(parts, analytics_completeness_judge, unit = unit, rules = rules)
  do.call(rbind, c(unname(res), list(make.row.names = FALSE)))
}

#' analytics_completeness_periods() for one domain and measure (g: one row per day of the range).
analytics_completeness_judge <- function(g, unit, rules) {
  g <- g[order(g$day), , drop = FALSE]
  from <- min(g$day)
  to <- max(g$day)
  per_day <- sum(g$n) / nrow(g)
  key <- format(analytics_completeness_period_start(g$day, unit))
  p <- data.frame(start = as.Date(sort(unique(key))))
  p$n <- as.numeric(rowsum(g$n, key)[, 1])               # rowsum orders its groups like sort(unique(key))
  p$days_in <- as.integer(rowsum(rep(1L, nrow(g)), key)[, 1])
  p$complete <- p$days_in == analytics_completeness_period_days(p$start, unit)
  p$end <- pmin(p$start + analytics_completeness_period_days(p$start, unit) - 1L, to)
  p$start <- pmax(p$start, from)
  if (unit == "day") {
    p$average <- per_day
    weekday <- format(p$start, "%u")
    p$expected <- if (nrow(p) >= rules$weekday_min_days) as.numeric(stats::ave(p$n, weekday)) else per_day
  } else {
    full <- p[p$complete, , drop = FALSE]
    p$average <- if (nrow(full)) mean(full$n) else NA_real_
    rate <- if (nrow(full) && sum(full$days_in) > 0) sum(full$n) / sum(full$days_in) else per_day
    p$expected <- rate * p$days_in                       # months differ in length: compare per day
  }
  p$share <- ifelse(p$expected > 0, p$n / p$expected, NA_real_)
  p$state <- ifelse(!p$complete, "partial",
             ifelse(p$expected < rules$min_expected, "few",
             ifelse(p$n == 0, "none",
             ifelse(p$n < rules$thin_share * p$expected, "thin", "ok"))))
  data.frame(domain = g$domain[1], measure = g$measure[1], start = p$start, end = p$end, days_in = p$days_in,
             n = p$n, expected = p$expected, share = p$share, average = p$average, state = p$state,
             stringsAsFactors = FALSE)
}

#' Summary statistics per domain and measure.
#' @return data.frame(domain, measure, total, per_day, per_week, per_month, empty_days, thin_days, thin_weeks,
#'   thin_months). per_week / per_month average the complete weeks / months (NA without one); the thin
#'   counts include the empty periods of that unit except for days (empty_days apart); NA = nothing judged.
analytics_completeness_stats <- function(grid, rules = analytics_completeness_rules) {
  pd <- analytics_completeness_periods(grid, "day", rules)
  pw <- analytics_completeness_periods(grid, "week", rules)
  pm <- analytics_completeness_periods(grid, "month", rules)
  count_if <- function(p, states) {
    judged <- p$state %in% c("ok", "thin", "none")
    if (!any(judged)) NA_integer_ else sum(p$state %in% states)
  }
  keys <- unique(pd[, c("domain", "measure")])
  rows <- lapply(seq_len(nrow(keys)), function(i) {
    sel <- function(p) p[p$domain == keys$domain[i] & p$measure == keys$measure[i], , drop = FALSE]
    d <- sel(pd); w <- sel(pw); m <- sel(pm)
    data.frame(domain = keys$domain[i], measure = keys$measure[i], total = sum(d$n),
               per_day = sum(d$n) / nrow(d), per_week = w$average[1], per_month = m$average[1],
               empty_days = count_if(d, "none"), thin_days = count_if(d, "thin"),
               thin_weeks = count_if(w, c("thin", "none")), thin_months = count_if(m, c("thin", "none")),
               stringsAsFactors = FALSE)
  })
  do.call(rbind, c(rows, list(make.row.names = FALSE)))
}

#' The holes of one domain and measure as short text, ISO dates (guide §9: tables use ISO):
#' "2025-01-07 none, week of 2025-01-13 31 %"; at most `max`, then "+ n more".
#' @param p the rows of analytics_completeness_periods() for one domain and measure
analytics_completeness_where <- function(p, unit, max = 6) {
  h <- p[p$state %in% c("none", "thin"), , drop = FALSE]
  if (!nrow(h)) return(if (any(p$state %in% c("ok", "thin", "none"))) "no holes" else "not judged")
  label <- switch(unit, day = app_fmt_date(h$start), week = paste("week of", app_fmt_date(h$start)),
                  month = format(h$start, "%Y-%m"))
  value <- ifelse(h$state == "none", "nothing", sprintf("%d %%", as.integer(round(100 * h$share))))
  txt <- paste(label, value)
  if (length(txt) > max) txt <- c(txt[seq_len(max)], sprintf("+ %d more", length(txt) - max))
  paste(txt, collapse = ", ")
}

#' A count or an average as text: one decimal under 10, else a whole number with commas; NA "–".
analytics_completeness_fmt <- function(x) {
  if (length(x) != 1 || is.na(x)) return("–")
  if (abs(x) < 10 && x != round(x)) formatC(x, format = "f", digits = 1) else app_fmt_int(round(x))
}

#' Plot height in pixels: about 180 px a domain row, at least 420.
analytics_completeness_chart_height <- function(n_domains) max(420, 110 + 180 * max(1, n_domains))

#' The completeness chart (guide §7.1 one series: accent; §12 bars from zero, small multiples).
#' One row per domain (alphabetical, A at the top), one column per measure; the y scale is free
#' per domain and shared by its measures (so links and articles of a domain compare directly, and a
#' small domain's holes show too: said in the caption). Bars per period in the accent colour, hollow
#' for a week or month cut by the range; dashed line = the average per period, with the average and
#' the number of holes in the panel's top-right corner; under the axis a triangle for a thin period
#' and a cross for an empty one.
#' @param p analytics_completeness_periods()
#' @param measures which columns, in analytics_completeness_measures order
analytics_completeness_chart <- function(p, from, to, unit, measures = unname(analytics_completeness_measures)) {
  ink <- nm_mode("dark")
  measures <- unname(analytics_completeness_measures)[analytics_completeness_measures %in% measures]
  labels <- names(analytics_completeness_measures)[match(measures, analytics_completeness_measures)]
  p <- p[p$measure %in% measures, , drop = FALSE]
  domains <- app_sort_domains(unique(p$domain))
  p$row <- factor(p$domain, levels = domains)
  p$col <- factor(labels[match(p$measure, measures)], levels = labels)
  width <- as.numeric(p$end - p$start) + 1
  p$xmin <- p$start + 0.05 * width                                   # a 10 % gap between bars
  p$xmax <- p$end + 1 - 0.05 * width
  p$hollow <- p$state == "partial"
  # the marks sit under the axis, 8 % of the row's height below zero
  top <- tapply(pmax(p$n, ifelse(is.na(p$average), 0, p$average)), p$row, max)
  p$mark_y <- -0.08 * pmax(as.numeric(top[as.character(p$row)]), 1)

  panel <- unique(p[, c("row", "col", "domain", "measure", "average", "mark_y")])
  holes <- p[p$state %in% c("thin", "none"), , drop = FALSE]
  panel$holes <- vapply(seq_len(nrow(panel)), function(i)
    sum(holes$domain == panel$domain[i] & holes$measure == panel$measure[i]), 0L)
  panel$total <- vapply(seq_len(nrow(panel)), function(i)
    sum(p$n[p$domain == panel$domain[i] & p$measure == panel$measure[i]]), 0)
  per <- switch(unit, day = "day", week = "week", month = "month")
  panel$label <- ifelse(panel$total == 0, sprintf("No %s in this range", tolower(as.character(panel$col))),
    paste0(ifelse(is.na(panel$average), sprintf("No complete %s", per),
                  sprintf("Average %s a %s", vapply(panel$average, analytics_completeness_fmt, ""), per)),
           ifelse(panel$holes > 0, sprintf(" · %d %s", panel$holes, ifelse(panel$holes == 1, "hole", "holes")), "")))
  avg <- panel[panel$total > 0 & !is.na(panel$average), , drop = FALSE]

  window <- sprintf("%s–%s", format(from, "%d.%m.%y"), format(to, "%d.%m.%y"))
  totals <- vapply(measures, function(m) sum(p$n[p$measure == m]), 0)
  caption <- paste0(
    sprintf("Source: newsmedia_scraper database, %s, n = %s. ", window,
            paste(app_fmt_int(totals), tolower(labels), collapse = ", ")),
    "Links by the day their sitemap gave them (excluded links and undated links left out), articles by publication day (German time). ",
    "Y scales differ per domain.")
  caption <- paste(strwrap(caption, width = 190), collapse = "\n")

  ggplot2::ggplot(p) +
    ggplot2::geom_blank(ggplot2::aes(x = start, y = mark_y)) +
    ggplot2::geom_rect(data = p[!p$hollow, , drop = FALSE],
                       ggplot2::aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = n),
                       fill = nm_pal$accent, colour = NA) +
    ggplot2::geom_rect(data = p[p$hollow, , drop = FALSE],
                       ggplot2::aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = n),
                       fill = NA, colour = nm_pal$accent, linewidth = 0.4) +
    ggplot2::geom_hline(data = avg, ggplot2::aes(yintercept = average),
                        colour = ink$ink2, linetype = "dashed", linewidth = 0.4) +
    ggplot2::geom_point(data = holes, ggplot2::aes(x = start + (end - start + 1) / 2, y = mark_y,
                                                   shape = state),
                        colour = ink$ink, size = if (unit == "day") 1.8 else 2.6, show.legend = FALSE) +
    ggplot2::scale_shape_manual(values = c(thin = 17, none = 4)) +
    ggplot2::geom_text(data = panel, ggplot2::aes(x = to + 1, y = Inf, label = label),
                       hjust = 1, vjust = 1.4, size = 3.1, colour = ink$ink2) +
    ggplot2::facet_grid(rows = ggplot2::vars(row), cols = ggplot2::vars(col), scales = "free_y", switch = "y") +
    scale_x_nm_date(seq(from, to, by = "day"), limits = c(from, to + 1), expand = c(0, 0)) +
    ggplot2::scale_y_continuous(
      labels = scales::label_comma(),
      breaks = function(lim) { b <- scales::breaks_extended(4)(c(0, max(lim[2], 1))); b[b >= 0] },
      expand = ggplot2::expansion(mult = c(0.02, 0.25)), position = "right") +
    ggplot2::labs(x = NULL, y = NULL, caption = caption) +
    ggplot2::coord_cartesian(clip = "off") +                         # a mark on the first or last day stays whole
    theme_nm("dark", base_size = 11) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "transparent", colour = NA),
                   panel.background = ggplot2::element_rect(fill = "transparent", colour = NA),
                   strip.placement = "outside",
                   strip.text.y.left = ggplot2::element_text(angle = 0, hjust = 1, face = "bold", colour = ink$ink),
                   strip.text.x = ggplot2::element_text(hjust = 0, face = "bold", colour = ink$ink,
                                                        margin = ggplot2::margin(b = 6)),
                   panel.spacing.x = grid::unit(22, "pt"),
                   panel.spacing.y = grid::unit(26, "pt"),
                   plot.margin = ggplot2::margin(4, 4, 4, 0))
}
