# Overview tab: the start page of the dashboard (APP-2).
#
# Key figures, the coverage heatmap (articles downloaded or links collected per
# outlet and day, switched at the top of the chart; APP-10), progress per outlet
# for the same window (links done, failed, waiting) and the latest runs. Outlets
# are named without their top-level domain on this page (spiegel, faz, n-tv).
# Reads (app/data_access.R): app_overview_figures(), app_coverage_daily(),
# app_queue(), app_summary_uncounted(), app_runs(). The figures, the heatmap and the
# progress table come from stored counts that every run refreshes when it ends (APP-14),
# so changing the window is quick; a note under the chart says how fresh they are.
# Charts follow VISUAL_STYLING_GUIDE.md (assets/r/nm_style.R).

# What the coverage chart shows (APP-10, Zorbey 2026-12-11).
overview_coverage_kinds <- c("Articles downloaded" = "articles", "Links collected" = "links")

overview_ui <- function(id) {
  ns <- NS(id)
  win <- app_default_window()
  app_page(
    wide = TRUE,
    app_page_header(
      "Overview",
      "Where the corpus stands: what has been collected, what is missing and what ran last."
    ),
    uiOutput(ns("tiles")),
    app_panel(
      "Coverage",
      aside = div(class = "nm-inline-dates",
                  scrape_links_date_field(ns("from"), "From", app_today(), value = win$from),
                  scrape_links_date_field(ns("to"), "To", app_today(), value = win$to)),
      div(class = "nm-coverage-head",
          app_pills(ns("coverage_kind"), overview_coverage_kinds, selected = "articles"),
          tags$p(class = "nm-coverage-title", textOutput(ns("coverage_title"), inline = TRUE))),
      div(class = "nm-chart nm-chart--full", plotOutput(ns("heatmap"), height = "auto")),
      uiOutput(ns("counts_note"))
    ),
    app_panel(
      "Progress per Outlet",
      lead = "Links of the same window by state. Done = article stored (paywalled teasers included). Excluded links (not articles) are counted apart.",
      uiOutput(ns("queue"))
    ),
    app_panel("Latest Runs", uiOutput(ns("runs")))
  )
}

overview_server <- function(id, main_tab = reactive("overview")) {
  moduleServer(id, function(input, output, session) {
    win <- app_default_window()
    from <- reactive({ d <- scrape_links_as_date(input$from); if (is.na(d)) win$from else d })
    to <- reactive({ d <- scrape_links_as_date(input$to); if (is.na(d)) win$to else d })
    # refresh when the tab is opened again, and every 5 minutes while it is open
    tick <- reactive({ main_tab(); invalidateLater(300000); Sys.time() })

    figures <- reactive({ tick(); app_overview_figures() })
    output$tiles <- renderUI(overview_tiles(figures()))
    # The page reads stored counts (APP-14): say how fresh they are and which runs they lack.
    output$counts_note <- renderUI({
      f <- figures()
      if (is.null(f)) return(NULL)
      overview_counts_note(f$refreshed_at, app_summary_uncounted())
    })

    coverage <- reactive({
      tick()
      if (from() > to()) return(NULL)
      app_coverage_daily(from(), to())
    })
    kind <- reactive(input$coverage_kind %||% "articles")
    output$coverage_title <- renderText(
      if (kind() == "links") "Links per outlet and day" else "Articles per outlet and publication day")
    n_rows <- reactive({ d <- coverage(); if (is.null(d)) 1 else max(1, length(unique(d$domain))) })
    output$heatmap <- renderPlot({
      d <- coverage()
      validate(need(from() <= to(), "The start date is after the end date."),
               need(!is.null(d), "The database is not reachable."),
               need(nrow(d) > 0, "No links or articles for these days yet."))
      overview_heatmap(d, from(), to(), show = kind())
    }, height = function() 150 + 21 * n_rows(), res = 96, bg = "transparent")

    output$queue <- renderUI({
      tick()
      q <- if (from() <= to()) app_queue(from(), to()) else NULL
      if (is.null(q)) return(tags$p(class = "nm-empty", "Not available."))
      q <- q[q$links > 0, , drop = FALSE]
      q <- q[app_domain_order(q$domain), , drop = FALSE]                 # alphabetical (Zorbey 2026-12-12)
      q$progress <- q$progress_rate
      q$domain <- overview_outlet_label(q$domain)
      app_table(q, c(domain = "Outlet", links = "Links", done = "Done", parse_failure = "Parse failure",
                     error = "Error", retry = "Retry", pending = "Never attempted", excluded = "Excluded",
                     progress = "Finished"),
                numeric = c("links", "done", "parse_failure", "error", "retry", "pending", "excluded"),
                percent = "progress", empty = "No links in this window.")
    })

    output$runs <- renderUI({
      tick()
      r <- app_runs(10, kinds = c("links", "articles", "cleaning", "discovery", "parser_check", "reparse"))
      if (is.null(r)) return(tags$p(class = "nm-empty", "Not available."))
      overview_runs_table(r)
    })
  })
}

#' The key-figure tiles.
overview_tiles <- function(f) {
  if (is.null(f)) {
    return(div(class = "nm-tiles", app_stat_tile("Database", "–", "Not reachable: is PostgreSQL running?")))
  }
  last <- f$last_run
  div(
    class = "nm-tiles",
    app_stat_tile("Active Outlets", app_fmt_int(f$outlets), "In config/outlets.yaml"),
    app_stat_tile("Links Found", app_fmt_int(f$links),
                  sprintf("%s done (%.1f%%)", app_fmt_int(f$links_done), 100 * f$links_done / max(f$links, 1))),
    app_stat_tile("Articles", app_fmt_int(f$articles), sprintf("%s of them paywalled teasers", app_fmt_int(f$teasers))),
    app_stat_tile("Links Waiting", app_fmt_int(f$links_open), "Never attempted or in retry"),
    app_stat_tile("Last Run",
                  if (is.null(last)) "–" else app_fmt_kind(last$kind),
                  if (is.null(last)) "No run yet" else sprintf("Run %s, %s, %s", last$run_id, last$status, app_fmt_ago(last$at)))
  )
}

#' How fresh the page's stored counts are (APP-14): when they were last refreshed, the runs
#' still going (counted when they end) and runs that ended without a refresh.
#' @param refreshed_at time of the newest refresh (NA: never refreshed)
#' @param uncounted data.frame(run_id, kind, reason) from app_summary_uncounted(), or NULL
overview_counts_note <- function(refreshed_at, uncounted) {
  if (is.null(refreshed_at) || length(refreshed_at) == 0 || is.na(refreshed_at)) {
    return(tags$p(class = "nm-hint", "These numbers come from stored counts, which have not been built yet: run ",
                  tags$code("Rscript tools/summary_refresh.R"), " once."))
  }
  runs <- function(reason) {
    u <- if (is.null(uncounted)) NULL else uncounted[uncounted$reason == reason, , drop = FALSE]
    if (is.null(u) || !nrow(u)) return(NULL)
    shown <- head(u, 3)
    txt <- paste(sprintf("run %s (%s)", shown$run_id, tolower(app_fmt_kind(shown$kind))), collapse = ", ")
    if (nrow(u) > 3) txt <- sprintf("%s and %d more", txt, nrow(u) - 3)
    txt
  }
  running <- runs("running")
  missed <- runs("ended_after_refresh")
  tags$p(class = "nm-hint",
         sprintf("Numbers on this page as of %s; they are recounted whenever a run ends.", app_fmt_time(refreshed_at)),
         if (!is.null(running)) sprintf(" Still running: %s, counted when it ends.", running),
         if (!is.null(missed)) tagList(sprintf(" Not counted yet: %s ended without a recount; run ", missed),
                                       tags$code("Rscript tools/summary_refresh.R"), "."))
}

#' Outlet names without their top-level domain (spiegel.de -> spiegel, faz.net -> faz);
#' a name that two outlets would share keeps its domain.
overview_outlet_label <- function(domain) {
  short <- sub("\\.[A-Za-z]+$", "", domain)
  clash <- tapply(domain, short, function(x) length(unique(x)) > 1)   # e.g. a.de and a.at
  ifelse(as.logical(clash[short]), domain, short)
}

#' Top of the colour scale when a few days are extreme (guide §7.2, heavy tails): the
#' 99th percentile of the tiles' values if the largest is more than twice that, else NA
#' (no cap). E.g. heise.de lists 20,641 links on 2025-02-14, where 99 % of days have
#' under 600: without a cap every other tile would be pale.
overview_colour_cap <- function(values) {
  v <- values[!is.na(values) & values > 0]
  if (length(v) < 20) return(NA_real_)
  q <- as.numeric(stats::quantile(v, 0.99, names = FALSE))
  if (max(v) > 2 * q) q else NA_real_
}

#' Windows longer than this many days are drawn without tile gaps and × marks (APP-14).
overview_dense_days <- 150

#' Articles downloaded or links collected per outlet x day as a heatmap (guide §12:
#' sequential ramp, missing slate with ×, outlets in alphabetical order from the top
#' (Zorbey 2026-12-12), date ticks that thin out with the window (APP-14, nm_date_breaks()).
#' Articles: white = links but no article yet. Links (APP-10): every link of the day,
#' scraped or not; more links = deeper red, a day without a link is missing (×).
#' @param d data.frame(domain, day, links, articles) from app_coverage_daily()
#' @param show "articles" or "links"
overview_heatmap <- function(d, from, to, show = c("articles", "links")) {
  show <- match.arg(show)
  days <- seq(from, to, by = "day")
  outlets <- rev(app_sort_domains(unique(d$domain)))  # ggplot draws the first level at the bottom: a.de on top
  g <- expand.grid(domain = outlets, day = days, stringsAsFactors = FALSE)
  g <- merge(g, d[, c("domain", "day", "links", "articles")], by = c("domain", "day"), all.x = TRUE)
  g$links[is.na(g$links)] <- 0
  g$articles[is.na(g$articles)] <- 0
  g$value <- if (show == "links") ifelse(g$links == 0, NA, g$links)
             else ifelse(g$links == 0 & g$articles == 0, NA, g$articles)
  cap <- overview_colour_cap(g$value)                # one extreme day must not turn every other tile pale
  labels <- overview_outlet_label(outlets)
  g$outlet <- factor(labels[match(g$domain, outlets)], levels = labels)
  window <- sprintf("%s–%s", format(from, "%d.%m.%y"), format(to, "%d.%m.%y"))
  # Over long windows a day is a pixel or two wide: the 1 px gaps would draw stripes and the
  # × marks merge into solid lines, so days without a link are plain slate there (APP-14).
  dense <- length(days) > overview_dense_days
  missing <- if (dense) "slate = no link that day" else "× = no link that day"
  if (show == "links") {
    legend <- sprintf("Links per day (square-root scale; %s", missing)
    caption <- sprintf("Source: newsmedia_scraper database, %s, n = %s links by the date their sitemap gave them (excluded non-article links left out; undated links have no day).",
                       window, app_fmt_int(sum(d$links)))
  } else {
    legend <- sprintf("Articles per day (square-root scale; white = links but no article yet, %s", missing)
    caption <- sprintf("Source: newsmedia_scraper database, %s, n = %s articles by publication day, German time (current versions; exclusions not applied).",
                       window, app_fmt_int(sum(d$articles)))
  }
  legend <- paste0(legend, if (is.na(cap)) ")" else sprintf("; darkest = %s or more)", app_fmt_int(ceiling(cap))))
  ggplot2::ggplot(g, ggplot2::aes(x = day, y = outlet, fill = value)) +
    ggplot2::geom_tile(colour = if (dense) NA else nm_mode("dark")$gap, linewidth = 0.35,
                       height = if (dense) 0.86 else 1) +           # dense: a gap between outlets only

    geom_nm_na_marker(data = g[is.na(g$value) & !dense, , drop = FALSE], mode = "dark", size = 0.9) +
    scale_fill_nm_seq(name = legend, trans = "sqrt", mode = "dark", zero_white = show == "articles",
                      limits = c(0, if (is.na(cap)) NA else cap), oob = scales::squish,
                      labels = scales::label_comma()) +
    scale_x_nm_date(days, expand = c(0, 0)) +                     # fewer date labels the longer the window (APP-14)
    ggplot2::scale_y_discrete(expand = c(0, 0)) +
    ggplot2::labs(x = NULL, y = NULL, caption = caption) +
    theme_nm_heatmap("dark", base_size = 11) +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "transparent", colour = NA),
                   panel.background = ggplot2::element_rect(fill = "transparent", colour = NA),
                   legend.background = ggplot2::element_rect(fill = "transparent", colour = NA),
                   legend.position = "bottom", legend.justification = "left",
                   legend.key.width = grid::unit(3, "cm"),
                   legend.margin = ggplot2::margin(6, 0, 0, 0),
                   plot.margin = ggplot2::margin(4, 4, 4, 0))
}

#' The latest runs as a table (used by Overview and Analytics).
overview_runs_table <- function(r) {
  r$status_badge <- lapply(r$status, app_run_status_badge)
  r$window <- ifelse(is.na(r$window_from), "–", paste(app_fmt_date(r$window_from), "–", app_fmt_date(r$window_to)))
  r$started <- app_fmt_time(r$started_at)
  r$duration <- vapply(r$seconds, overview_fmt_duration, "")
  r$kind <- app_fmt_kind(r$kind)
  app_table(r, c(run_id = "Run", kind = "Kind", status_badge = "Status", window = "Window", started = "Started",
                 duration = "Duration", requests = "Requests", articles = "Articles"),
            numeric = c("requests", "articles"), empty = "No runs yet.")
}

#' 75 -> "1 min", 7300 -> "2 h 2 min".
overview_fmt_duration <- function(s) {
  if (is.na(s)) return("–")
  s <- as.numeric(s)
  if (s < 60) sprintf("%d s", round(s)) else if (s < 3600) sprintf("%d min", round(s / 60))
  else sprintf("%d h %d min", floor(s / 3600), round((s %% 3600) / 60))
}
