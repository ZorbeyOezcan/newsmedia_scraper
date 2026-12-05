# Overview tab: the start page of the dashboard.
#
# Design skeleton only (Zorbey, 2026-12-05: Scrape tab first). Later (TODO APP-2):
# key figures, coverage heatmap outlet x day, queue sizes and latest runs, read from
# the dashboard views (DB-6) through app/data_access.R.

overview_ui <- function(id) {
  ns <- NS(id)
  links <- app_link_collection_summary()
  app_page(
    wide = TRUE,
    app_page_header(
      "Overview",
      "Where the corpus stands: what has been collected, what is missing and what needs attention."
    ),
    div(
      class = "nm-tiles",
      app_stat_tile("Outlets", length(app_outlets()), "Active in the outlet list"),
      app_stat_tile(
        "Days With Links",
        if (is.na(links$last)) "–" else app_fmt_int(as.integer(links$last - links$first) + 1L),
        if (is.na(links$last)) "No links collected yet" else
          paste(app_fmt_date(links$first), "to", app_fmt_date(links$last))
      ),
      app_stat_tile("Articles Scraped", "–", "Shown once the database is connected"),
      app_stat_tile("Last Run", "–", "Shown once the database is connected")
    ),
    app_placeholder(
      "chart-column",
      tags$strong("Coverage, queues and recent runs go here."), tags$br(),
      "Articles per outlet and day, links still waiting, in retry or failed, and the latest runs."
    )
  )
}

overview_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Nothing reactive yet.
  })
}
