# newsmedia_scraper dashboard (R Shiny, runs locally): entry point.
#
# Start it from the project root, with renv active (so not with --vanilla):
#   Rscript -e 'shiny::runApp("app", port = 3838, launch.browser = TRUE)'
#
#   NEWS_DASHBOARD_DB=test Rscript -e 'shiny::runApp("app", port = 3838)'   # on the test database
#
# Layout: one row of tabs at the top, a thin status strip under it (running jobs on
# the left, database and VPN state on the right), a small database box in the
# bottom-left corner (what is being read from the database now, and the running runs;
# APP-13); the app opens on Overview.
# Rules (CLAUDE.md §5.1): the dashboard only reads data and starts jobs. Everything
# it reads or starts goes through app/data_access.R, which uses core/ (database
# login "reader", core/launch.R for job starts). Visual style:
# VISUAL_STYLING_GUIDE.md, implemented in assets/css/ and assets/r/nm_style.R
# (no colours in R code outside assets/).
#
# Files: components.R (shared UI pieces), data_access.R (data and job starts),
# job_watch.R (follows a started job), run_progress.R (live progress of a run, opened
# from the status strip), tabs/<tab>.R (one file per tab or page), www/dashboard.js
# (small display helpers).

library(shiny)
library(bslib)

# shiny::runApp() runs this file with the app folder as working directory.
app_dir <- normalizePath(getwd())
if (!file.exists(file.path(app_dir, "app.R")) || basename(app_dir) != "app") {
  stop("Start the dashboard with shiny::runApp(\"app\") from the project root.")
}
project_root <- dirname(app_dir)

# Load the app's files in a fixed order and stop if a name is defined twice
# (CLAUDE.md §5.1 rule 5; R would otherwise silently keep the last definition).
app_load_files <- function(files, envir) {
  seen <- character(0)
  for (f in files) {
    file_env <- new.env(parent = envir)
    sys.source(f, envir = file_env)
    defined <- ls(file_env, all.names = TRUE)
    twice <- intersect(defined, c(seen, ls(envir, all.names = TRUE)))
    if (length(twice) > 0) {
      stop("Defined twice: ", paste(twice, collapse = ", "), " (in ", basename(f), ")")
    }
    for (name in defined) assign(name, get(name, envir = file_env), envir = envir)
    seen <- c(seen, defined)
  }
}

# core/ (database connection, settings, job launcher; never pipeline/: the app
# starts jobs, it does not run stages), the style code from assets/, then the app.
core_files <- sort(list.files(file.path(project_root, "core"), pattern = "[.]R$", full.names = TRUE))
app_load_files(
  c(core_files[basename(core_files) != "load.R"],
    file.path(project_root, "assets", "r", "nm_style.R"),
    file.path(app_dir, c(
      "components.R",
      "data_access.R",
      "job_watch.R",
      "run_progress.R",
      "tabs/overview.R",
      "tabs/scrape_links.R",
      "tabs/scrape_wayback.R",
      "tabs/scrape_articles.R",
      "tabs/scrape.R",
      "tabs/analytics_completeness.R",
      "tabs/analytics.R"
    ))),
  envir = environment()
)

app_ui <- function(request) {
  page_navbar(
    id = "main_tab",
    title = app_brand(),
    window_title = "Newsmedia Scraper",
    selected = "overview",
    fillable = FALSE,
    underline = TRUE,
    theme = bs_theme(version = 5),
    header = tagList(
      app_dependencies(project_root, app_dir),
      app_status_bar(note = uiOutput("running_jobs"), status = uiOutput("system_status")),
      app_db_box(runs = uiOutput("db_box_runs"))         # bottom-left corner, fixed (APP-13)
    ),

    nav_panel("Overview", value = "overview", icon = icon("house"), overview_ui("overview")),
    nav_panel("Scrape", value = "scrape", icon = icon("cloud-arrow-down"), scrape_ui("scrape")),
    nav_panel(
      "Geo Analysis", value = "geo", icon = icon("earth-europe"),
      app_placeholder_tab("Geo Analysis",
                          "Which places the articles report on: mentions per region and outlet, on maps over time.",
                          "earth-europe")
    ),
    nav_panel(
      "Topics", value = "topics", icon = icon("tags"),
      app_placeholder_tab("Topics", "What the articles are about: topic classification per outlet and day.", "tags")
    ),
    nav_panel("Analytics", value = "analytics", icon = icon("chart-line"), analytics_ui("analytics")),
    nav_panel(
      "Settings", value = "settings", icon = icon("gear"),
      app_placeholder_tab("Settings", "Outlets, run defaults and connections.", "gear")
    )
  )
}

app_server <- function(input, output, session) {
  output$system_status <- renderUI({
    invalidateLater(60000)
    app_system_status_ui(app_system_status())
  })
  running <- reactive({                                # one poll for the strip and the database box
    invalidateLater(10000)
    app_running_runs()
  })
  output$running_jobs <- renderUI(app_running_jobs_ui(running()))
  output$db_box_runs <- renderUI(app_db_box_runs_ui(running()))
  app_run_progress_watcher(input, output, session)   # a run chip opens its live progress (APP-8)
  overview_server("overview", main_tab = reactive(input$main_tab))
  scrape_server("scrape", main_tab = reactive(input$main_tab))
  analytics_server("analytics", main_tab = reactive(input$main_tab))
}

shinyApp(app_ui, app_server)
