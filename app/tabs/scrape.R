# Scrape tab: choose what to collect, then fill in that job's form.
#
# Three pages in one tab, switched without a reload:
#   "choose"   two big boxes: links from sitemaps / articles from links
#   "links"    form for a links job       (app/tabs/scrape_links.R)
#   "articles" form for an articles job   (not designed yet)
# Opening the Scrape tab always shows "choose" (Zorbey, 2026-12-05); the forms keep
# what was entered.

scrape_ui <- function(id) {
  ns <- NS(id)
  bslib::navset_hidden(
    id = ns("page"),
    bslib::nav_panel_hidden("choose", scrape_choose_ui(ns)),
    bslib::nav_panel_hidden(
      "links",
      scrape_links_ui(ns("links"), breadcrumb = scrape_breadcrumb(ns("back_from_links"), "Links from Sitemaps"))
    ),
    bslib::nav_panel_hidden("articles", scrape_articles_ui(ns))
  )
}

scrape_server <- function(id, main_tab) {
  moduleServer(id, function(input, output, session) {
    show_page <- function(page) bslib::nav_select("page", page)

    observeEvent(input$open_links, show_page("links"))
    observeEvent(input$open_articles, show_page("articles"))
    observeEvent(input$back_from_links, show_page("choose"))
    observeEvent(input$back_from_articles, show_page("choose"))

    observeEvent(main_tab(), {
      if (identical(main_tab(), "scrape")) show_page("choose")
    }, ignoreInit = TRUE)

    scrape_links_server("links")
  })
}

scrape_breadcrumb <- function(back_id, current) {
  app_breadcrumb(
    actionLink(back_id, tagList(icon("arrow-left"), "Scrape")),
    current
  )
}

# The two boxes. Each is a real button, so it works with the keyboard too.
scrape_choice_card <- function(id, icon_name, step, title, text, meta) {
  actionButton(
    id, class = "nm-choice-card",
    label = tagList(
      tags$span(class = "nm-choice-icon", icon(icon_name)),
      tags$span(class = "nm-choice-step", step),
      tags$span(class = "nm-choice-title", title),
      tags$span(class = "nm-choice-text", text),
      tags$span(
        class = "nm-choice-meta",
        meta,
        tags$span(class = "nm-choice-cta", "Start ", icon("arrow-right"))
      )
    )
  )
}

scrape_choose_ui <- function(ns) {
  links <- app_link_collection_summary()
  collected <- if (is.na(links$last)) "No links collected yet" else
    paste("Links collected:", app_fmt_date(links$first), "–", app_fmt_date(links$last))

  app_page(
    app_page_header(
      "Scrape",
      "Two steps, each started on its own: first collect the article links an outlet lists in its sitemaps, then download and parse the articles behind those links."
    ),
    div(
      class = "nm-choice-grid",
      scrape_choice_card(
        ns("open_links"), "sitemap", "Step 1",
        "Scrape Links from Sitemaps",
        "Find every article URL the outlets publish in their XML sitemaps for a date range.",
        tags$span(collected)
      ),
      scrape_choice_card(
        ns("open_articles"), "newspaper", "Step 2",
        "Scrape Articles from Links",
        "Download and parse links that are collected but not scraped yet: text, headline, author, date and paywall flag.",
        tags$span("Links waiting: –")
      )
    )
  )
}

# Articles form: not designed yet. Lists what it will ask for (CLAUDE.md §2.1).
scrape_articles_ui <- function(ns) {
  app_page(
    app_page_header(
      "Scrape Articles from Links",
      "Download and parse collected links in chunks.",
      breadcrumb = scrape_breadcrumb(ns("back_from_articles"), "Articles from Links")
    ),
    app_placeholder(
      "newspaper",
      tags$strong("This form comes next."), tags$br(),
      "It will ask for:",
      tags$ul(
        tags$li("Outlets"),
        tags$li("How many links in total, and the chunk size"),
        tags$li("Aggressiveness level (1–5)"),
        tags$li("Which links: never attempted, retries, or both")
      )
    )
  )
}
