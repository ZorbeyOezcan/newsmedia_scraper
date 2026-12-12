# Scrape tab: choose what to collect, then fill in that job's form.
#
# Pages in one tab, switched without a reload:
#   "choose"        two big boxes: collect links / articles from links
#   "links_choose"  two big boxes (WB-4, Zorbey 2026-12-12): links from the live sitemaps /
#                   backfill from the Wayback Machine (its own run, only where needed, WB-1)
#   "links"         form for a links job        (app/tabs/scrape_links.R)
#   "wayback"       form for a Wayback run      (app/tabs/scrape_wayback.R)
#   "articles"      form for an articles job    (app/tabs/scrape_articles.R)
# Opening the Scrape tab always shows "choose" (Zorbey, 2026-12-05); the forms keep
# what was entered.

scrape_ui <- function(id) {
  ns <- NS(id)
  bslib::navset_hidden(
    id = ns("page"),
    bslib::nav_panel_hidden("choose", scrape_choose_ui(ns)),
    bslib::nav_panel_hidden("links_choose", scrape_links_choose_ui(ns)),
    bslib::nav_panel_hidden(
      "links",
      scrape_links_ui(ns("links"), breadcrumb = scrape_breadcrumb(ns("back_from_links"), "Links from Sitemaps", parent = "Links"))
    ),
    bslib::nav_panel_hidden(
      "wayback",
      scrape_wayback_ui(ns("wayback"), breadcrumb = scrape_breadcrumb(ns("back_from_wayback"), "Backfill from the Wayback Machine",
                                                                      parent = "Links"))
    ),
    bslib::nav_panel_hidden(
      "articles",
      scrape_articles_ui(ns("articles"), breadcrumb = scrape_breadcrumb(ns("back_from_articles"), "Articles from Links"))
    )
  )
}

scrape_server <- function(id, main_tab) {
  moduleServer(id, function(input, output, session) {
    show_page <- function(page) bslib::nav_select("page", page)

    observeEvent(input$open_links, show_page("links_choose"))
    observeEvent(input$open_sitemaps, show_page("links"))
    observeEvent(input$open_wayback, show_page("wayback"))
    observeEvent(input$open_articles, show_page("articles"))
    observeEvent(input$back_from_links_choose, show_page("choose"))
    observeEvent(input$back_from_links, show_page("links_choose"))
    observeEvent(input$back_from_wayback, show_page("links_choose"))
    observeEvent(input$back_from_articles, show_page("choose"))

    observeEvent(main_tab(), {
      if (identical(main_tab(), "scrape")) show_page("choose")
    }, ignoreInit = TRUE)

    scrape_links_server("links")
    scrape_wayback_server("wayback")
    scrape_articles_server("articles")
  })
}

#' "Scrape > current", or "Links > current" for the two links forms (the link goes back one page)
scrape_breadcrumb <- function(back_id, current, parent = "Scrape") {
  app_breadcrumb(
    actionLink(back_id, tagList(icon("arrow-left"), parent)),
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
  fig <- app_overview_figures()
  waiting <- if (is.null(fig)) "Links waiting: –" else paste("Links waiting:", app_fmt_int(fig$links_open))

  app_page(
    app_page_header(
      "Scrape",
      "Two steps, each started on its own: first collect the article links an outlet lists in its sitemaps, then download and parse the articles behind those links."
    ),
    div(
      class = "nm-choice-grid",
      scrape_choice_card(
        ns("open_links"), "sitemap", "Step 1",
        "Collect Links",
        "Find every article URL the outlets publish in their XML sitemaps for a date range, and look up in the Wayback Machine what the sitemaps no longer list.",
        tags$span(collected)
      ),
      scrape_choice_card(
        ns("open_articles"), "newspaper", "Step 2",
        "Scrape Articles from Links",
        "Download and parse links that are collected but not scraped yet: text, headline, author, date and paywall flag.",
        tags$span(waiting)
      )
    )
  )
}

#' The two ways to collect links (WB-4): the live sitemaps (the usual run, quick) and the Wayback
#' Machine (its own run, only where the completeness check requires it, WB-1).
scrape_links_choose_ui <- function(ns) {
  open <- app_wayback_open_windows()
  due <- if (is.null(open)) NA else sum(open$due)
  wayback_meta <- if (is.na(due)) "Wayback lookups: –" else if (due == 0) "No Wayback run due"
                  else sprintf("A Wayback run is due for %s outlet-window%s", app_fmt_int(due), if (due == 1) "" else "s")
  links <- app_link_collection_summary()
  collected <- if (is.na(links$last)) "No links collected yet" else
    paste("Links collected:", app_fmt_date(links$first), "–", app_fmt_date(links$last))
  app_page(
    app_page_header(
      "Collect Links",
      "A sitemap run reads the outlets' live sitemaps: quick, for every new window. The Wayback Machine is a separate run, only where the completeness check of a sitemap run asks for it (a sitemap that does not reach back, too few links, or a window crawled long after it ended).",
      breadcrumb = scrape_breadcrumb(ns("back_from_links_choose"), "Collect Links")
    ),
    div(
      class = "nm-choice-grid",
      scrape_choice_card(
        ns("open_sitemaps"), "sitemap", "Usual",
        "Scrape from Sitemaps",
        "Collect every article URL the selected outlets list in their live sitemaps for a date range.",
        tags$span(collected)
      ),
      scrape_choice_card(
        ns("open_wayback"), "clock-rotate-left", "When needed",
        "Backfill from the Wayback Machine",
        "Read archived versions of the sitemap files a finished sitemap run could not see: older index pages, files that moved out of the window.",
        tags$span(wayback_meta)
      )
    )
  )
}
