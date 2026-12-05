# Shared UI pieces of the dashboard: page frame, headings, status badges, tiles.
#
# Inputs: none (pure UI builders). Outputs: htmltools tags. Side effects: none.
# Visual rules: VISUAL_STYLING_GUIDE.md; every class used here is defined in
# assets/css/nm_dashboard.css. No colours in R code: classes only.

#' Stylesheets (from assets/) and the small client-side helper script (from app/www/).
app_dependencies <- function(project_root, app_dir) {
  list(
    htmltools::htmlDependency(
      name = "nm-styles", version = "0.1.0",
      src = c(file = file.path(project_root, "assets", "css")),
      stylesheet = c("nm_tokens.css", "nm_dashboard.css")
    ),
    htmltools::htmlDependency(
      name = "nm-dashboard-js", version = "0.1.0",
      src = c(file = file.path(app_dir, "www")),
      script = "dashboard.js"
    )
  )
}

#' Name of the app in the tab bar.
app_brand <- function() {
  tags$span(
    tags$span(class = "nm-brand-mark", icon("newspaper")),
    "Newsmedia Scraper"
  )
}

#' Thin strip under the tab bar: notes on the left, system state on the right
#' (database, VPN; later the progress of a running job).
app_status_bar <- function(note = NULL, status = NULL) {
  div(
    class = "nm-statusbar",
    div(class = "nm-statusbar-note", note),
    div(class = "nm-statusbar-status", status)
  )
}

#' Note shown while the dashboard is not connected to anything.
app_preview_note <- function() {
  tags$span(
    role = "note",
    icon("circle-info"),
    tags$strong("Design preview."),
    "No database is connected and buttons don't start any jobs yet."
  )
}

#' A page inside a tab: centred column with the guide's padding.
app_page <- function(..., wide = FALSE) {
  div(class = paste("nm-page", if (wide) "nm-page--wide"), ...)
}

#' Page title (H2 chapter style) with an optional lead paragraph and breadcrumb.
app_page_header <- function(title, lead = NULL, breadcrumb = NULL) {
  tagList(
    breadcrumb,
    tags$h2(class = "nm-page-title", title),
    if (!is.null(lead)) tags$p(class = "nm-page-lead", lead)
  )
}

#' Breadcrumb "Parent > Current"; `parent_link` is an actionLink that goes back.
app_breadcrumb <- function(parent_link, current) {
  tags$nav(
    class = "nm-breadcrumb", `aria-label` = "Breadcrumb",
    parent_link,
    tags$span(class = "nm-breadcrumb-sep", icon("chevron-right")),
    tags$span(class = "nm-breadcrumb-current", current)
  )
}

#' Numbered panel of a form ("1 Date Range").
app_form_section <- function(number, title, ..., aside = NULL) {
  tags$section(
    class = "nm-section",
    div(
      class = "nm-section-head",
      tags$span(class = "nm-section-number", number),
      tags$h3(class = "nm-section-title", title),
      if (!is.null(aside)) tags$span(class = "nm-section-aside", aside)
    ),
    ...
  )
}

# Status states of VISUAL_STYLING_GUIDE.md §6; each has its own icon so colour is
# never the only signal.
app_status_icons <- c(
  success        = "circle-check",
  info           = "circle-info",
  warning        = "triangle-exclamation",
  warning_strong = "circle-exclamation",
  error          = "circle-xmark",
  neutral        = "circle"
)

app_status_class <- function(state) {
  state <- match.arg(state, names(app_status_icons))
  gsub("_", "-", state, fixed = TRUE)
}

#' Status badge: icon in the status colour plus a label in the normal text colour.
app_status_badge <- function(state, label, detail = NULL) {
  tags$span(
    class = paste0("nm-status nm-status--", app_status_class(state)),
    tags$span(class = "nm-status-icon", icon(app_status_icons[[state]])),
    tags$span(class = "nm-status-label", label),
    if (!is.null(detail)) tags$span(class = "nm-status-detail", detail)
  )
}

#' Connection indicators for the right end of the tab bar.
#' `status` comes from app_system_status() (app/data_access.R).
app_system_status_ui <- function(status) {
  div(
    class = "nm-system-status",
    app_status_badge(status$database$state, status$database$label),
    app_status_badge(status$vpn$state, status$vpn$label)
  )
}

#' One row of a check list: icon, bold label, secondary detail.
app_check_item <- function(state, label, detail) {
  tags$li(
    class = paste0("nm-check nm-check--", app_status_class(state)),
    tags$span(class = "nm-check-icon", icon(app_status_icons[[state]])),
    tags$span(class = "nm-check-label", label),
    tags$span(class = "nm-check-detail", detail)
  )
}

#' Key-figure tile.
app_stat_tile <- function(label, value, note = NULL) {
  div(
    class = "nm-tile",
    div(class = "nm-tile-label", label),
    div(class = "nm-tile-value", value),
    if (!is.null(note)) div(class = "nm-tile-note", note)
  )
}

#' Dashed box for a part of the dashboard that is not built yet.
app_placeholder <- function(icon_name, ...) {
  div(class = "nm-placeholder", icon(icon_name), ...)
}

#' A whole tab that is not built yet: title, what it will show, placeholder box.
app_placeholder_tab <- function(title, lead, icon_name) {
  app_page(
    app_page_header(title, lead),
    app_placeholder(icon_name, tags$strong("Not built yet."), tags$br(),
                    "This tab comes after the scraping tabs.")
  )
}

#' Date in the ISO form used in tables and text (guide §9).
app_fmt_date <- function(x) format(as.Date(x), "%Y-%m-%d")

#' Integer with comma as thousands separator (guide §9).
app_fmt_int <- function(x) formatC(x, format = "d", big.mark = ",")
