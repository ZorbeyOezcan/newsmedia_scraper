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

#' Running jobs for the left side of the status strip (from app_running_runs()).
#' Each chip is a button that opens the run's live progress (APP-8; app/www/dashboard.js
#' sends its run id as input$open_run, app/run_progress.R shows the dialog).
app_running_jobs_ui <- function(runs) {
  if (is.null(runs) || !nrow(runs)) {
    return(tags$span(class = "nm-run-none", icon("circle"), "No job running"))
  }
  tagList(lapply(seq_len(nrow(runs)), function(i) {
    r <- runs[i, ]
    s <- app_run_summary(r$progress)
    health <- app_run_health(r)
    tags$button(type = "button", class = "nm-run-chip", `data-run-id` = r$run_id,
                title = if (is.null(health)) "Show the live progress of this run" else health$detail,
                if (is.null(health)) tags$span(class = "nm-run-pulse", `aria-hidden` = "true")
                else tags$span(class = "nm-status nm-status--warning-strong", tags$span(class = "nm-status-icon", icon(app_status_icons[["warning_strong"]]))),
                tags$strong(sprintf("%s run %s", app_fmt_kind(r$kind), r$run_id)),
                tags$span(s$text),
                tags$span(class = "nm-run-beat", if (is.null(health)) paste("heartbeat", app_fmt_ago(r$heartbeat_at)) else health$label),
                tags$span(class = "nm-run-open", `aria-hidden` = "true", icon("chevron-right")))
  }))
}

#' What a running run has done so far, from its progress JSON (status strip and database box).
#'
#' Articles runs count links (done of total), links runs newspapers (finished of all, APP-8),
#' older links runs sitemaps; other jobs give only their requests.
#' @param progress ops.runs.progress as JSON text (NA or NULL: nothing yet)
#' @return list(done, total (both NA when the run gives no total), unit, text, phase)
app_run_summary <- function(progress) {
  p <- app_parse_json(progress) %||% list()
  out <- function(done, total, unit, text) list(done = done, total = total, unit = unit, text = text, phase = p$phase)
  if (!is.null(p$total)) {
    done <- p$done %||% 0
    return(out(done, p$total, "links", sprintf("%s of %s links", app_fmt_int(done), app_fmt_int(p$total))))
  }
  if (is.data.frame(p$outlets) && nrow(p$outlets)) {
    done <- sum(p$outlets$state %in% app_links_final_states())
    return(out(done, nrow(p$outlets), "newspapers",
               sprintf("%s of %s newspapers done", app_fmt_int(done), app_fmt_int(nrow(p$outlets)))))
  }
  if (!is.null(p$crawls)) {
    done <- p$crawls_done %||% 0
    return(out(done, p$crawls, "sitemaps", sprintf("%s of %s sitemaps", app_fmt_int(done), app_fmt_int(p$crawls))))
  }
  if (!is.null(p$requests)) return(out(NA, NA, "requests", sprintf("%s requests", app_fmt_int(p$requests))))
  out(NA, NA, NA_character_, "starting")
}

#' Whether a running run looks dead: its process is gone (runs of this Mac) or it has sent
#' no heartbeat for 30 minutes (app_running_runs()).
#' @param run one row of app_running_runs()
#' @return NULL when it looks fine, else list(label, detail)
app_run_health <- function(run) {
  if (isFALSE(run$alive)) {
    return(list(label = "process gone",
                detail = paste("Its process has ended without finishing the run (crashed or stopped).",
                               "The next job start marks it crashed and releases its links.")))
  }
  if (isTRUE(run$stalled)) {
    return(list(label = paste("no heartbeat since", app_fmt_ago(run$heartbeat_at)),
                detail = "No heartbeat for 30 minutes or more: it may have crashed, or the Mac slept."))
  }
  NULL
}

#' The database box in the bottom-left corner (APP-13): what the dashboard is reading from the
#' database right now (app/www/dashboard.js fills the first two lines from the messages
#' app_query() sends; the orange newspaper spins while a query runs), and the runs that are
#' running, with a progress bar where the run gives a total (`runs` = a uiOutput filled by
#' app_db_box_runs_ui()). The logo is a button that folds the box to the logo alone.
app_db_box <- function(runs) {
  tags$aside(
    class = "nm-dbbox", id = "nm-dbbox", `aria-label` = "Database activity",
    div(class = "nm-dbbox-head",
        tags$button(type = "button", class = "nm-dbbox-logo", `aria-expanded` = "true", `aria-controls` = "nm-dbbox-body",
                    title = "Fold or unfold the database box", icon("newspaper")),
        div(class = "nm-dbbox-now",                      # no aria-live: it changes with every query
            tags$span(class = "nm-dbbox-now-text", "Database idle"),
            tags$span(class = "nm-dbbox-elapsed"))),
    div(class = "nm-dbbox-body", id = "nm-dbbox-body",
        div(class = "nm-dbbox-last", "No query yet in this window."),
        div(class = "nm-dbbox-runs", runs))
  )
}

#' The runs part of the database box: one row per running run (kind, id, phase, a small
#' progress bar when the run gives a total, heartbeat), or a quiet "No run active". Each row
#' opens the run's live progress like the status-strip chip.
#' @param runs app_running_runs()
app_db_box_runs_ui <- function(runs) {
  if (is.null(runs) || !nrow(runs)) {
    return(div(class = "nm-dbbox-run nm-dbbox-run--none", icon("circle"), "No scrape run active"))
  }
  tagList(lapply(seq_len(nrow(runs)), function(i) {
    r <- runs[i, ]
    s <- app_run_summary(r$progress)
    health <- app_run_health(r)
    pass <- app_parse_json(r$parameters)$pass
    phase <- if (identical(r$kind, "links")) app_links_phase_label(s$phase) else NULL
    if (identical(phase, "Running")) phase <- NULL
    name <- sprintf("%s run %s", app_fmt_kind(r$kind), app_fmt_id(r$run_id))
    if (isTRUE(pass %in% c("retry", "wayback"))) name <- paste0(name, if (pass == "retry") " (retry pass)" else " (Wayback pass)")
    tags$button(
      type = "button", class = "nm-dbbox-run", `data-run-id` = r$run_id,
      title = paste(c(if (length(r$label) && !is.na(r$label)) r$label, if (!is.null(health)) health$detail,
                      "Click for the live progress."), collapse = "\n"),
      div(class = "nm-dbbox-run-head",
          if (is.null(health)) tags$span(class = "nm-run-pulse", `aria-hidden` = "true")
          else tags$span(class = "nm-status nm-status--warning-strong", tags$span(class = "nm-status-icon", icon(app_status_icons[["warning_strong"]]))),
          tags$strong(name),
          tags$span(class = "nm-dbbox-beat", if (is.null(health)) app_fmt_ago(r$heartbeat_at) else health$label)),
      if (!is.null(phase)) div(class = "nm-dbbox-phase", phase),
      if (!is.na(s$total)) app_progress_bar(s$done, s$total, label = sprintf("%s of %s %s", app_fmt_int(s$done), app_fmt_int(s$total), s$unit))
      else div(class = "nm-dbbox-phase", s$text)
    )
  }))
}

#' Per-outlet states of a links run that count as finished (pipeline/1_links/progress.R).
app_links_final_states <- function() c("done", "done_errors", "failed", "skipped", "incomplete", "unverified")

#' Progress bar with its numbers as text (guide §6: a status colour never stands alone).
#'
#' @param done,total counts; `failed` is the part of `done` that failed, shown as its own
#'   segment after the successful part
#' @param label text next to the bar (default "done of total", plus the failures)
app_progress_bar <- function(done, total, failed = 0, label = NULL) {
  total <- max(as.numeric(total), 0, na.rm = TRUE)
  done <- min(max(as.numeric(done), 0, na.rm = TRUE), total)
  failed <- min(max(as.numeric(failed), 0, na.rm = TRUE), done)
  width <- function(x) sprintf("width: %.1f%%", if (total > 0) 100 * x / total else 0)
  label <- label %||% paste0(app_fmt_int(done), " of ", app_fmt_int(total),
                             if (failed > 0) paste0(" · ", app_fmt_int(failed), " failed"))
  div(
    class = "nm-progress",
    div(class = "nm-progress-track", role = "progressbar", `aria-valuemin` = 0, `aria-valuemax` = total,
        `aria-valuenow` = done, `aria-valuetext` = label,
        tags$span(class = "nm-progress-fill", style = width(done - failed)),
        if (failed > 0) tags$span(class = "nm-progress-fill nm-progress-fill--error", style = width(failed))),
    tags$span(class = "nm-progress-text", label)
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

#' A panel with a title (a form section without a number), for overview and analytics pages.
app_panel <- function(title, ..., aside = NULL, lead = NULL) {
  tags$section(
    class = "nm-section nm-panel",
    div(class = "nm-section-head",
        tags$h3(class = "nm-section-title", title),
        if (!is.null(aside)) tags$span(class = "nm-section-aside", aside)),
    if (!is.null(lead)) tags$p(class = "nm-panel-lead", lead),
    ...
  )
}

#' A table in the guide's style (§11): numbers right-aligned with tabular figures,
#' NA shown as an en dash. Cells may be tags (badges, links).
#' @param cols named character vector: data column -> header label
#' @param numeric columns formatted as integers with thousands separators
#' @param wrap columns of running text that wrap instead of widening the table
app_table <- function(df, cols, numeric = character(), percent = character(), empty = "Nothing to show.", wrap = character()) {
  if (is.null(df) || !nrow(df)) return(tags$p(class = "nm-empty", empty))
  col_class <- function(k) if (k %in% c(numeric, percent)) "nm-num-col" else if (k %in% wrap) "nm-text-col"
  head <- tags$tr(lapply(names(cols), function(k) {
    tags$th(class = col_class(k), cols[[k]])
  }))
  cell <- function(k, v) {
    if (inherits(v, c("shiny.tag", "shiny.tag.list"))) return(tags$td(class = col_class(k), v))
    v1 <- if (is.list(v)) v[[1]] else v
    txt <- if (length(v1) == 0 || (length(v1) == 1 && is.na(v1))) "–"
           else if (k %in% numeric) app_fmt_int(round(as.numeric(v1)))
           else if (k %in% percent) sprintf("%.1f%%", 100 * as.numeric(v1))
           else as.character(v1)
    tags$td(class = col_class(k), txt)
  }
  rows <- lapply(seq_len(nrow(df)), function(i) {
    tags$tr(lapply(names(cols), function(k) cell(k, if (is.list(df[[k]])) df[[k]][[i]] else df[[k]][i])))
  })
  div(class = "nm-table-wrap", tags$table(class = "nm-table", tags$thead(head), tags$tbody(rows)))
}

#' Status badge of a run's status (done, running, failed, crashed, cancelled, queued).
app_run_status_badge <- function(status) {
  state <- switch(status, done = "success", running = "info", failed = "error", crashed = "error",
                  cancelled = "neutral", queued = "neutral", "neutral")
  app_status_badge(state, status)
}

#' Segmented choice (radio pills, guide §11).
app_pills <- function(id, choices, selected = choices[[1]], label = NULL) {
  div(class = "nm-pills", radioButtons(id, label, choices = choices, selected = selected, inline = TRUE))
}

#' One alert row: severity badge, message, when.
app_alert_item <- function(severity, message, when, rule) {
  state <- switch(severity, error = "error", warning = "warning", info = "info", "neutral")
  tags$li(
    class = paste0("nm-check nm-alert nm-check--", app_status_class(state)),
    tags$span(class = "nm-check-icon", icon(app_status_icons[[state]])),
    tags$span(class = "nm-check-label", message),
    tags$span(class = "nm-check-detail", sprintf("%s · %s · %s", tools::toTitleCase(severity), gsub("_", " ", rule), when))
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

#' Domains in alphabetical order (Zorbey 2026-12-12: every overview lists the domains
#' alphabetically). Byte order, like the database's ORDER BY domain (C.UTF-8): the same
#' order on every page and in every locale ("n-tv.de" before "news.de").
app_sort_domains <- function(domains) domains[app_domain_order(domains)]

#' The row order that puts a domain column in alphabetical order (see app_sort_domains()).
app_domain_order <- function(domains) order(tolower(domains), method = "radix")

#' Date in the ISO form used in tables and text (guide §9).
app_fmt_date <- function(x) format(as.Date(x), "%Y-%m-%d")

#' A run kind as a label: "parser_check" -> "Parser check".
app_fmt_kind <- function(kind) {
  k <- gsub("_", " ", kind)
  paste0(toupper(substr(k, 1, 1)), substr(k, 2, nchar(k)))
}

#' Integer with comma as thousands separator (guide §9).
app_fmt_int <- function(x) formatC(x, format = "d", big.mark = ",")
