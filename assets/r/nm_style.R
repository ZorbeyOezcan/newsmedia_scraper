# ==============================================================================
# assets/r/nm_style.R: the visual style as R code (TODO APP-1)
# ==============================================================================
#
# Purpose:   The palette, ggplot2 theme and scales, plotly and leaflet helpers of
#            VISUAL_STYLING_GUIDE.md section 13.1, copied verbatim so every
#            chart (dashboard, reports) sources one versioned file instead of a
#            pasted copy. The guide stays the source of truth for the values:
#            change it there first, then copy the block here again.
#            The block's plotly and leaflet helpers are in nm_style_web.R, which
#            renv ignores (assets/r/.renvignore) until those packages are added
#            to the project (the geo analysis, TODO section 9).
# Inputs:    none. Outputs: nm_pal and the nm_* / theme_nm* / scale_*_nm_* functions.
# Side effects: none when sourced (defines objects only).
# Usage:     source(here::here("assets", "r", "nm_style.R"))
# ==============================================================================

# newsmedia visual style: palette, ggplot2 theme and scales, plotly and leaflet helpers.
# Source of truth: VISUAL_STYLING_GUIDE.md (values copied from the Shiny dashboard).
nm_pal <- list(
  navy          = "#012E40",  # page background (dark) / primary text (light)
  teal_dark     = "#004649",  # raised surfaces, reference entity on maps
  accent        = "#EE4000",  # the brand orange: single series, focus, headings
  accent_hover  = "#CC3700",
  accent_border = "#D43D07",
  white         = "#FFFFFF",
  grey_muted    = "#CCCCCC",
  grey_border   = "#404040",  # polygon borders on maps
  seq    = c("#FFDAB9", "#FF4500", "#8B2500"),  # dashboard choropleth ramp
  seq5   = c("#FFDAB9", "#FF9764", "#FF4500", "#C33501", "#8B2500"),
  seq7   = c("#FFDAB9", "#FFAE80", "#FF7F48", "#FF4500", "#D73A00", "#B02F01", "#8B2500"),
  div    = c("#005A5D", "#02A6AD", "#B3EEF1", "#FFFFFF", "#FFDAB9", "#FF4500", "#8B2500"),
  cat    = c(orange = "#EE4000", blue = "#2E8FD8", light_orange = "#FFA15C",
             deep_blue = "#2457A6", pale_blue = "#A6D4F2", burnt_orange = "#A33300"),
  status = c(success = "#2E8FD8", info = "#A6D4F2", warning = "#FFC08A",
             warning_strong = "#FF7A33", error = "#B02E00", neutral = "#738C96")
)

nm_mode <- function(mode = c("dark", "light")) {
  mode <- match.arg(mode)
  if (mode == "dark") {
    list(bg = "#012E40", ink = "#FFFFFF", ink2 = "#CCCCCC", grid = "#345866",
         axis = "#738C96", context = "#4D6D79", na = "#345866", gap = "#012E40")
  } else {
    list(bg = "#FFFFFF", ink = "#012E40", ink2 = "#4D6D79", grid = "#D9E0E2",
         axis = "#738C96", context = "#A6B6BC", na = "#A6B6BC", gap = "#FFFFFF")
  }
}

theme_nm <- function(mode = c("dark", "light"), base_size = 12, base_family = "") {
  m <- nm_mode(match.arg(mode))
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      plot.background    = ggplot2::element_rect(fill = m$bg, colour = NA),
      panel.background   = ggplot2::element_rect(fill = m$bg, colour = NA),
      text               = ggplot2::element_text(colour = m$ink),
      plot.title         = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.25),
                                                 margin = ggplot2::margin(b = 4)),
      plot.subtitle      = ggplot2::element_text(colour = m$ink2, margin = ggplot2::margin(b = 10)),
      plot.caption       = ggplot2::element_text(colour = m$ink2, size = ggplot2::rel(0.8), hjust = 0),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      axis.text          = ggplot2::element_text(colour = m$ink2, size = ggplot2::rel(0.9)),
      axis.title         = ggplot2::element_text(colour = m$ink2, size = ggplot2::rel(0.9)),
      axis.line.x        = ggplot2::element_line(colour = m$axis, linewidth = 0.4),
      axis.ticks         = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.minor   = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = m$grid, linewidth = 0.3),
      legend.position    = "top",
      legend.justification = "left",
      legend.title       = ggplot2::element_text(colour = m$ink2, size = ggplot2::rel(0.85)),
      legend.text        = ggplot2::element_text(colour = m$ink2, size = ggplot2::rel(0.85)),
      strip.text         = ggplot2::element_text(colour = m$ink, face = "bold", hjust = 0),
      plot.margin        = ggplot2::margin(12, 16, 12, 12)
    )
}

# Heatmap variant: no grid, no axis line (the tiles are the data).
theme_nm_heatmap <- function(mode = c("dark", "light"), ...) {
  theme_nm(mode, ...) +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.line.x = ggplot2::element_blank(),
                   legend.title.position = "top",
                   legend.key.width = grid::unit(1.5, "cm"),
                   legend.key.height = grid::unit(0.3, "cm"))
}

# Missing cells: slate fill (na.value) PLUS an x marker, because no grey stays
# distinguishable from every ramp step under colour-vision deficiency.
geom_nm_na_marker <- function(mapping = NULL, data, mode = c("dark", "light"), size = 1.4) {
  m <- nm_mode(match.arg(mode))
  ggplot2::geom_point(mapping = mapping, data = data, shape = 4, size = size,
                      colour = m$ink2, inherit.aes = TRUE)
}

# Counts / magnitude. Zero is white (dashboard rule), missing is slate grey.
# limits start at 0 so that white always means exactly zero.
scale_fill_nm_seq <- function(..., mode = c("dark", "light"), zero_white = TRUE,
                              limits = c(0, NA)) {
  m <- nm_mode(match.arg(mode))
  if (zero_white) {
    ggplot2::scale_fill_gradientn(colours = c(nm_pal$white, nm_pal$seq),
                                  values = c(0, 1e-6, 0.5, 1),
                                  limits = limits, na.value = m$na, ...)
  } else {
    ggplot2::scale_fill_gradientn(colours = nm_pal$seq, limits = limits,
                                  na.value = m$na, ...)
  }
}

# Signed deviations around a meaningful midpoint (0, expected value, ...).
scale_fill_nm_div <- function(..., midpoint = 0, mode = c("dark", "light")) {
  m <- nm_mode(match.arg(mode))
  ggplot2::scale_fill_gradientn(
    colours  = nm_pal$div,
    rescaler = function(x, to = c(0, 1), from = range(x, na.rm = TRUE)) {
      scales::rescale_mid(x, to = to, from = from, mid = midpoint)
    },
    na.value = m$na, ...)
}

# Identity. Pass a named vector to pin colours to entities, never to rank.
scale_colour_nm_cat <- function(..., values = unname(nm_pal$cat)) {
  ggplot2::scale_colour_manual(values = values, ...)
}
scale_fill_nm_cat <- function(..., values = unname(nm_pal$cat)) {
  ggplot2::scale_fill_manual(values = values, ...)
}

# Date ticks that thin out with the window (Zorbey 2026-12-12): the finest step of
# day, 2 days, week (Mondays), 2 weeks, month, 2 months, quarter, half year or year
# that gives at most max_labels ticks; then every n years. Day and week steps are
# labelled dd.mm.yy, month steps and longer tick on the 1st ("Jan 2025"), years "2025".
# Returns list(breaks = <Date>, labels = <character>).
nm_date_breaks <- function(from, to, max_labels = 16) {
  days <- seq(as.Date(from), as.Date(to), by = "day")
  month <- as.integer(format(days, "%m"))
  first_of <- function(months) days[format(days, "%d") == "01" & month %in% months]
  mondays <- days[format(days, "%u") == "1"]
  steps <- list(
    list(days, "day"), list(days[c(TRUE, FALSE)], "day"),
    list(mondays, "day"), list(mondays[c(TRUE, FALSE)], "day"),
    list(first_of(1:12), "month"), list(first_of(c(1, 3, 5, 7, 9, 11)), "month"),
    list(first_of(c(1, 4, 7, 10)), "month"), list(first_of(c(1, 7)), "month"),
    list(first_of(1), "year"))
  pick <- NULL
  for (s in steps) if (length(s[[1]]) >= 1 && length(s[[1]]) <= max_labels) { pick <- s; break }
  if (is.null(pick)) {                                    # decades: every n years
    years <- first_of(1)
    pick <- list(years[seq(1, length(years), by = ceiling(length(years) / max_labels))], "year")
  }
  b <- pick[[1]]
  labels <- switch(pick[[2]],
                   day   = format(b, "%d.%m.%y"),
                   month = paste(month.abb[as.integer(format(b, "%m"))], format(b, "%Y")),
                   year  = format(b, "%Y"))
  list(breaks = b, labels = labels)
}

# Date axis like the dashboard: labels rotated 45 degrees, ticks from nm_date_breaks()
# (fewer the longer the window). every = n gives the old fixed step instead: a tick
# every n days from the first date, dd.mm.yy.
scale_x_nm_date <- function(dates, every = NULL, max_labels = 16, ...) {
  dates <- sort(unique(as.Date(dates)))
  if (!is.null(every)) {
    return(ggplot2::scale_x_date(breaks = dates[seq(1, length(dates), by = every)], date_labels = "%d.%m.%y",
                                 guide = ggplot2::guide_axis(angle = 45), ...))
  }
  b <- nm_date_breaks(min(dates), max(dates), max_labels)
  ggplot2::scale_x_date(breaks = b$breaks, labels = b$labels, guide = ggplot2::guide_axis(angle = 45), ...)
}
