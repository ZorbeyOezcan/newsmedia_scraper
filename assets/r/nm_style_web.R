# ==============================================================================
# assets/r/nm_style_web.R: plotly and leaflet helpers of the visual style (APP-1)
# ==============================================================================
#
# Purpose:   The rest of VISUAL_STYLING_GUIDE.md section 13.1 (nm_plotly_layout,
#            nm_fill_counts, nm_highlight, nm_label_options), verbatim. Source it
#            after nm_style.R. Needs plotly / leaflet, which are not in renv.lock
#            yet: renv skips this file (assets/r/.renvignore) so renv::status()
#            stays clean. Remove the .renvignore entry once they are added.
# Side effects: none when sourced.
# Usage:     source(here::here("assets", "r", "nm_style.R")); source(here::here("assets", "r", "nm_style_web.R"))
# ==============================================================================

# plotly: the dashboard's chart layout.
nm_plotly_layout <- function(p, mode = c("dark", "light"), y_title = NULL) {
  mode <- match.arg(mode)
  m <- nm_mode(mode)
  grid_col <- if (mode == "dark") "rgba(255, 255, 255, 0.2)" else m$grid
  p |>
    plotly::layout(
      xaxis = list(title = "", showgrid = FALSE, color = m$ink,
                   tickangle = -45, tickfont = list(size = 12)),
      yaxis = list(title = list(text = y_title, font = list(size = 12), standoff = 25),
                   showgrid = TRUE, gridcolor = grid_col, color = m$ink),
      plot_bgcolor = "transparent", paper_bgcolor = "transparent",
      font = list(color = m$ink)) |>
    plotly::config(displayModeBar = FALSE)
}

# leaflet: choropleth fill (zero = white, NA = slate, reference entity = teal).
nm_fill_counts <- function(x, max_value = max(x, na.rm = TRUE), mode = c("dark", "light"),
                           reference = rep(FALSE, length(x))) {
  m <- nm_mode(match.arg(mode))
  pal <- leaflet::colorNumeric(nm_pal$seq, domain = c(0, max(max_value, 1)), na.color = m$na)
  out <- pal(x)
  out[!is.na(x) & x == 0] <- nm_pal$white
  out[reference] <- nm_pal$teal_dark
  out
}
nm_highlight <- function() {
  leaflet::highlightOptions(weight = 3, color = "#FFFFFF", dashArray = "",
                            fillOpacity = 0.9, bringToFront = TRUE)
}
nm_label_options <- function() {
  leaflet::labelOptions(style = list("font-weight" = "normal", padding = "3px 8px"),
                        textsize = "15px", direction = "auto")
}
