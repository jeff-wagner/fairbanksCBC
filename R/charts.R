# ---------------------------------------------------------------------------
# One look for every figure in the app. Each figure ends with chart_style(),
# which sets the title, fonts, legend, toolbar and image name. What is measured
# goes in the subtitle, so the axes need no titles of their own.
# ---------------------------------------------------------------------------

# Blue to go with the app's header, then colors that stay apart for people with
# color blindness. Species in a comparison take them in this order.
SERIES_COLORS <- c("#2f7fb0", "#e8632b", "#1a9c7b", "#d99a00")
UP_COLOR <- SERIES_COLORS[1]
DOWN_COLOR <- "#d9483b"
MUTED_COLOR <- "#c2c2c2"

# Map colors for change per decade, by the log2 of the ratio: from a quarter as
# many (-2) through no change to four times as many (2). The scale is the same
# for every species, so maps can be compared. Larger changes get the end color.
TREND_RAMP <- c("#8e1f1a", DOWN_COLOR, "#f1f1f1", UP_COLOR, "#174a6b")

# An axis in the shared style. `...` adds to it or replaces parts of it
chart_axis <- function(...) {
  utils::modifyList(
    list(
      title = "", gridcolor = "#ebebeb", zerolinecolor = "#b5b5b5",
      automargin = TRUE, tickfont = list(size = 12, color = "#666666")
    ),
    list(...)
  )
}

# Vertical axis from zero, with room for whole markers at 0 and at the top
value_axis <- function(values, ...) {
  top <- max(values, 0, na.rm = TRUE)
  chart_axis(range = c(-0.04, 1.08) * if (top > 0) top else 1, ...)
}

# Horizontal axis for counts by year
year_axis <- function(...) {
  chart_axis(showgrid = FALSE, zeroline = FALSE, ...)
}

# `legend` is "none", "top" or "bottom". Yearly graphs have theirs at the bottom,
# where long lists have room on phones; tall charts have it at the top.
# `margin` replaces parts of the default margins, in pixels.
# The toolbar always shows, so people can find the "download as image" button.
chart_style <- function(p, title, subtitle, filename, legend = "none",
                        margin = list()) {
  p %>%
    plotly::layout(
      title = list(
        text = paste0(
          "<b>", title, "</b><br><span style='font-size:13px;color:#666666'>",
          subtitle, "</span>"
        ),
        font = list(size = 16, color = "#333333"),
        x = 0, xref = "container", xanchor = "left",
        y = 1, yref = "container", yanchor = "top",
        pad = list(t = 24, l = 16)
      ),
      font = list(
        family = "Inter, Arial, sans-serif", size = 12, color = "#444444"
      ),
      margin = utils::modifyList(
        list(t = if (legend == "top") 100 else 78, r = 20, b = 35, l = 45),
        margin
      ),
      showlegend = legend != "none",
      legend = list(
        orientation = "h", x = 0,
        y = if (legend == "top") 1.01 else -0.12,
        yanchor = if (legend == "top") "bottom" else "top",
        font = list(size = 12)
      ),
      hoverlabel = list(font = list(family = "Inter, Arial, sans-serif", size = 13)),
      paper_bgcolor = "#ffffff",
      plot_bgcolor = "#ffffff"
    ) %>%
    plotly::config(
      displaylogo = FALSE,
      displayModeBar = TRUE,
      modeBarButtonsToRemove = c(
        "select2d", "lasso2d", "autoScale2d", "zoomIn2d", "zoomOut2d",
        "zoom2d", "pan2d",
        "hoverClosestCartesian", "hoverCompareCartesian", "toggleSpikelines"
      ),
      toImageButtonOptions = list(
        format = "png",
        filename = file_slug(filename),
        scale = 2
      )
    )
}

# One line of yearly values. Years with no value leave a gap
add_years <- function(p, year, value, name, color, digits = 0, ...) {
  plotly::add_trace(
    p, x = year, y = value, type = "scatter", mode = "lines+markers",
    name = name, line = list(color = color, width = 2),
    marker = list(color = color, size = 6),
    hovertemplate = paste0("%{y:,.", digits, "f}"), ...
  )
}

# Marks at 0 for years that need explaining. Skipped when there are none,
# because an empty trace would add a stray point at year 0.
mark_years <- function(p, year, name, color, symbol = "circle") {
  if (!length(year)) {
    return(p)
  }
  plotly::add_trace(
    p, x = year, y = rep(0, length(year)), type = "scatter", mode = "markers",
    name = name, marker = list(color = color, size = 8, symbol = symbol),
    hovertemplate = "\u2713"
  )
}

# Dashed trend line with its 95% band. `trend` comes from species_trend()
add_trend <- function(p, trend) {
  if (is.null(trend)) {
    return(p)
  }
  p %>%
    # A shape rather than add_ribbons(), which leaves a blank line in the hover box
    plotly::layout(
      shapes = list(list(
        type = "path", layer = "below", line = list(width = 0),
        fillcolor = "rgba(0,0,0,0.07)", xref = "x", yref = "y",
        path = paste0(
          "M", paste(
            c(trend$line$Year, rev(trend$line$Year)),
            c(trend$line$Low, rev(trend$line$High)),
            sep = ",", collapse = " L"
          ), " Z"
        )
      ))
    ) %>%
    plotly::add_trace(
      data = trend$line, x = ~Year, y = ~Fit, type = "scatter", mode = "lines",
      line = list(color = "#333333", width = 2, dash = "dash"),
      name = "Trend", hovertemplate = "%{y:,.2f}", inherit = FALSE
    )
}

# Yearly graph for one species. `data` has Species, Year, Count and Value, where
# Value is NA in years without field hours. `parts` are the names redpolls were
# reported under; they start hidden, and a click on the legend shows them.
species_chart <- function(data, species, measure, trend = NULL, parts = NULL) {
  main <- data[data$Species == species, ]
  digits <- if (measure == "Birds counted") 0 else 2
  p <- plotly::plot_ly() %>%
    add_trend(trend) %>%
    add_years(main$Year, main$Value, species, UP_COLOR, digits)
  for (i in seq_along(parts)) {
    d <- data[data$Species == parts[i], ]
    p <- add_years(
      p, d$Year, d$Value, parts[i], SERIES_COLORS[i + 1], digits,
      visible = "legendonly"
    )
  }
  count_week <- main$Year[main$Count %in% -1]
  missing <- main$Year[is.na(main$Value)]
  explain <- length(c(trend, parts, count_week, missing)) > 0
  p %>%
    mark_years(count_week, "Count week only", DOWN_COLOR) %>%
    mark_years(missing, "No field hours", "#8a8a8a", "circle-open") %>%
    plotly::layout(
      hovermode = "x unified",
      xaxis = year_axis(),
      yaxis = value_axis(main$Value)
    ) %>%
    chart_style(
      species, paste(measure, "each year"), paste("fairbanks-cbc", species),
      legend = if (explain) "bottom" else "none"
    )
}

# Yearly graph for one measure of search effort
effort_chart <- function(data, label) {
  whole <- all(data$Value == round(data$Value), na.rm = TRUE)
  p <- plotly::plot_ly() %>%
    add_years(data$Year, data$Value, label, UP_COLOR, if (whole) 0 else 1) %>%
    mark_years(
      data$Year[is.na(data$Value)], "Not recorded", "#8a8a8a", "circle-open"
    )
  p %>%
    plotly::layout(
      hovermode = "x unified",
      xaxis = year_axis(),
      yaxis = value_axis(data$Value)
    ) %>%
    chart_style(
      label, "Search effort each year", paste("fairbanks-cbc", label),
      legend = if (anyNA(data$Value)) "bottom" else "none"
    )
}
