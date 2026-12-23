# Small pieces of UI and chart styling shared by the tabs

# Fixed colour order for species in multi-species charts
SERIES_COLORS <- c("#257de0", "#f47230", "#00b894", "#f2a600")
UP_COLOR <- "#257de0"
DOWN_COLOR <- "#ec4647"
MUTED_COLOR <- "#c2c2c2"

# Map colors for change per decade, by the log2 of the ratio: from a quarter as
# many (-2) through no change to four times as many (2). The scale is the same
# for every species, so maps can be compared. Larger changes get the end color.
TREND_RAMP <- c("#9c1c1f", DOWN_COLOR, "#f1f1f1", UP_COLOR, "#0f4587")

format_number <- function(x, digits = 0) {
  ifelse(
    is.na(x),
    "\u2013",
    formatC(x, format = "f", digits = digits, big.mark = ",")
  )
}

# Always show the toolbar so people can find the "download as image" button
chart_tools <- function(p, filename) {
  plotly::config(
    p,
    displaylogo = FALSE,
    displayModeBar = TRUE,
    modeBarButtonsToRemove = c(
      "select2d", "lasso2d", "autoScale2d", "zoomIn2d", "zoomOut2d",
      "hoverClosestCartesian", "hoverCompareCartesian", "toggleSpikelines"
    ),
    toImageButtonOptions = list(
      format = "png",
      filename = file_slug(filename),
      scale = 2
    )
  )
}

# Open circles at 0 for years whose rate is unknown. Skipped when there are no
# such years, because an empty trace would add a stray point at year 0.
mark_missing_effort <- function(p, missing) {
  if (!nrow(missing)) {
    return(p)
  }
  plotly::add_trace(
    p,
    data = missing,
    x = ~Year,
    y = 0,
    type = "scatter",
    mode = "markers",
    marker = list(size = 8, color = "black", symbol = "circle-open"),
    hovertext = "No effort data",
    hoverinfo = "x+text",
    name = "No effort data"
  )
}

# Trend lines on the species graphs start here at the earliest
TREND_START <- 1995

# Dashed trend line with its 95% band. `trend` comes from species_trend()
add_trend <- function(p, trend) {
  if (is.null(trend)) {
    return(p)
  }
  p %>%
    plotly::add_ribbons(
      data = trend$line, x = ~Year, ymin = ~Low, ymax = ~High,
      fillcolor = "rgba(0,0,0,0.08)", line = list(width = 0),
      name = "Trend range", hoverinfo = "skip", showlegend = FALSE,
      inherit = FALSE
    ) %>%
    plotly::add_trace(
      data = trend$line, x = ~Year, y = ~Fit, type = "scatter", mode = "lines",
      line = list(color = "#333333", width = 2, dash = "dash"),
      name = "Trend", hoverinfo = "skip", inherit = FALSE
    )
}

# The trend in words, below the graph
trend_note <- function(trend, field_only) {
  if (is.null(trend)) {
    return(tags$p("No trend is shown because this species was found in fewer than 10 of these counts."))
  }
  years <- paste(range(trend$line$Year), collapse = "\u2013")
  range_words <- paste(ratio_words(trend$low), "to", ratio_words(trend$high))
  direction <- trend_direction(trend$low, trend$high)
  tagList(
    tags$p(
      tags$strong(paste0("Trend, ", years, ": ")),
      if (direction == "Unclear") {
        paste0("no clear change. The best estimate is ", ratio_words(trend$ratio), " per decade, but anything from ", range_words, " is plausible.")
      } else {
        paste0(tolower(direction), ", ", ratio_words(trend$ratio), " per decade (plausible range: ", range_words, ").")
      }
    ),
    tags$p(
      class = "cbc-note",
      "Dashed line: average trend. Shading: 95% confidence interval.",
      if (!field_only) "Includes birds at feeders, so more feeder watchers can look like an increase."
    )
  )
}

file_slug <- function(x) {
  gsub("(^-|-$)", "", gsub("[^a-z0-9]+", "-", tolower(x)))
}

# CSV download; `name` and `data` are functions so they can be reactive
csv_download <- function(name, data) {
  shiny::downloadHandler(
    filename = function() paste0("fairbanks-cbc-", file_slug(name()), ".csv"),
    content = function(file) {
      utils::write.csv(data(), file, row.names = FALSE, na = "")
    }
  )
}

# Details below a chart, closed until clicked. Each item becomes a bullet.
more_info <- function(title, ...) {
  tags$details(
    class = "cbc-note",
    tags$summary(title),
    tags$ul(lapply(list(...), tags$li))
  )
}

panel_box <- function(title, ..., width = 6) {
  shinydashboard::box(
    title = title,
    width = width,
    solidHeader = FALSE,
    status = "primary",
    ...
  )
}

# Plain HTML table from a data frame, or a message when there are no rows
simple_table <- function(data, empty) {
  if (!nrow(data)) {
    return(tags$p(class = "cbc-note", empty))
  }
  tags$table(
    class = "table table-condensed cbc-table",
    tags$thead(tags$tr(lapply(names(data), function(n) tags$th(n)))),
    tags$tbody(lapply(seq_len(nrow(data)), function(i) {
      tags$tr(lapply(data, function(col) tags$td(as.character(col[[i]]))))
    }))
  )
}
