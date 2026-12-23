# Small pieces of UI and chart styling shared by the tabs

# Fixed colour order for species in multi-species charts
SERIES_COLORS <- c("#257de0", "#f47230", "#00b894", "#f2a600")
UP_COLOR <- "#257de0"
DOWN_COLOR <- "#ec4647"
MUTED_COLOR <- "#c2c2c2"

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
