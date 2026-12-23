# Small pieces of UI shared by the tabs. Chart styling is in charts.R

format_number <- function(x, digits = 0) {
  ifelse(
    is.na(x),
    "\u2013",
    formatC(x, format = "f", digits = digits, big.mark = ",")
  )
}

# Trend lines on the species graphs start here at the earliest
TREND_START <- 1995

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
