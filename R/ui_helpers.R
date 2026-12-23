# Small pieces of UI shared by the tabs. Chart styling is in charts.R

format_number <- function(x, digits = 0) {
  ifelse(
    is.na(x),
    "\u2013",
    formatC(x, format = "f", digits = digits, big.mark = ",")
  )
}

# The trend in words, below the graph
trend_note <- function(trend) {
  if (is.null(trend)) {
    return(tags$p("No trend is shown because this species was found in fewer than 10 of these counts."))
  }
  years <- paste(range(trend$line$Year), collapse = "\u2013")
  interval <- paste0(
    "(95% interval: ", ratio_words(trend$low), " to ", ratio_words(trend$high), ")."
  )
  change <- paste(ratio_words(trend$ratio), "per decade", interval)
  direction <- trend_direction(trend$low, trend$high)
  tagList(
    tags$p(
      tags$strong(paste0("Trend, ", years, ": ")),
      if (direction == "Unclear") {
        paste("no clear change. Best estimate:", change)
      } else {
        paste0(tolower(direction), ", ", change)
      }
    ),
    tags$p(
      class = "cbc-note",
      "Dashed line: average trend. Shading: 95% interval. ",
      methods_link()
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

# Opens the Modeling Methods sub-tab. The click is handled in www/home.Rmd
methods_link <- function() {
  tags$a(
    href = "#", class = "tab-link", `data-tab` = "methods",
    "How this is worked out"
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
