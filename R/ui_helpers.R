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
    return(tags$p(
      class = "cbc-note",
      "No trend is shown for species found in fewer than 5 of these counts, birds not identified to species, or all birds together. ",
      methods_link()
    ))
  }
  tagList(
    tags$p(
      tags$strong(paste0("Trend, ", trend$From, "\u2013", trend$To, ": ")),
      paste0(
        c(
          "Clear increase" = "clear increase, ",
          "Clear decrease" = "clear decrease, ",
          "Likely increase" = "likely increase, ",
          "Likely decrease" = "likely decrease, ",
          "Unclear" = "no clear change. Best estimate: "
        )[[trend$Change]],
        ratio_words(trend$RatioPerDecade), " per decade (95% interval: ",
        ratio_words(trend$Low), " to ", ratio_words(trend$High), "), ",
        chance_words(trend$ProbIncrease), "."
      )
    ),
    tags$p(
      class = "cbc-note",
      "Dashed line: trend for a typical year. Shading: 95% interval. ",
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
