# All-time Species Records tab. Returns a reactive with the species row last clicked.

recordsUI <- function(id) {
  ns <- NS(id)
  tagList(
    h2("All-time Species Records"),
    p("How often each species has been found since 1964, when it was first and last seen, and its highest count. Sort by any column: sort \"Count days\" from low to high to find the rarities. Click a row to see that species' graph."),
    div(
      class = "cbc-actions",
      checkboxInput(ns("rare"), "Only species found on 5 or fewer count days"),
      downloadButton(ns("download"), "Download table (CSV)")
    ),
    DT::DTOutput(ns("table")),
    p(
      class = "cbc-note",
      "First and last years include count-week sightings. Where a high count was reached more than once, the most recent year is shown with an asterisk (*)."
    )
  )
}

recordsServer <- function(id, cbc_long) {
  moduleServer(id, function(input, output, session) {
    records <- species_records(cbc_long)
    latest <- max(cbc_long$Year)
    shown <- reactive({
      if (isTRUE(input$rare)) records[records$CountDays <= 5, ] else records
    })

    output$table <- DT::renderDT({
      d <- shown()
      d$HighYear <- ifelse(
        is.na(d$HighYear), "",
        paste0(d$HighYear, ifelse(d$HighTied, "*", ""))
      )
      d$HighTied <- NULL
      d$Latest <- ifelse(d$Latest == -1, "Count week", format_number(d$Latest))
      # Sort the latest count by its number, not its text
      d$LatestSort <- shown()$Latest
      DT::datatable(
        d,
        rownames = FALSE,
        selection = "single",
        colnames = c(
          "Species", "Count days", "Count week only", "First year",
          "Last year", "High count", "High year", paste(latest, "count"), ""
        ),
        options = list(
          pageLength = 25,
          scrollX = TRUE,
          order = list(list(0, "asc")),
          columnDefs = list(
            list(targets = 8, visible = FALSE, searchable = FALSE),
            list(targets = 7, orderData = 8, className = "dt-right"),
            list(targets = 6, className = "dt-right")
          )
        )
      ) %>%
        DT::formatRound("High", digits = 0)
    })

    output$download <- csv_download(
      function() "species-records",
      function() {
        d <- shown()
        d$Latest <- ifelse(d$Latest == -1, "Count week", d$Latest)
        names(d)[names(d) == "Latest"] <- paste0("Count", latest)
        d
      }
    )

    reactive(shown()$Species[req(input$table_rows_selected)])
  })
}
