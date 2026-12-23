# Year in Review tab

reviewUI <- function(id, years) {
  ns <- NS(id)
  tagList(
    h2("Year in Review"),
    p("Pick a count year to see how it went and how it compares with earlier counts."),
    fluidRow(
      column(4, selectInput(ns("year"), "Count Year", rev(years))),
      column(
        8,
        class = "cbc-actions",
        downloadButton(ns("download"), "Download this count (CSV)")
      )
    ),
    uiOutput(ns("tiles")),
    fluidRow(
      panel_box(NULL, plotlyOutput(ns("top"), height = 380)),
      panel_box("New high counts", uiOutput(ns("highs")))
    ),
    fluidRow(
      panel_box("Notable misses", uiOutput(ns("misses"))),
      panel_box("First records and count-week birds", uiOutput(ns("extras")))
    ),
    p(
      class = "cbc-note",
      "Species totals leave out birds not identified to species and treat all redpolls as one species, so they can differ slightly from totals published at the time. There was no 1967 count."
    )
  )
}

reviewServer <- function(id, cbc_long, effort_long) {
  moduleServer(id, function(input, output, session) {
    year <- reactive(as.integer(req(input$year)))
    review <- reactive(year_review(cbc_long, year()))

    # Yearly values behind the tiles, used for this count and the average
    species_by_year <- local({
      d <- identified_species(cbc_long)
      tapply(d$Count > 0, d$Year, sum, na.rm = TRUE)
    })
    total <- cbc_long[cbc_long$Species == "Total (all species)", ]
    birds_by_year <- setNames(total$Count, total$Year)
    effort_by_year <- function(type) {
      d <- effort_long[effort_long$effort_type == type, ]
      # Some years without effort data have a total of 0 rather than a blank
      setNames(ifelse(d$Value == 0, NA, d$Value), d$Year)
    }

    tile <- function(label, values, note = NULL) {
      average <- recent_mean(values, year())
      tags$div(
        class = "cbc-tile",
        tags$div(class = "cbc-tile-label", label),
        tags$div(
          class = "cbc-tile-value",
          format_number(values[[as.character(year())]])
        ),
        tags$div(
          class = "cbc-tile-note",
          if (is.na(average)) {
            "No 10-count average yet"
          } else {
            paste("Previous 10-count average:", format_number(average))
          }
        ),
        if (!is.null(note)) tags$div(class = "cbc-tile-note", note)
      )
    }

    output$tiles <- renderUI({
      week <- review()$n_count_week
      tags$div(
        class = "cbc-tiles",
        tile(
          "Species on count day",
          species_by_year,
          if (week > 0) paste0("Plus ", week, " seen only in count week")
        ),
        tile("Birds counted", birds_by_year),
        tile("Participants", effort_by_year("participants")),
        tile("Field hours", effort_by_year("field_hours"), "Not counting feeder watching"),
        tile("Miles covered", effort_by_year("total_miles"))
      )
    })

    output$top <- renderPlotly({
      top <- utils::head(review()$top, 10)
      top$Species <- factor(top$Species, levels = rev(top$Species))
      plot_ly(
        top,
        x = ~Count,
        y = ~Species,
        type = "bar",
        orientation = "h",
        marker = list(color = UP_COLOR),
        text = ~ format_number(Count),
        textposition = "outside",
        cliponaxis = FALSE,
        hovertemplate = "%{y}: %{x:,}<extra></extra>"
      ) %>%
        layout(
          xaxis = chart_axis(),
          yaxis = chart_axis(showgrid = FALSE, ticksuffix = " "),
          bargap = 0.35
        ) %>%
        chart_style(
          "Most numerous species", paste("Birds counted,", year()),
          paste("top-species", year()), margin = list(r = 50)
        )
    })

    too_early <- "Needs at least 10 earlier counts to compare with."

    output$highs <- renderUI({
      h <- review()$highs
      simple_table(
        data.frame(
          Species = h$Species,
          Count = format_number(h$Count),
          `Previous high` = format_number(h$Previous),
          `Still the record?` = ifelse(h$Stands, "Yes", "No"),
          check.names = FALSE
        ),
        if (review()$enough_history) "No species set a new high this year." else too_early
      )
    })

    output$misses <- renderUI({
      m <- review()$misses
      tagList(
        p(
          class = "cbc-note",
          "Species found on count day in at least 7 of the previous 10 counts, but not this time."
        ),
        simple_table(
          data.frame(
            Species = m$Species,
            `Previous 10 counts` = sprintf("%d of 10", as.integer(m$Seen)),
            `Count week?` = ifelse(m$CountWeek, "Seen", "Not seen"),
            check.names = FALSE
          ),
          if (review()$enough_history) "No regular species were missed." else too_early
        )
      )
    })

    output$extras <- renderUI({
      r <- review()
      tagList(
        tags$h4("First time ever on this count"),
        if (nrow(r$firsts)) {
          p(paste(r$firsts$Species, collapse = ", "))
        } else {
          p(class = "cbc-note", if (r$enough_history) "None this year." else too_early)
        },
        tags$h4("Seen in count week but not on count day"),
        if (nrow(r$count_week)) {
          p(paste(r$count_week$Species, collapse = ", "))
        } else {
          p(class = "cbc-note", "None recorded.")
        }
      )
    })

    output$download <- csv_download(
      function() paste("count", year()),
      function() {
        d <- cbc_long[cbc_long$Year == year(), c("Species", "Year", "Count")]
        d$Status <- ifelse(
          is.na(d$Count), "No data",
          ifelse(d$Count == -1, "Count week only", ifelse(d$Count > 0, "Count day", "Not seen"))
        )
        d$Count <- pmax(d$Count, 0)
        d
      }
    )
  })
}
