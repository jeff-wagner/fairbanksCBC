# Changes in All Species, a sub-tab of Species Observations

changesUI <- function(id) {
  ns <- NS(id)
  tagList(
    h2("Changes in All Species"),
    p("Which birds have we been finding more or less often lately? This compares the number of birds per field hour in the latest 10 counts with an earlier set of 10 counts. For the year-by-year trend of a single bird, use the One Species tab."),
    fluidRow(
      column(4, selectInput(
        ns("baseline"), "Compare the Latest 10 Counts With",
        c(
          "The 10 counts before them" = "previous",
          "The first 10 counts with field hours" = "earliest"
        )
      )),
      column(4, selectInput(
        ns("birds"), "Birds to Include",
        c(
          "All birds, field and feeder" = "all",
          "Field birds only (2003 on)" = "field"
        )
      )),
      column(
        4,
        class = "cbc-actions",
        downloadButton(ns("download"), "Download table (CSV)")
      )
    ),
    uiOutput(ns("periods")),
    plotlyOutput(ns("plot"), height = "auto"),
    uiOutput(ns("no_ratio")),
    p(
      class = "cbc-note",
      "The thin lines show the range the true change plausibly falls in (95% interval); some continue past the edge of the graph. Gray bars are changes that could be ordinary year-to-year variation. Colored bars pass a test that allows for how many species are compared, so about 1 in 20 of them, at most, should be a false alarm. Only species found in at least 5 counts of either period are included."
    ),
    p(
      class = "cbc-note",
      "Read this as a guide, not proof of a population change. Birds per field hour is a simple correction that does not account for weather or observer skill. With all birds included, more feeder watchers can make chickadees, nuthatches and woodpeckers look as if they are increasing. Choosing field birds only avoids that, but the sheets have separated them only since 2003. Runs of good or bad years also make the ranges somewhat too narrow."
    )
  )
}

changesServer <- function(id, cbc_long, field_long) {
  moduleServer(id, function(input, output, session) {
    changes <- reactive(species_changes(
      if (input$birds == "field") field_long else cbc_long,
      input$baseline
    ))

    output$periods <- renderUI({
      span <- function(x) paste(x, collapse = "\u2013")
      p(tags$strong(paste0(
        span(attr(changes(), "late")), " compared with ",
        span(attr(changes(), "early"))
      )))
    })

    output$plot <- renderPlotly({
      d <- changes()
      d <- d[is.finite(d$Ratio) & d$Ratio > 0, ]
      d$Species <- factor(d$Species, levels = rev(d$Species))
      d$Log <- log2(d$Ratio)
      d$Label <- paste0(
        ifelse(
          d$Ratio >= 1,
          sprintf("%.1f times as many", d$Ratio),
          sprintf("down %.0f%%", 100 * (1 - d$Ratio))
        ),
        sprintf(
          "<br>Plausible range: %s to %s times",
          signif(d$Low, 2), signif(d$High, 2)
        )
      )
      # Room for the bars, and for all but the very widest ranges
      reach <- max(abs(log2(c(d$Low, d$High))))
      limit <- max(2, ceiling(max(abs(d$Log), min(reach, 6))))
      step <- if (limit > 4) 2 else 1
      up <- seq(0, limit, step)
      ticks <- c(-rev(up[-1]), up)
      styles <- list(
        Increasing = UP_COLOR, Decreasing = DOWN_COLOR, Unclear = MUTED_COLOR
      )
      p <- plot_ly(height = 160 + 22 * nrow(d))
      for (g in names(styles)) {
        part <- d[d$Change == g, ]
        if (nrow(part)) {
          p <- add_trace(
            p, data = part, x = ~Log, y = ~Species, type = "bar",
            orientation = "h", name = g, marker = list(color = styles[[g]]),
            customdata = ~Label,
            error_x = list(
              type = "data", symmetric = FALSE,
              array = log2(part$High) - part$Log,
              arrayminus = part$Log - log2(part$Low),
              color = "#555555", thickness = 1, width = 3
            ),
            hovertemplate = "%{y}: %{customdata}<extra></extra>"
          )
        }
      }
      p %>%
        layout(
          barmode = "overlay",
          bargap = 0.35,
          xaxis = list(
            title = "Latest vs. earlier",
            range = c(-limit, limit) * 1.03,
            tickvals = ticks,
            ticktext = ifelse(
              ticks == 0, "Same",
              ifelse(ticks > 0, paste0(2^ticks, "x"), paste0("1/", 2^-ticks))
            ),
            gridcolor = "#e7e7e7", zerolinecolor = "#666666"
          ),
          yaxis = list(
            title = "", automargin = TRUE,
            categoryorder = "array", categoryarray = levels(d$Species)
          ),
          legend = list(orientation = "h", x = 0, y = 1, yanchor = "bottom"),
          margin = list(t = 105)
        ) %>%
        chart_tools(paste("increasing-decreasing", input$birds))
    })

    # A ratio needs birds in both periods
    output$no_ratio <- renderUI({
      d <- changes()
      new <- d$Species[is.infinite(d$Ratio)]
      gone <- d$Species[d$Ratio == 0]
      tagList(
        if (length(new)) {
          p(tags$strong("Absent on count day in the earlier period, found now: "), paste(sort(new), collapse = ", "))
        },
        if (length(gone)) {
          p(tags$strong("Found on count day in the earlier period, absent now: "), paste(sort(gone), collapse = ", "))
        }
      )
    })

    output$download <- csv_download(
      function() paste("changes-vs", input$baseline, input$birds),
      function() {
        d <- changes()
        data.frame(
          Species = d$Species,
          EarlierBirdsPerHour = signif(d$Early, 4),
          LatestBirdsPerHour = signif(d$Late, 4),
          Ratio = ifelse(is.finite(d$Ratio), round(d$Ratio, 2), NA),
          RatioLow = signif(d$Low, 3),
          RatioHigh = signif(d$High, 3),
          P = signif(d$P, 2),
          AdjustedP = signif(d$AdjustedP, 2),
          Change = d$Change
        )
      }
    )
  })
}
