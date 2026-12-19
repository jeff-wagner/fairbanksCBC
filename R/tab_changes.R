# Increasing & Decreasing tab

changesUI <- function(id) {
  ns <- NS(id)
  tagList(
    h2("Increasing & Decreasing Species"),
    p("Which birds are we finding more or less often? This compares the average number of birds per survey hour in the latest 10 counts with an earlier set of 10 counts."),
    fluidRow(
      column(6, selectInput(
        ns("baseline"), "Compare the Latest 10 Counts With",
        c(
          "The 10 counts before them" = "previous",
          "The first 10 counts with effort data" = "earliest"
        )
      )),
      column(
        6,
        class = "cbc-actions",
        downloadButton(ns("download"), "Download table (CSV)")
      )
    ),
    uiOutput(ns("periods")),
    plotlyOutput(ns("plot"), height = "auto"),
    uiOutput(ns("no_ratio")),
    p(
      class = "cbc-note",
      "Grey bars are changes small enough, or erratic enough, that they could be ordinary year-to-year variation (Wilcoxon rank-sum test, p of 0.05 or more). With about 30 species tested, one or two coloured bars could still be down to chance. Only species found in at least 5 counts of either period are included. Birds per hour is a simple correction: it mixes field and feeder hours and does not account for weather or observer skill."
    )
  )
}

changesServer <- function(id, cbc_long) {
  moduleServer(id, function(input, output, session) {
    changes <- reactive(species_changes(cbc_long, input$baseline))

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
      d$Label <- ifelse(
        d$Ratio >= 1,
        sprintf("%.1f times as many", d$Ratio),
        sprintf("down %.0f%%", 100 * (1 - d$Ratio))
      )
      limit <- max(2, ceiling(max(abs(d$Log))))
      step <- if (limit > 4) 2 else 1
      up <- seq(0, limit, step)
      ticks <- c(-rev(up[-1]), up)
      styles <- list(
        Increasing = UP_COLOR, Decreasing = DOWN_COLOR, Unclear = MUTED_COLOR
      )
      p <- plot_ly(height = 90 + 22 * nrow(d))
      for (g in names(styles)) {
        part <- d[d$Change == g, ]
        if (nrow(part)) {
          p <- add_trace(
            p, data = part, x = ~Log, y = ~Species, type = "bar",
            orientation = "h", name = g, marker = list(color = styles[[g]]),
            customdata = ~Label,
            hovertemplate = "%{y}: %{customdata}<extra></extra>"
          )
        }
      }
      p %>%
        layout(
          barmode = "overlay",
          bargap = 0.35,
          xaxis = list(
            title = "Birds per hour, latest vs. earlier",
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
          margin = list(t = 60)
        ) %>%
        chart_tools("increasing-decreasing")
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
      function() paste("changes-vs", input$baseline),
      function() {
        d <- changes()
        data.frame(
          Species = d$Species,
          EarlierBirdsPerHour = signif(d$Early, 4),
          LatestBirdsPerHour = signif(d$Late, 4),
          Ratio = ifelse(is.finite(d$Ratio), round(d$Ratio, 2), NA),
          P = signif(d$P, 2),
          Change = d$Change
        )
      }
    )
  })
}
