# Changes in All Species, a sub-tab of Species Observations

changesUI <- function(id) {
  ns <- NS(id)
  tagList(
    h2("Changes in All Species"),
    p("Which birds are we finding more or less often? This shows the trend in birds per field hour since 2003 for each species. For the yearly counts behind a trend, use the One Species tab."),
    div(
      class = "cbc-actions",
      downloadButton(ns("download"), "Download table (CSV)")
    ),
    plotlyOutput(ns("plot"), height = "auto"),
    p(
      class = "cbc-note",
      "Dots are best estimates and lines are 95% intervals. Gray means that the direction is unclear."
    ),
    more_info(
      "About these changes",
      "Clear: the 95% interval leaves out \u201cno change\u201d. Likely: at least a 95% chance that the change is in this direction, but the interval just reaches \u201cno change\u201d.",
      "Birds at feeders are left out. Birds per field hour does not account for weather or observer skill, so read this as a guide, not proof of a population change.",
      "Only species found in at least 5 counts since 2003 are included.",
      methods_link()
    )
  )
}

changesServer <- function(id, trends) {
  moduleServer(id, function(input, output, session) {
    output$plot <- renderPlotly({
      d <- trends
      d$Log <- log2(d$RatioPerDecade)
      d$Label <- paste0(
        d$Species, ": ", ratio_words(d$RatioPerDecade), " per decade<br>95% interval: ",
        ratio_words(d$Low), " to ", ratio_words(d$High), "<br>",
        chance_words(d$ProbIncrease)
      )
      # Whole steps of 4 times, or 2 times if all intervals are narrow
      ends <- log2(c(min(d$Low), max(d$High)))
      step <- if (max(abs(ends)) > 3) 2 else 1
      limits <- c(floor(ends[1] / step), ceiling(ends[2] / step)) * step
      ticks <- seq(limits[1], limits[2], step)
      # Filled dots are clear changes, open dots likely ones
      styles <- data.frame(
        row.names = c(
          "Clear increase", "Likely increase", "Likely decrease",
          "Clear decrease", "Unclear"
        ),
        Color = c(UP_COLOR, UP_COLOR, DOWN_COLOR, DOWN_COLOR, MUTED_COLOR),
        Fill = c(UP_COLOR, "#ffffff", "#ffffff", DOWN_COLOR, MUTED_COLOR)
      )
      p <- plot_ly(height = 135 + 22 * nrow(d))
      for (g in rownames(styles)) {
        part <- d[d$Change == g, ]
        if (nrow(part)) {
          p <- add_trace(
            p, data = part, x = ~Log, y = ~Species, type = "scatter",
            mode = "markers", name = g, customdata = ~Label,
            marker = list(
              color = styles[g, "Fill"], size = 10, opacity = 1,
              line = list(color = styles[g, "Color"], width = 2)
            ),
            error_x = list(
              type = "data", symmetric = FALSE,
              array = log2(part$High) - part$Log,
              arrayminus = part$Log - log2(part$Low),
              color = styles[g, "Color"], thickness = 2, width = 0
            ),
            hovertemplate = "%{customdata}<extra></extra>"
          )
        }
      }
      p %>%
        layout(
          xaxis = chart_axis(
            range = limits + c(-0.1, 0.1),
            tickvals = ticks,
            ticktext = ifelse(
              ticks == 0, "Same",
              ifelse(ticks > 0, paste0(2^ticks, "x"), paste0("1/", 2^-ticks))
            ),
            zerolinecolor = "#666666"
          ),
          yaxis = chart_axis(
            showgrid = FALSE, ticksuffix = " ",
            categoryorder = "array", categoryarray = rev(d$Species)
          )
        ) %>%
        chart_style(
          "Change per decade",
          paste0(
            "Birds per field hour, ", min(d$From), "\u2013", max(d$To)
          ),
          "changes-in-all-species",
          legend = "top"
        )
    })

    output$download <- csv_download(
      function() "changes-in-all-species",
      function() {
        data.frame(
          Species = trends$Species,
          FirstCount = trends$From,
          LastCount = trends$To,
          CountsFound = trends$CountsFound,
          RatioPerDecade = signif(trends$RatioPerDecade, 3),
          RatioLow = signif(trends$Low, 3),
          RatioHigh = signif(trends$High, 3),
          ProbabilityOfIncrease = trends$ProbIncrease,
          Change = trends$Change
        )
      }
    )
  })
}
