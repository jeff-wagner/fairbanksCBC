# Count Areas tab

trend_colors <- function(ratio) {
  x <- pmin(pmax(log2(ratio), -2), 2)
  rgb(colorRamp(TREND_RAMP)((x + 2) / 4), maxColorValue = 255)
}

# An invisible point that carries the color bar
add_trend_scale <- function(p) {
  add_trace(
    p, x = 0, y = 0, type = "scatter", mode = "markers", hoverinfo = "skip",
    marker = list(
      size = 0.1, opacity = 0, color = 0, cmin = -2, cmax = 2,
      colorscale = lapply(0:4, function(i) list(i / 4, TREND_RAMP[i + 1])),
      showscale = TRUE,
      colorbar = list(
        orientation = "h", x = 0.5, y = -0.02, yanchor = "top",
        len = 0.8, thickness = 14, outlinewidth = 0,
        title = list(text = "Birds per field hour after 10 years", side = "top"),
        tickvals = -2:2, ticktext = c("1/4", "1/2", "Same", "2x", "4x")
      )
    )
  )
}

areasUI <- function(id, birds) {
  ns <- NS(id)
  often <- area_trend_species(birds)
  tagList(
    h2("Count Areas"),
    p("The Fairbanks count circle is 15 miles across and is split into nine areas. This shows where each species turns up, and whether it is becoming more or less common in some areas than in others. It uses field birds only, not those at feeders, per hour spent in the field."),
    fluidRow(
      column(4, selectInput(
        ns("species"), "Select Species",
        list(
          "Numbers and trends" = as.list(often),
          "Numbers only" = as.list(c(
            ALL_BIRDS,
            sort(setdiff(unique(birds$Species), c(often, ALL_BIRDS)))
          ))
        ),
        selected = "Common Raven"
      )),
      column(4, selectInput(
        ns("show"), "Show",
        c(
          "Change per decade since 2003" = "trend",
          "Birds per hour, latest 10 counts" = "rate"
        )
      )),
      column(
        4,
        class = "cbc-actions",
        downloadButton(ns("download"), "Download table (CSV)")
      )
    ),
    uiOutput(ns("heading")),
    uiOutput(ns("charts")),
    div(style = "margin-top: 10px;", uiOutput(ns("note")))
  )
}

areasServer <- function(id, birds, shapes) {
  often <- area_trend_species(birds)
  moduleServer(id, function(input, output, session) {
    is_trend <- reactive(input$show == "trend")
    has_result <- reactive(!is_trend() || input$species %in% often)

    # Everything the map, the chart beside it and the download show
    result <- reactive({
      req(has_result())
      if (is_trend()) {
        d <- area_trends(birds, input$species)
        d$Color <- trend_colors(d$Ratio)
        d$Label <- paste0(
          ratio_words(d$Ratio), ifelse(d$Change == "Unclear", "", "*")
        )
        d$Detail <- paste0(
          ratio_words(d$Ratio), " per decade<br>95% interval: ",
          ratio_words(d$Low), " to ", ratio_words(d$High)
        )
      } else {
        d <- area_rates(birds, input$species)
        shade <- colorRamp(c("#eef4fc", UP_COLOR))
        d$Color <- rgb(shade(d$Rate / max(d$Rate, 1e-9)), maxColorValue = 255)
        d$Label <- ifelse(d$Rate == 0, "0", signif(d$Rate, 2))
        d$Detail <- paste0(
          d$Label, " birds per field hour<br>",
          format_number(d$Birds), " birds in ",
          format_number(d$FieldHours), " field hours"
        )
      }
      d
    })

    output$heading <- renderUI({
      if (!has_result()) {
        if (input$species == ALL_BIRDS) {
          return(p("There is no trend for all birds together, because redpolls and ravens are more than half of them and would hide what other species do. Choose \u201cBirds per hour\u201d to see where the most birds are found."))
        }
        p(paste0(
          input$species, " is not found in enough areas and years to compare trends among areas. Choose \u201cBirds per hour\u201d to see where it is found, or see its overall trend on the Species Observations page."
        ))
      }
    })

    output$charts <- renderUI({
      req(has_result())
      ns <- session$ns
      fluidRow(
        column(7, plotlyOutput(ns("map"), height = "540px")),
        column(5, plotlyOutput(ns("chart"), height = "540px"))
      )
    })

    years <- reactive(paste(attr(result(), "years"), collapse = "\u2013"))
    measure <- reactive(paste0(
      if (is_trend()) "Change per decade in birds" else "Birds",
      " per field hour, ", years()
    ))

    output$map <- renderPlotly({
      d <- result()
      hidden <- list(
        visible = FALSE, showgrid = FALSE, zeroline = FALSE, fixedrange = TRUE
      )
      p <- plot_ly()
      for (area in unique(shapes$Area)) {
        edge <- shapes[shapes$Area == area & shapes$Kind == "edge", ]
        row <- d[d$Area == area, ]
        p <- add_trace(
          p, x = edge$KmEast, y = edge$KmNorth, type = "scatter",
          mode = "lines", fill = "toself", fillcolor = row$Color,
          line = list(color = "#777777", width = 1),
          hoveron = "fills", hoverinfo = "text",
          text = paste0("<b>", area, "</b><br>", row$Detail)
        )
      }
      if (is_trend()) {
        p <- add_trend_scale(p)
      }
      labels <- shapes[shapes$Kind == "label", ]
      p %>%
        layout(
          xaxis = hidden,
          yaxis = c(hidden, list(scaleanchor = "x", scaleratio = 1)),
          annotations = lapply(seq_len(nrow(labels)), function(i) {
            list(
              x = labels$KmEast[i], y = labels$KmNorth[i],
              text = paste0(
                "<b>", labels$Area[i], "</b><br>",
                d$Label[d$Area == labels$Area[i]]
              ),
              showarrow = FALSE, bgcolor = "rgba(255,255,255,0.85)",
              borderpad = 2, font = list(size = 11, color = "#333333")
            )
          })
        ) %>%
        chart_style(
          input$species, measure(), paste("count-areas-map", input$species),
          margin = list(l = 10, r = 10, b = if (is_trend()) 65 else 10)
        )
    })

    output$chart <- renderPlotly({
      d <- result()
      if (!is_trend()) {
        d <- d[order(d$Rate), ]
        return(
          plot_ly(
            d, x = ~Rate, y = ~Area, type = "bar", orientation = "h",
            marker = list(color = UP_COLOR), customdata = ~Detail,
            hovertemplate = "<b>%{y}</b><br>%{customdata}<extra></extra>"
          ) %>%
            layout(
              bargap = 0.35,
              xaxis = chart_axis(rangemode = "tozero"),
              yaxis = chart_axis(
                showgrid = FALSE, ticksuffix = " ",
                categoryorder = "array", categoryarray = d$Area
              )
            ) %>%
            chart_style(
              paste(input$species, "by area"), measure(),
              paste("count-areas-rate", input$species)
            )
        )
      }
      # The average goes at the bottom, apart from the areas
      average <- d$Area == "Average area"
      d <- rbind(d[average, ], d[!average, ][order(d$Ratio[!average]), ])
      ticks <- c(1 / 16, 1 / 8, 1 / 4, 1 / 2, 1, 2, 4, 8, 16)
      reach <- max(1, abs(log2(c(d$Low, d$High)))) * 1.08
      ticks <- ticks[abs(log2(ticks)) <= reach]
      p <- plot_ly()
      colors <- c(
        Increasing = UP_COLOR, Decreasing = DOWN_COLOR, Unclear = "#8a8a8a"
      )
      for (g in names(colors)) {
        # Average last: the legend takes the shape of the first point
        part <- d[d$Change == g, ]
        part <- part[order(part$Area == "Average area"), ]
        if (nrow(part)) {
          color <- colors[[g]]
          p <- add_trace(
            p, data = part, x = ~ log2(Ratio), y = ~Area, type = "scatter",
            mode = "markers", name = g,
            marker = list(
              color = color, size = 11,
              symbol = ifelse(part$Area == "Average area", "diamond", "circle")
            ),
            customdata = ~Detail,
            error_x = list(
              type = "data", symmetric = FALSE,
              array = log2(part$High / part$Ratio),
              arrayminus = log2(part$Ratio / part$Low),
              color = color, thickness = 2, width = 0
            ),
            hovertemplate = "<b>%{y}</b><br>%{customdata}<extra></extra>"
          )
        }
      }
      p %>%
        layout(
          xaxis = chart_axis(
            range = c(-reach, reach),
            tickvals = log2(ticks),
            ticktext = ifelse(
              ticks == 1, "Same",
              ifelse(ticks > 1, paste0(ticks, "x"), paste0("1/", 1 / ticks))
            ),
            zerolinecolor = "#666666"
          ),
          yaxis = chart_axis(
            ticksuffix = " ",
            categoryorder = "array", categoryarray = d$Area
          )
        ) %>%
        chart_style(
          paste(input$species, "by area"),
          "Change per decade, with 95% interval",
          paste("count-areas-trend", input$species),
          legend = "top"
        )
    })

    output$note <- renderUI({
      req(has_result())
      places <- "Steese includes Fort Wainwright."
      if (!is_trend()) {
        return(p(class = "cbc-note", paste(
          "Darker areas had more birds for each hour spent in the field. Routes and habitat differ among areas, so a higher figure can partly reflect where people look.", places
        )))
      }
      tagList(
        p(
          class = "cbc-note",
          tags$strong("*"), " Clear change. Those without an asterisk could be chance. Lines show the 95% interval."
        ),
        more_info(
          "About these trends",
          "Each area averages only 7 to 23 field hours a year, so one model covers all nine. Areas with little information are drawn towards the average.",
          "The average gives every area the same weight, so it can differ from the overall trend under Species Observations.",
          "New routes or observers can also cause a change.",
          places,
          methods_link()
        )
      )
    })

    output$download <- csv_download(
      function() {
        paste("count-areas", if (is_trend()) "trend" else "rate", input$species)
      },
      function() {
        d <- result()
        if (is_trend()) {
          data.frame(
            Species = input$species, Area = d$Area,
            RatioPerDecade = signif(d$Ratio, 3),
            RatioLow = signif(d$Low, 3), RatioHigh = signif(d$High, 3),
            Change = d$Change
          )
        } else {
          data.frame(
            Species = input$species, Area = d$Area, FieldBirds = d$Birds,
            FieldHours = d$FieldHours, FieldBirdsPerHour = signif(d$Rate, 4)
          )
        }
      }
    )
  })
}
