# Compare Species, a sub-tab of Species Observations

COMPARE_GROUPS <- list(
  chickadees = list("Chickadees", c("Black-capped Chickadee", "Boreal Chickadee")),
  woodpeckers = list("Woodpeckers", c(
    "Downy Woodpecker", "Hairy Woodpecker",
    "American Three-toed Woodpecker", "Black-backed Woodpecker"
  )),
  owls = list("Owls", c(
    "Great Horned Owl", "Northern Hawk Owl", "Boreal Owl", "Great Grey Owl"
  )),
  finches = list("Irruptive finches", c(
    "Redpoll", "White-winged Crossbill", "Pine Grosbeak"
  ))
)

compareUI <- function(id, species) {
  ns <- NS(id)
  tagList(
    h2("Compare Species"),
    p("Choose up to four species, or start with one of these groups:"),
    div(
      class = "cbc-actions cbc-left",
      lapply(names(COMPARE_GROUPS), function(g) {
        actionButton(ns(g), COMPARE_GROUPS[[g]][[1]])
      })
    ),
    fluidRow(
      column(6, selectizeInput(
        ns("species"), "Species", species,
        selected = COMPARE_GROUPS$chickadees[[2]],
        multiple = TRUE, options = list(maxItems = 4, plugins = list("remove_button"))
      )),
      column(3, selectInput(
        ns("metric"), "Data Type", c(
          "Raw Count" = "Raw Count",
          "Count/Field Hour" = "Count/Survey Hours"
        )
      )),
      column(3, selectInput(
        ns("layout"), "Layout",
        c("One graph" = "one", "Separate graphs" = "separate")
      ))
    ),
    plotlyOutput(ns("plot"), height = "auto"),
    p(
      class = "cbc-note",
      "Separate graphs each have their own scale, which helps when one species is far more numerous than another. Birds seen only in count week are plotted as 0. Per-hour figures use field hours, not feeder hours. Gaps in the lines are years without field hours."
    ),
    div(
      class = "cbc-actions",
      downloadButton(ns("download"), "Download data (CSV)")
    ),
    tags$details(
      tags$summary("Show the numbers"),
      DT::DTOutput(ns("table"))
    )
  )
}

compareServer <- function(id, cbc_long) {
  moduleServer(id, function(input, output, session) {
    lapply(names(COMPARE_GROUPS), function(g) {
      observeEvent(input[[g]], {
        updateSelectizeInput(
          session, "species", selected = COMPARE_GROUPS[[g]][[2]]
        )
      })
    })

    slots <- reactiveVal(setNames(integer(), character()))
    observe({
      slots(assign_slots(isolate(slots()), input$species))
    }, priority = 10)

    per_hour <- reactive(input$metric == "Count/Survey Hours")
    chosen <- reactive({
      validate(need(length(input$species) > 0, "Choose at least one species."))
      d <- cbc_long[cbc_long$Species %in% input$species, ]
      d$Value <- pmax(d$Count, 0)
      if (per_hour()) {
        d$Value <- d$Value / d$field_hours
      }
      d
    })
    wide <- reactive({
      m <- t(count_matrix(chosen(), "Value"))[, input$species, drop = FALSE]
      data.frame(Year = as.integer(rownames(m)), m, check.names = FALSE, row.names = NULL)
    })

    output$plot <- renderPlotly({
      d <- chosen()
      used <- slots()
      species <- intersect(input$species, names(used))
      req(length(species) == length(input$species))
      y_title <- if (per_hour()) "Birds per field hour" else "Birds counted"
      separate <- input$layout == "separate" && length(species) > 1
      height <- if (separate) 60 + 190 * length(species) else 460
      one <- function(s, p = plot_ly(height = height)) {
        add_trace(
          p,
          data = d[d$Species == s, ],
          x = ~Year,
          y = ~Value,
          type = "scatter",
          mode = "lines+markers",
          name = s,
          line = list(color = SERIES_COLORS[used[[s]]], width = 2),
          marker = list(color = SERIES_COLORS[used[[s]]], size = 6),
          hovertemplate = if (per_hour()) "%{y:.2f}" else "%{y:,}"
        )
      }
      if (separate) {
        p <- subplot(
          lapply(species, function(s) {
            one(s) %>%
              layout(
                yaxis = list(title = "", rangemode = "tozero", gridcolor = "#e7e7e7"),
                annotations = list(
                  text = s, x = 0, y = 1, xref = "paper", yref = "paper",
                  xanchor = "left", yanchor = "bottom", showarrow = FALSE,
                  font = list(size = 14)
                )
              )
          }),
          nrows = length(species), shareX = TRUE, margin = 0.035
        ) %>%
          layout(
            showlegend = FALSE,
            title = list(text = y_title, font = list(size = 14)),
            margin = list(t = 60)
          )
      } else {
        p <- Reduce(function(p, s) one(s, p), species, plot_ly(height = height)) %>%
          layout(
            yaxis = list(title = y_title, rangemode = "tozero", gridcolor = "#e7e7e7"),
            showlegend = TRUE,
            legend = list(orientation = "h", y = -0.2),
            margin = list(t = 40)
          )
      }
      p %>%
        layout(hovermode = "x unified", xaxis = list(title = "Year")) %>%
        chart_tools("compare-species")
    })

    output$table <- DT::renderDT({
      DT::datatable(
        wide(), rownames = FALSE, selection = "none",
        options = list(
          pageLength = 10, scrollX = TRUE, searching = FALSE,
          order = list(list(0, "desc"))
        )
      ) %>%
        DT::formatRound(input$species, if (per_hour()) 2 else 0)
    })
    outputOptions(output, "table", suspendWhenHidden = FALSE)

    output$download <- csv_download(function() "compare-species", wide)
  })
}
