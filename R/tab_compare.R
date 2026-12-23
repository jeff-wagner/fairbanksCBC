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
          "Birds/Field Hour (2003 on)" = "Field Birds"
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
      "Separate graphs each have their own scale. Per-hour graphs leave out birds at feeders. Birds seen only in count week are shown as 0."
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

compareServer <- function(id, cbc_long, field_long) {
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

    per_hour <- reactive(input$metric == "Field Birds")
    chosen <- reactive({
      validate(need(length(input$species) > 0, "Choose at least one species."))
      d <- if (per_hour()) field_long else cbc_long
      d <- d[d$Species %in% input$species, ]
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
      separate <- input$layout == "separate" && length(species) > 1
      height <- if (separate) 85 + 190 * length(species) else 460
      one <- function(s, p = plot_ly(height = height)) {
        x <- d[d$Species == s, ]
        add_years(
          p, x$Year, x$Value, s, SERIES_COLORS[used[[s]]],
          if (per_hour()) 2 else 0
        )
      }
      if (separate) {
        p <- subplot(
          lapply(species, function(s) {
            one(s) %>%
              layout(
                yaxis = value_axis(d$Value[d$Species == s]),
                annotations = list(
                  text = s, x = 0, y = 1, xref = "paper", yref = "paper",
                  xanchor = "left", yanchor = "bottom", showarrow = FALSE,
                  font = list(size = 13, color = "#333333")
                )
              )
          }),
          nrows = length(species), shareX = TRUE, margin = 0.035
        )
      } else {
        p <- Reduce(function(p, s) one(s, p), species, plot_ly(height = height)) %>%
          layout(yaxis = value_axis(d$Value))
      }
      p %>%
        layout(hovermode = "x unified", xaxis = year_axis()) %>%
        chart_style(
          if (length(species) == 1) species else paste("Comparing", length(species), "species"),
          paste(if (per_hour()) "Birds per field hour" else "Birds counted", "each year"),
          "compare-species",
          legend = if (separate || length(species) == 1) "none" else "bottom",
          margin = list(t = if (separate) 95 else 78)
        )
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
