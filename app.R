# ---------------------------------------------------------------------------
# Fairbanks Christmas Bird Count Web Viewer
# Author: Jeff Wagner
# Last Updated: 2026-12-22
# Usage: Must be executed in R 4.1.0+.
# Description: This script builds a shiny web application to visualize the Arctic Audubon Society's Christmas Bird Count (CBC) data from 1964-present.
# ---------------------------------------------------------------------------

library(shiny)
library(shinydashboard)
library(shinydashboardPlus)
library(shinycssloaders)
library(markdown)
library(bslib)
library(plotly)
library(dplyr)
library(tidyr)

options(scipen = 4)

# App version, shown in the sidebar. Matches the Git tag (v1.2.0) and www/releases.Rmd
app_version <- trimws(readLines("VERSION", n = 1))

# Load the data. See R/cbc_data.R
cbc <- load_cbc_data()
cbc_long <- cbc$counts # bird counts
effort_long <- cbc$effort # search effort
field_long <- cbc$field # field birds only, from 2003
areas <- load_area_data() # field birds by count area. See R/cbc_areas.R

species_info <- read.csv("./data/species_info.csv", encoding = "UTF-8") # photos and guide links

# Redpoll species for joint plotting
redpoll_species <- c(
  "Common Redpoll",
  "Hoary Redpoll",
  "Redpoll sp.",
  "Redpoll"
)

# Get unique species for dropdown, replacing individual redpolls with just "Redpoll" and making sure Total is the first value
total_label <- "Total (all species)"
dropdown_species <- c(
  total_label,
  sort(c(
    "Redpoll",
    setdiff(unique(cbc_long$Species), c(redpoll_species, total_label))
  ))
)
# The values stay as they were so that old shared links still work
dropdown_datatype <- c(
  "Raw Count" = "Raw Count",
  "Count/Field Hour" = "Count/Survey Hours",
  "Field Birds/Field Hour (2003 on)" = "Field Birds"
)

next_count <- max(cbc_long$Year) + 1

# Sub-tabs of Species Observations. Two of them used to be tabs of their own, so
# links shared before then name them as tabs; see onRestored() below
species_tabs <- c("one", "compare", "changes")

# UI. A function, so that shared links can restore the page they came from
ui <- function(request) dashboardPage(
  dashboardHeader(title = "Fairbanks CBC Data Portal", titleWidth = 280),
  dashboardSidebar(
    width = 280,
    sidebarMenu(
      id = "tabs",
      br(),
      tags$a(
        href = 'https://arcticaudubon.org',
        tags$img(
          src = 'https://images.squarespace-cdn.com/content/v1/5a8fbea11aef1d984ca0fd28/ced25897-faeb-491b-a089-d75ad52cea2b/Circle+logo+bold.png?format=1500w',
          style = "width: 100%; max-width: 280px;"
        )
      ),
      menuItem("Home", tabName = "home", icon = icon("house")),
      menuItem("Year in Review", tabName = "review", icon = icon("calendar-check")),
      menuItem("Species Observations", icon = icon("crow"), tabName = "obs"),
      menuItem("Count Areas", tabName = "areas", icon = icon("map")),
      menuItem("All-time Species Records", tabName = "records", icon = icon("trophy")),
      menuItem("Search Effort", icon = icon("shoe-prints"), tabName = "effort"),
      menuItem(
        paste("What to Look For in", next_count),
        tabName = "watch",
        icon = icon("binoculars")
      ),
      menuItem(
        "Release Notes",
        tabName = "releases",
        icon = icon("code-branch")
      ),
      HTML(paste0(
        "<br><br><br>",
        "<table style='margin-left:auto; margin-right:auto;'>",
        "<tr>",
        "<td style='padding: 10px;'><a href='https://www.facebook.com/arcticaudubon' target='_blank'><i class='fab fa-facebook-square fa-2x'></i></a></td>",
        "<td style='padding: 10px;'><a href='https://www.instagram.com/arcticaudubon' target='_blank'><i class='fab fa-instagram fa-2x'></i></a></td>",
        "</tr>",
        "</table>",
        "<br>"
      )),
      HTML(paste0(
        "<div style='width: 100%; text-align: center;'>",
        "<p style = 'margin: 0;'><small>Version ", app_version, "</small></p></div>"
      ))
    )
  ),
  dashboardBody(
    tags$head(
      tags$link(rel = "stylesheet", type = "text/css", href = "custom.css"),
      # On phones, close the menu after a tab is chosen
      tags$script(HTML(
        "$(document).on('click', '.sidebar-menu a[data-toggle=tab]', function() {
          if (window.innerWidth < 768) $('body').removeClass('sidebar-open');
        });"
      )),
      includeHTML("www/google-analytics.html")
    ),
    div(
      class = "cbc-share no-print",
      bookmarkButton(
        label = "Share this page",
        icon = icon("link"),
        title = "Get a link that opens the app on this page with these choices"
      )
    ),
    tabItems(
      tabItem(tabName = "home", includeMarkdown("www/home.Rmd")),
      tabItem(
        tabName = "obs",
        tabsetPanel(
          id = "species_tab",
          tabPanel(
            "One Species",
            value = "one",
            # ggplot2 species charts section
            includeMarkdown("www/obs.Rmd"),

            fluidRow(
              column(
                3,
                selectInput(
                  inputId = "species",
                  label = "Select Species",
                  choices = dropdown_species,
                  selected = NULL,
                  multiple = FALSE,
                  selectize = TRUE,
                  # options = list(
                  #  onFocus = I("function () {this.clear( false );}")
                  #  )
                ),
              ),
              column(
                6,
                br(),
                p(
                  "(* To search: hit backspace to clear current selection, then type species name)",
                  style = "font-size: 14px;"
                )
              ),
              column(
                3,
                selectInput(
                  inputId = "data_type",
                  label = "Select Data Type",
                  choices = dropdown_datatype,
                  selected = NULL,
                  multiple = FALSE,
                  selectize = TRUE
                )
              )
            ),
            column(
              12,
              plotlyOutput("cbcPlot") %>%
                shinycssloaders::withSpinner(color = "green"),
              uiOutput("trendNote"),
              uiOutput("redPointNote"),
              uiOutput("redpollNote"),
              uiOutput("obseffortNote"),
              div(
                class = "cbc-actions",
                downloadButton("download_species", "Download data (CSV)"),
                span(
                  class = "cbc-note",
                  "To save a graph as an image, use the camera button above it."
                )
              ),
              uiOutput("speciesCard")
            )
          ),
          tabPanel(
            "Compare Species",
            value = "compare",
            compareUI("compare", setdiff(dropdown_species, total_label))
          ),
          tabPanel("Changes in All Species", value = "changes", changesUI("changes"))
        )
      ),

      tabItem(
        tabName = "effort",
        includeMarkdown("www/effort.Rmd"),
        fluidRow(column(
          3,
          selectInput(
            "effort_type",
            "Select Observer Effort Type:",
            choices = unique(effort_long$effort_type),
            selected = NULL,
            multiple = FALSE,
            selectize = TRUE
          )
        )),
        column(
          12,
          plotlyOutput("effortPlot") %>%
            shinycssloaders::withSpinner(color = "green"),
          uiOutput("effortNote"),
          downloadButton("download_effort", "Download all effort data (CSV)")
        )
      ),
      tabItem(tabName = "review", reviewUI("review", count_years(cbc_long))),
      tabItem(tabName = "records", recordsUI("records")),
      tabItem(tabName = "watch", watchUI("watch", next_count)),
      tabItem(tabName = "areas", areasUI("areas", areas$birds)),
      tabItem(tabName = "releases", includeMarkdown("www/releases.Rmd"))
    )
  )
)


server <- function(input, output, session) {
  output$menu <- renderMenu({
    sidebarMenu()
  })
  reviewServer("review", cbc_long, effort_long)

  # Clicking a species in the records table opens its graph
  clicked_species <- recordsServer("records", cbc_long)
  observeEvent(clicked_species(), {
    updateTabsetPanel(session, "species_tab", "one")
    updateSelectInput(session, "species", selected = clicked_species())
    updateTabItems(session, inputId = "tabs", "obs")
  })

  watchServer("watch", cbc_long)

  compareServer("compare", cbc_long)

  changesServer("changes", cbc_long, field_long)

  areasServer("areas", areas$birds, areas$shapes)

  all_records <- species_records(cbc_long)
  output$speciesCard <- renderUI({
    species_card(input$species, species_info, all_records)
  })

  output$download_species <- csv_download(
    function() {
      paste(input$species, if (input$data_type == "Field Birds") "field birds")
    },
    function() {
      species <- if (input$species == "Redpoll") redpoll_species else input$species
      if (input$data_type == "Field Birds") {
        return(
          field_long %>%
            filter(Species %in% species) %>%
            transmute(
              Species,
              Year,
              FieldBirds = Count,
              FieldHours = field_hours,
              FieldBirdsPerHour = Count_per_hour
            )
        )
      }
      cbc_long %>%
        filter(Species %in% species) %>%
        transmute(
          Species,
          Year,
          CountWeekOnly = Count == -1,
          Count = ifelse(Count == -1, 0, Count),
          SurveyHours = total_hours,
          FieldHours = field_hours,
          CountPerHour = Count / field_hours
        )
    }
  )
  output$download_effort <- csv_download(
    function() "search-effort",
    function() pivot_wider(effort_long, names_from = effort_type, values_from = Value)
  )

  # Shared links hold only the current tab and the choices made on it
  shared_inputs <- list(
    review = "review-year",
    one = c("species", "data_type"),
    compare = c("compare-species", "compare-metric", "compare-layout"),
    changes = c("changes-baseline", "changes-birds"),
    areas = c("areas-species", "areas-show"),
    records = "records-rare",
    effort = "effort_type"
  )
  observe({
    page <- req(input$tabs)
    keep <- if (page == "obs") {
      c("tabs", "species_tab", shared_inputs[[req(input$species_tab)]])
    } else {
      c("tabs", shared_inputs[[page]])
    }
    setBookmarkExclude(setdiff(names(input), keep))
  })
  onRestored(function(state) {
    if (isTRUE(state$input$tabs %in% species_tabs)) {
      updateTabsetPanel(session, "species_tab", state$input$tabs)
      updateTabItems(session, "tabs", "obs")
    }
  })

  output$cbcPlot <- renderPlotly({
    chart_tools(species_plot(), paste("fairbanks-cbc", input$species))
  })

  # Trend line for the per-hour graphs; NULL if there is too little to go on
  trend <- reactive({
    if (input$data_type == "Raw Count") {
      return(NULL)
    }
    rates <- if (input$data_type == "Field Birds") field_long else cbc_long
    species_trend(rates[rates$Species == input$species, ], from = TREND_START)
  })

  species_plot <- reactive({
    # Determine which dataset to plot
    if (input$data_type == "Raw Count") {
      # Determine which species to plot
      if (input$species == "Redpoll") {
        species_data <- cbc_long %>% filter(Species %in% redpoll_species)

        # Convert -1 counts to 0 but mark them
        species_data <- species_data %>%
          mutate(
            Count_Plot = ifelse(Count == -1, 0, Count),
            Count_Week = ifelse(Count == -1, "Count Week", "Count Day")
          )

        # Create interactive plot
        # for y-axis scale
        y_max <- max(species_data$Count_Plot, na.rm = TRUE)

        if (y_max == 0) {
          y_min <- -0.05 # or some small fixed value
          y_max <- 0.5 # small positive value to create visible range
        } else {
          y_min <- -0.05 * y_max
          y_max <- max(species_data$Count_Plot, na.rm = TRUE) * 1.1
        }

        plot_ly() %>%
          # Add trace for lumped "Redpoll" totals in its own legend group
          add_trace(
            data = species_data %>% filter(Species == "Redpoll"),
            x = ~Year,
            y = ~Count_Plot,
            type = 'scatter',
            mode = 'lines+markers',
            marker = list(size = 8),
            name = "Redpoll (lumped total)",
            legendgroup = "total_group",
            #legendgrouptitle = list(text = "Lumped total:"),
            visible = TRUE
          ) %>%
          # Add traces for other reported species names with their own legend group
          add_trace(
            data = species_data %>% filter(Species != "Redpoll"),
            x = ~Year,
            y = ~Count_Plot,
            type = 'scatter',
            mode = 'lines+markers',
            marker = list(size = 8),
            name = ~Species,
            #legendgroup = "reported_species",
            #legendgrouptitle = list(text = "Reported as:"),
            visible = "legendonly"
          ) %>%
          layout(
            title = list(
              text = paste0(input$species, "<br>Annual Raw Count"),
              font = list(family = "Arial Black", size = 15),
              xanchor = "center",
              yanchor = "top",
              pad = list(t = 30) # leaves room for the toolbar above
            ),
            margin = list(t = 85),
            xaxis = list(title = "Year"),
            yaxis = list(title = "Count", range = c(y_min, y_max)),
            showlegend = TRUE,
            legend = list(orientation = "h", y = -0.25)
            #legend = list(title = list(text = "Reported as:"))
          )
      } else {
        species_data <- cbc_long %>% filter(Species == input$species)

        # Convert -1 counts to 0 but mark them
        species_data <- species_data %>%
          mutate(
            Count_Plot = ifelse(Count == -1, 0, Count),
            Count_Week = ifelse(Count == -1, "Count Week", "Count Day")
          )

        # Create interactive plot
        # for y-axis scale
        y_max <- max(species_data$Count_Plot, na.rm = TRUE)

        if (y_max == 0) {
          y_min <- -0.05 # or some small fixed value
          y_max <- 0.5 # small positive value to create visible range
        } else {
          y_min <- -0.05 * y_max
          y_max <- max(species_data$Count_Plot, na.rm = TRUE) * 1.1
        }

        plot_ly(
          species_data,
          x = ~Year,
          y = ~Count_Plot,
          type = 'scatter',
          mode = 'lines+markers',
          marker = list(
            size = 8,
            color = ~ ifelse(Count_Week == "Count Week", "red", "#1f77b4")
          ),
          line = list(color = 'grey')
        ) %>%
          layout(
            title = list(
              text = paste0(input$species, "<br>Annual Raw Count"),
              font = list(family = "Arial Black", size = 15),
              xanchor = "center",
              yanchor = "top",
              pad = list(t = 30) # leaves room for the toolbar above
            ),
            margin = list(t = 85),
            xaxis = list(title = "Year"),
            yaxis = list(title = "Count", range = c(y_min, y_max)),
            showlegend = FALSE
          )
      }
    } else {
      field_only <- input$data_type == "Field Birds"
      rates <- if (field_only) field_long else cbc_long
      rate_title <- paste0(
        input$species, "<br>Annual ",
        if (field_only) "Field Birds" else "Count", " per Field Hour"
      )
      # Determine which species to plot
      if (input$species == "Redpoll") {
        species_data <- rates %>% filter(Species %in% redpoll_species)

        # Convert -1 counts to 0 but mark them
        species_data <- species_data %>%
          mutate(
            Count_Plot = ifelse(Count == -1, 0, Count_per_hour),
            Count_Week = ifelse(Count == -1, "Count Week", "Count Day")
          )

        # Create interactive plot
        # for y-axis scale
        y_max <- max(species_data$Count_Plot, na.rm = TRUE)

        if (y_max == 0) {
          y_min <- -0.05 # or some small fixed value
          y_max <- 0.5 # small positive value to create visible range
        } else {
          y_min <- -0.05 * y_max
          y_max <- max(species_data$Count_Plot, na.rm = TRUE) * 1.1
        }

        plot_ly() %>%
          # Add trace for lumped "Redpoll" totals in its own legend group
          add_trace(
            data = species_data %>% filter(Species == "Redpoll"),
            x = ~Year,
            y = ~Count_Plot,
            type = 'scatter',
            mode = 'lines+markers',
            marker = list(size = 8),
            name = "Redpoll (lumped total)",
            legendgroup = "total_group",
            #legendgrouptitle = list(text = "Lumped total:"),
            visible = TRUE
          ) %>%
          # Add traces for other reported species names with their own legend group
          add_trace(
            data = species_data %>% filter(Species != "Redpoll"),
            x = ~Year,
            y = ~Count_Plot,
            type = 'scatter',
            mode = 'lines+markers',
            marker = list(size = 8),
            name = ~Species,
            #legendgroup = "reported_species",
            #legendgrouptitle = list(text = "Reported as:"),
            visible = "legendonly"
          ) %>%
          # Mark years without effort data, as on the single-species chart
          mark_missing_effort(
            filter(species_data, Species == "Redpoll", is.na(field_hours))
          ) %>%
          add_trend(trend()) %>%
          layout(
            title = list(
              text = rate_title,
              font = list(family = "Arial Black", size = 15),
              xanchor = "center",
              yanchor = "top",
              pad = list(t = 30) # leaves room for the toolbar above
            ),
            margin = list(t = 85),
            xaxis = list(title = "Year"),
            yaxis = list(title = if (field_only) "Field Birds/Field Hour" else "Count/Field Hour", range = c(y_min, y_max)),
            showlegend = TRUE,
            legend = list(orientation = "h", y = -0.25)
            #legend = list(title = list(text = "Reported as:"))
          )
      } else {
        species_data <- rates %>% filter(Species == input$species)

        # Convert -1 counts to 0 but mark them
        species_data <- species_data %>%
          mutate(
            Count_Plot = ifelse(Count == -1, 0, Count_per_hour),
            Count_Week = case_when(
              Count == -1 ~ "Count Week",
              is.na(field_hours) ~ "Missing Survey Data",
              .default = "Count Day"
            )
          )

        # Create interactive plot
        # for y-axis scale
        y_max <- max(species_data$Count_Plot, na.rm = TRUE)

        if (y_max == 0) {
          y_min <- -0.05 # or some small fixed value
          y_max <- 0.5 # small positive value to create visible range
        } else {
          y_min <- -0.05 * y_max
          y_max <- max(species_data$Count_Plot, na.rm = TRUE) * 1.1
        }

        plot_ly(type = 'scatter', mode = 'markers') %>%
          add_trend(trend()) %>%
          add_trace(
            data = filter(species_data, Count_Week != "Missing Survey Data"),
            x = ~Year,
            y = ~Count_Plot,
            marker = list(
              size = 8,
              symbol = ~ case_when(
                Count_Week == "Count Week" ~ "circle",
                Count_Week == "Count Day" ~ "circle",
                Count_Week == "Missing Survey Data" ~ "None"
              ),
              color = ~ case_when(
                Count_Week == "Count Week" ~ "red",
                Count_Week == "Count Day" ~ "#1f77b4",
                Count_Week == "Missing Survey Data" ~ "black"
              )
            )
          ) %>%
          mark_missing_effort(
            filter(species_data, Count_Week == "Missing Survey Data")
          ) %>%
          add_lines(
            data = filter(species_data, Count_Week != "Missing Survey Data"),
            x = ~Year,
            y = ~Count_Plot,
            line = list(color = 'grey')
          ) %>%
          layout(
            title = list(
              text = rate_title,
              font = list(family = "Arial Black", size = 15),
              xanchor = "center",
              yanchor = "top",
              pad = list(t = 30) # leaves room for the toolbar above
            ),
            margin = list(t = 85),
            xaxis = list(title = "Year"),
            yaxis = list(title = if (field_only) "Field Birds/Field Hour" else "Count/Field Hour", range = c(y_min, y_max)),
            showlegend = FALSE
          )
      }
    }
  })

  output$effortPlot <- renderPlotly({
    # Determine which effort metric to plot
    effort_data <- effort_long %>% filter(effort_type == input$effort_type)

    # for y-axis scale
    y_max <- max(effort_data$Value, na.rm = TRUE)

    if (y_max == 0) {
      y_min <- -0.05 # or some small fixed value
      y_max <- 0.5 # small positive value to create visible range
    } else {
      y_min <- -0.05 * y_max
      y_max <- max(effort_data$Value, na.rm = TRUE) * 1.1
    }

    # Create interactive plot
    suppressWarnings({
      plot_ly(type = 'scatter', mode = 'markers') %>%
        add_trace(
          data = effort_data,
          x = ~Year,
          y = ~Value,
          marker = list(size = 8, color = "#1f77b4")
        ) %>%
        add_trace(
          data = filter(effort_data, is.na(Value)),
          x = ~Year,
          y = 0,
          marker = list(size = 8, color = "black", symbol = "circle-open")
        ) %>%
        add_lines(
          data = effort_data,
          x = ~Year,
          y = ~Value,
          line = list(color = 'grey'),
          connectgaps = TRUE
        ) %>%
        layout(
          title = list(
            text = paste0("Annual Search Effort<br>", input$effort_type),
            font = list(family = "Arial Black", size = 15),
            xanchor = "center",
            yanchor = "top",
            pad = list(t = 30) # leaves room for the toolbar above
          ),
            margin = list(t = 85),
          xaxis = list(
            title = "Year",
            range = c(min(effort_data$Year) - 2, max(effort_data$Year) + 2)
          ),
          yaxis = list(
            title = paste(input$effort_type),
            range = c(y_min, y_max)
          ),
          showlegend = FALSE
        ) %>%
        chart_tools(paste("fairbanks-cbc", input$effort_type))
    })
  })

  output$trendNote <- renderUI({
    if (input$data_type != "Raw Count") {
      trend_note(trend(), input$data_type == "Field Birds")
    }
  })

  output$redPointNote <- renderUI({
    species_data <- cbc_long %>%
      filter(Species == input$species, Count == -1)

    if (nrow(species_data) > 0) {
      tags$p(
        "Red points denote years where this species was observed during count week, but not on the official count day."
      )
    } else {
      NULL
    }
  })

  output$redpollNote <- renderUI({
    if (input$species == "Redpoll") {
      tags$p(
        "In July 2024, the American Ornithological Society announced the lumping of the Hoary Redpoll into the Common Redpoll. Thus, prior CBC records have been lumped into a combined total. Click on the defunct species names to toggle prior reporting breakdowns."
      )
    } else {
      NULL
    }
  })

  output$obseffortNote <- renderUI({
    if (input$data_type == "Field Birds") {
      tags$p("Only birds seen in the field, not at feeders, per hour spent in the field. The published count sheets separate the two from 2003 on. Birds seen only in count week are shown as 0.")
    } else if (input$data_type == "Count/Survey Hours") {
      tags$p("Field hours are hours spent looking for birds by car, foot, ski, snowshoe or other means, not at feeders. Unfilled points denote years without field hours.")
    } else {
      NULL
    }
  })

  output$effortNote <- renderUI({
    tags$p("Unfilled points denote years search effort data is missing.")
  })

  observeEvent(input$link_to_releases, {
    updateTabItems(session, inputId = "tabs", "releases")
  })

  observeEvent(input$link_to_obs, {
    updateTabItems(session, inputId = "tabs", "obs")
  })
}

shinyApp(ui, server, enableBookmarking = "url")
