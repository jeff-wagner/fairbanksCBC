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
species_trends <- load_species_trends() # saved results. See R/cbc_trends.R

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
dropdown_datatype <- c(
  "Raw Count" = "Raw Count",
  "Birds/Field Hour (2003 on)" = "Field Birds"
)

# Plain names for the effort measures; the values match the data file
dropdown_effort <- c(
  "Field hours" = "field_hours",
  "Total hours" = "total_hours",
  "Hours by car" = "hours_car",
  "Hours on foot" = "hours_foot",
  "Hours by ski or snowshoe" = "hours_ski_snowshoe",
  "Hours by other means" = "hours_other",
  "Hours at feeders" = "hours_feeder",
  "Total miles" = "total_miles",
  "Miles by car" = "miles_car",
  "Miles on foot" = "miles_foot",
  "Miles by ski or snowshoe" = "miles_ski_snowshoe",
  "Miles by other means" = "miles_other",
  "Participants" = "participants",
  "Parties" = "parties",
  "Published birds per hour" = "avg_bird/hr",
  "Published birds per participant" = "avg_bird/participant"
)
stopifnot(setequal(dropdown_effort, effort_long$effort_type))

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
        "Release Notes & Methods",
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
            div(
              plotlyOutput("cbcPlot") %>%
                shinycssloaders::withSpinner(color = UP_COLOR),
              uiOutput("trendNote"),
              uiOutput("redpollNote"),
              uiOutput("fieldNote"),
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
            choices = dropdown_effort,
            selected = NULL,
            multiple = FALSE,
            selectize = TRUE
          )
        )),
        div(
          plotlyOutput("effortPlot") %>%
            shinycssloaders::withSpinner(color = UP_COLOR),
          downloadButton("download_effort", "Download all effort data (CSV)")
        )
      ),
      tabItem(tabName = "review", reviewUI("review", count_years(cbc_long))),
      tabItem(tabName = "records", recordsUI("records")),
      tabItem(tabName = "watch", watchUI("watch", next_count)),
      tabItem(tabName = "areas", areasUI("areas", areas$birds)),
      tabItem(
        tabName = "releases",
        tabsetPanel(
          id = "releases_tab",
          tabPanel("Release Notes", value = "notes", includeMarkdown("www/releases.Rmd")),
          tabPanel("Modeling Methods", value = "methods", includeMarkdown("www/methods.Rmd"))
        )
      )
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

  compareServer("compare", cbc_long, field_long)

  changesServer("changes", species_trends$trends)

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
    areas = c("areas-species", "areas-show"),
    records = "records-rare",
    effort = "effort_type",
    releases = "releases_tab"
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
    # Links to the former per-hour graphs, which included birds at feeders, open
    # the field birds graphs
    if (isTRUE(state$input$data_type == "Count/Survey Hours")) {
      updateSelectInput(session, "data_type", selected = "Field Birds")
    }
    if (isTRUE(state$input[["compare-metric"]] == "Count/Survey Hours")) {
      updateSelectInput(session, "compare-metric", selected = "Field Birds")
    }
  })

  # Trend line for the per-hour graph; NULL if the model leaves the species out
  trend <- reactive({
    if (input$data_type == "Field Birds") {
      species_trend(species_trends, input$species)
    }
  })

  output$cbcPlot <- renderPlotly({
    field_only <- input$data_type == "Field Birds"
    data <- if (field_only) field_long else cbc_long
    # Birds seen only in count week (-1) are drawn at 0 and marked
    data$Value <- pmax(data$Count, 0)
    if (field_only) {
      data$Value <- data$Value / data$field_hours
    }
    measure <- if (field_only) "Birds per field hour" else "Birds counted"
    parts <- if (input$species == "Redpoll") setdiff(redpoll_species, "Redpoll")
    species_chart(data, input$species, measure, trend(), parts)
  })

  output$effortPlot <- renderPlotly({
    effort_chart(
      effort_long[effort_long$effort_type == input$effort_type, ],
      names(dropdown_effort)[dropdown_effort == input$effort_type]
    )
  })

  output$trendNote <- renderUI({
    if (input$data_type == "Field Birds") {
      trend_note(trend())
    }
  })

  output$redpollNote <- renderUI({
    if (input$species == "Redpoll") {
      tags$p(
        class = "cbc-note",
        "Common and Hoary Redpolls were combined into one species in 2024, so earlier records are added together here. Click a name in the legend to see how they were reported."
      )
    } else {
      NULL
    }
  })

  output$fieldNote <- renderUI({
    if (input$data_type == "Field Birds") {
      tags$p(class = "cbc-note", "Birds at feeders are left out. Birds seen only in count week are shown as 0.")
    }
  })

  observeEvent(input$link_to_releases, {
    updateTabItems(session, inputId = "tabs", "releases")
  })

  observeEvent(input$link_to_obs, {
    updateTabItems(session, inputId = "tabs", "obs")
  })
}

shinyApp(ui, server, enableBookmarking = "url")
