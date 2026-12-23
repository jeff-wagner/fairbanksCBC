# What to Look For tab: printable checklist for the next count

watchUI <- function(id, next_year) {
  ns <- NS(id)
  tagList(
    h2(paste("What to Look For in", next_year)),
    p(
      class = "no-print",
      "Species grouped by how many of the last 10 counts recorded them, on count day or in count week. Print it and take it along!"
    ),
    div(
      class = "cbc-actions no-print",
      tags$button(
        type = "button",
        class = "btn btn-default cbc-print",
        onclick = "window.print()",
        icon("print"), "Print checklist"
      ),
      downloadButton(ns("download"), "Download list (CSV)")
    ),
    # Printed too, for observers who take the list along
    div(
      class = "cbc-callout",
      p(tags$strong("Log every species you find, whether or not it is listed here.")),
      p("This is an incomplete checklist of recent, possible and likely birds, based only on the last 10 counts. Common, rare or unexpected, every bird is worth recording.")
    ),
    uiOutput(ns("lists")),
    div(
      class = "print-only",
      p("Other species: ____________________________________________"),
      p("Observer: ____________________   Area: ____________________   Hours: __________")
    ),
    p(
      class = "cbc-note",
      "\"Typical\" is the middle (median) count on count days when the species was found."
    )
  )
}

watchServer <- function(id, cbc_long) {
  moduleServer(id, function(input, output, session) {
    birds <- watch_list(cbc_long)
    groups <- c(
      Expected = "Expected: 7 or more of the last 10 counts",
      Possible = "Possible: 3 to 6 of the last 10 counts",
      Rare = "Rare: 1 or 2 of the last 10 counts"
    )

    output$lists <- renderUI({
      tags$div(
        class = "cbc-checklist",
        lapply(names(groups), function(g) {
          b <- birds[birds$Group == g, ]
          b <- b[order(b$Species), ]
          tags$div(
            class = "cbc-check-group",
            tags$h3(groups[[g]]),
            simple_table(
              data.frame(
                ` ` = rep("\u2610", nrow(b)),
                Species = b$Species,
                Counts = sprintf("%d of 10", as.integer(b$Seen)),
                Typical = format_number(b$Typical),
                `Last seen` = b$Last,
                check.names = FALSE
              ),
              "None."
            )
          )
        })
      )
    })

    output$download <- csv_download(function() "what-to-look-for", function() {
      setNames(birds, c("Species", "CountsOfLast10", "TypicalCount", "LastYear", "Group"))
    })
  })
}
