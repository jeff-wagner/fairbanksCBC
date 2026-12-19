# Photo, guide link and quick facts shown beside a species' graph

species_card <- function(species, info, records) {
  i <- info[info$Species == species, ]
  if (!nrow(i)) {
    return(NULL) # totals and birds not identified to species
  }
  r <- records[records$Species == species, ]
  tags$div(
    class = "cbc-card",
    if (nzchar(i$Photo)) {
      tags$figure(
        tags$img(src = paste0("species/", i$Photo), alt = species),
        tags$figcaption(
          "Photo: ",
          tags$a(href = i$SourceURL, target = "_blank", rel = "noopener", i$Credit),
          paste0(" (", i$License, ")")
        )
      )
    },
    tags$div(
      class = "cbc-card-text",
      tags$h3(species),
      if (nrow(r)) {
        tags$ul(
          tags$li(paste0("Found on ", r$CountDays, " count days")),
          tags$li(paste0("First recorded ", r$First, ", last recorded ", r$Last)),
          if (!is.na(r$High)) {
            tags$li(paste0("High count: ", format_number(r$High), " (", r$HighYear, ")"))
          }
        )
      },
      tags$a(
        href = i$GuideURL, target = "_blank", rel = "noopener",
        paste("Learn more on", i$Guide), icon("up-right-from-square")
      )
    )
  )
}
