# ---------------------------------------------------------------------------
# Reading the data files. Kept apart from app.R so the tests can check the
# same data that the app shows.
# ---------------------------------------------------------------------------

# Hours spent looking for birds away from feeders. These are the effort measure
# for every per-hour figure in the app: they are recorded the same way in all
# years, while `total_hours` includes feeder hours in some years and not others.
FIELD_HOURS <- c("hours_car", "hours_foot", "hours_ski_snowshoe", "hours_other")

read_wide <- function(file) {
  # The files start with a byte order mark, which Excel adds
  read.csv(file, check.names = FALSE, fileEncoding = "UTF-8-BOM")
}

# One value per year: the sum of the field hours, or NA if none were recorded
field_hours <- function(effort) {
  m <- as.matrix(effort[match(FIELD_HOURS, effort$effort_type), -1])
  ifelse(colSums(!is.na(m)) == 0, NA, colSums(m, na.rm = TRUE))
}

# Returns `counts` (one row per species and year) and `effort` (one row per
# effort type and year), with field_hours added to both
load_cbc_data <- function(dir = "data") {
  counts <- read_wide(file.path(dir, "cbc_data_counts.csv"))
  effort <- read_wide(file.path(dir, "cbc_data_effort.csv"))
  hours <- field_hours(effort)
  effort <- rbind(
    effort,
    data.frame(effort_type = "field_hours", t(hours), check.names = FALSE)
  )

  # Add a row for lumped redpolls
  parts <- c("Redpoll sp.", "Common Redpoll (Now Redpoll)", "Hoary Redpoll")
  redpoll <- counts[counts$Species %in% parts, ]
  counts <- rbind(
    data.frame(Species = "Redpoll", t(colSums(redpoll[-1])), check.names = FALSE),
    counts
  )
  counts$Species[counts$Species == "Common Redpoll (Now Redpoll)"] <- "Common Redpoll"

  # Reshape to long format
  long <- function(data, id, value) {
    d <- tidyr::pivot_longer(
      data, cols = -tidyr::all_of(id), names_to = "Year", values_to = value
    )
    d$Year <- as.integer(d$Year)
    d
  }
  effort_long <- long(effort[order(effort$effort_type), ], "effort_type", "Value")
  counts_long <- long(counts, "Species", "Count")

  # Years without effort data stay NA so they are never mistaken for true zeros
  for (type in c("total_hours", "field_hours")) {
    e <- effort_long[effort_long$effort_type == type, ]
    counts_long[[type]] <- e$Value[match(counts_long$Year, e$Year)]
  }
  counts_long$Count_per_hour <- counts_long$Count / counts_long$field_hours

  list(counts = counts_long, effort = effort_long)
}
