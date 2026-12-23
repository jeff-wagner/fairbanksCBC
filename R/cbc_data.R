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
# effort type and year), with field_hours added to both, and `field` (see below)
load_cbc_data <- function(dir = "data") {
  counts <- read_wide(file.path(dir, "cbc_data_counts.csv"))
  effort <- read_wide(file.path(dir, "cbc_data_effort.csv"))
  hours <- field_hours(effort)
  effort <- rbind(
    effort,
    data.frame(effort_type = "field_hours", t(hours), check.names = FALSE)
  )

  effort_long <- to_long(effort[order(effort$effort_type), ], "effort_type", "Value")
  counts_long <- to_long(lump_redpolls(counts), "Species", "Count")

  # Years without effort data stay NA so they are never mistaken for true zeros
  for (type in c("total_hours", "field_hours")) {
    e <- effort_long[effort_long$effort_type == type, ]
    counts_long[[type]] <- e$Value[match(counts_long$Year, e$Year)]
  }
  counts_long$Count_per_hour <- counts_long$Count / counts_long$field_hours

  list(
    counts = counts_long,
    effort = effort_long,
    field = load_field_counts(dir, counts$Species)
  )
}

# Birds seen in the field, leaving out those counted at feeders, in the same
# layout as `counts`. The published sheets split them from 2003 on, by count
# area. An area with no field hours recorded is left out of both the birds and
# the hours for that year. Count-week birds are not included.
load_field_counts <- function(dir, species) {
  counts <- read.csv(file.path(dir, "cbc_area_counts.csv"))
  effort <- read.csv(file.path(dir, "cbc_area_effort.csv"))
  effort <- effort[!is.na(effort$FieldHours), ]
  counts <- counts[
    paste(counts$Year, counts$Area) %in% paste(effort$Year, effort$Area),
  ]
  years <- sort(unique(effort$Year))
  birds <- tapply(
    counts$Field,
    list(factor(counts$Species, species), factor(counts$Year, years)),
    sum
  )
  birds[is.na(birds)] <- 0
  birds["Total (all species)", ] <- colSums(birds)
  wide <- data.frame(Species = species, birds, check.names = FALSE, row.names = NULL)
  out <- to_long(lump_redpolls(wide), "Species", "Count")
  hours <- tapply(effort$FieldHours, effort$Year, sum)
  out$total_hours <- NA_real_
  out$field_hours <- as.vector(hours[as.character(out$Year)])
  out$Count_per_hour <- out$Count / out$field_hours
  out
}

# Add a row for all redpolls together, and use the short name for Common Redpoll
lump_redpolls <- function(counts) {
  parts <- c("Redpoll sp.", "Common Redpoll (Now Redpoll)", "Hoary Redpoll")
  redpoll <- counts[counts$Species %in% parts, ]
  counts <- rbind(
    data.frame(Species = "Redpoll", t(colSums(redpoll[-1])), check.names = FALSE),
    counts
  )
  counts$Species[counts$Species == "Common Redpoll (Now Redpoll)"] <- "Common Redpoll"
  counts
}

to_long <- function(data, id, value) {
  d <- tidyr::pivot_longer(
    data, cols = -tidyr::all_of(id), names_to = "Year", values_to = value
  )
  d$Year <- as.integer(d$Year)
  d
}
