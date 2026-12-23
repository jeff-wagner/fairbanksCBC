# Checks the real data files. Run after adding a new count year.
app <- file.path("..", "..")
source(file.path(app, "R", "cbc_data.R"))
source(file.path(app, "R", "cbc_areas.R"))
source(file.path(app, "R", "cbc_summaries.R"))
raw_counts <- read_wide(file.path(app, "data", "cbc_data_counts.csv"))
raw_effort <- read_wide(file.path(app, "data", "cbc_data_effort.csv"))
cbc <- load_cbc_data(file.path(app, "data"))

test_that("both files have the same count years, in order", {
  years <- as.integer(names(raw_counts)[-1])
  expect_equal(names(raw_effort)[-1], names(raw_counts)[-1])
  expect_equal(years, setdiff(1964:max(years), 1967)) # no 1967 count
})

test_that("counts are whole numbers, or -1 for count week", {
  values <- unlist(raw_counts[-1])
  expect_true(is.numeric(values))
  values <- values[!is.na(values)]
  expect_true(all(values >= -1 & values == round(values)))
  expect_false(anyNA(raw_counts[[ncol(raw_counts)]])) # newest year is complete
})

test_that("effort values are numbers and none are negative", {
  values <- unlist(raw_effort[-1])
  expect_true(is.numeric(values))
  expect_true(all(values >= 0, na.rm = TRUE))
})

test_that("species are listed once, and each has a photo and guide entry", {
  expect_equal(anyDuplicated(raw_counts$Species), 0)
  info <- read.csv(file.path(app, "data", "species_info.csv"), encoding = "UTF-8")
  expect_setequal(
    setdiff(unique(identified_species(cbc$counts)$Species), info$Species),
    character()
  )
})

test_that("totals add up, apart from the known issues", {
  known <- read.csv(test_path("known-data-issues.csv"))
  found <- data_issues(cbc$counts, cbc$effort)
  new <- !paste(found$Year, found$Check) %in% paste(known$Year, known$Check)
  expect_equal(paste0(found$Year, ": ", found$Detail)[new], character())
})

test_that("the checks catch the slips they are meant for", {
  slip <- function(file, row, value) {
    i <- cbc[[file]][[1]] == row & cbc[[file]]$Year == 2019
    cbc[[file]][[3]][i] <- value
    d <- data_issues(cbc$counts, cbc$effort)
    d$Check[d$Year == 2019]
  }
  expect_equal(slip("counts", "Common Raven", 9), "species total")
  expect_equal(slip("effort", "miles_car", 55), "miles total")
  expect_equal(
    slip("effort", "hours_feeder", 0), c("hours total", "zero feeder hours")
  )
})

test_that("field hours leave out feeders and stay blank when not recorded", {
  h <- setNames(cbc$effort$Value, paste(cbc$effort$effort_type, cbc$effort$Year))
  expect_equal(h[["field_hours 2011"]], 67 + 38 + 8 + 6)
  expect_true(is.na(h[["field_hours 1992"]])) # only feeder hours that year
})

test_that("count area files are complete and agree with the yearly totals", {
  counts <- read.csv(file.path(app, "data", "cbc_area_counts.csv"))
  effort <- read.csv(file.path(app, "data", "cbc_area_effort.csv"))
  newest <- max(cbc$counts$Year)
  expect_true(all(table(effort$Year) == 9))
  expect_equal(sort(unique(effort$Year)), 2003:newest)
  expect_equal(sort(unique(counts$Year)), 2003:newest)
  expect_setequal(setdiff(counts$Area, effort$Area), character())
  expect_setequal(setdiff(counts$Species, raw_counts$Species), character())
  expect_equal(anyDuplicated(counts[c("Year", "Area", "Species")]), 0)

  # Each species' yearly count is the sum of its areas
  known <- read.csv(test_path("known-data-issues.csv"))
  known <- known$Year[known$Check == "area totals"]
  yearly <- to_long(raw_counts, "Species", "Count")
  yearly <- yearly[
    yearly$Year >= 2003 & !yearly$Year %in% known &
      yearly$Species != "Total (all species)",
  ]
  sums <- tapply(
    counts$Field + counts$Feeder, paste(counts$Species, counts$Year), sum
  )
  sums <- sums[paste(yearly$Species, yearly$Year)]
  sums[is.na(sums)] <- 0
  differs <- pmax(yearly$Count, 0) != sums
  expect_equal(paste(yearly$Species, yearly$Year)[differs], character())
})

test_that("all birds in the area data match the field totals", {
  b <- load_area_data(file.path(app, "data"))$birds
  b <- b[b$Species == ALL_BIRDS, ]
  total <- cbc$field[cbc$field$Species == "Total (all species)", ]
  expect_equal(
    as.vector(tapply(b$Birds, b$Year, sum)), total$Count[order(total$Year)]
  )
  expect_false(ALL_BIRDS %in% area_trend_species(b))
})

test_that("the map has an outline and a label for every count area", {
  a <- load_area_data(file.path(app, "data"))
  expect_setequal(a$shapes$Area[a$shapes$Kind == "label"], a$birds$Area)
  expect_setequal(a$shapes$Area[a$shapes$Kind == "edge"], a$birds$Area)
})

test_that("field-only counts leave out feeders and areas without hours", {
  f <- cbc$field
  get <- function(s, y) f[f$Species == s & f$Year == y, ]
  expect_equal(get("Red-breasted Nuthatch", 2024)$Count, 11) # 57 more at feeders
  expect_equal(get("Red-breasted Nuthatch", 2024)$field_hours, 135.75)
  # No hours were recorded for Ester in 2022, so its 870 birds are left out
  expect_equal(get("Total (all species)", 2022)$Count, 5772 - 870)
})
