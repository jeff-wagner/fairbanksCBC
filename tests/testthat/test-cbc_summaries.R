# Run from the app folder with: testthat::test_dir("tests/testthat")
source(file.path("..", "..", "R", "cbc_summaries.R"))

years <- 2001:2020
make <- function(species, counts, hours = rep(10, length(years))) {
  data.frame(
    Species = species,
    Year = years,
    Count = counts,
    field_hours = hours
  )
}
birds <- rbind(
  make("Raven", c(rep(10, 19), 50)), # new high in 2020
  make("Magpie", c(rep(5, 19), -1)), # count week only in 2020
  make("Creeper", c(rep(2, 19), 0)), # missed in 2020
  make("Sparrow", c(rep(0, 19), 1)), # first record in 2020
  make("Murre", c(-1, rep(0, 19))), # only ever count week
  make("Duck sp.", rep(3, 20)),
  make("Hoary Redpoll", rep(3, 20)),
  make("Total (all species)", rep(99, 20))
)

test_that("only identified species are counted", {
  expect_setequal(
    unique(identified_species(birds)$Species),
    c("Raven", "Magpie", "Creeper", "Sparrow", "Murre")
  )
})

test_that("year review finds highs, misses, firsts and count-week birds", {
  r <- year_review(birds, 2020)
  expect_equal(r$n_species, 2)
  expect_equal(r$n_count_week, 1)
  expect_equal(r$highs$Species, "Raven")
  expect_equal(r$highs$Previous, 10)
  expect_equal(r$firsts$Species, "Sparrow")
  expect_setequal(r$misses$Species, c("Magpie", "Creeper"))
  expect_equal(r$misses$CountWeek[r$misses$Species == "Magpie"], TRUE)
})

test_that("early years do not report records", {
  r <- year_review(birds, 2001)
  expect_false(r$enough_history)
  expect_equal(nrow(r$highs) + nrow(r$firsts) + nrow(r$misses), 0)
})

test_that("records handle count-week-only species and ties", {
  r <- species_records(birds)
  murre <- r[r$Species == "Murre", ]
  expect_equal(murre$CountDays, 0)
  expect_true(is.na(murre$High))
  expect_equal(c(murre$First, murre$Last), c(2001, 2001))
  expect_equal(r$HighYear[r$Species == "Raven"], 2020)
  expect_true(r$HighTied[r$Species == "Creeper"])
})

test_that("watch list groups by recent frequency", {
  w <- watch_list(birds)
  expect_equal(w$Group[w$Species == "Magpie"], "Expected")
  expect_equal(w$Group[w$Species == "Sparrow"], "Rare")
  expect_false("Murre" %in% w$Species)
})

test_that("changes skip counts without effort data", {
  hours <- c(NA, rep(10, 19), 10)
  yrs <- 2000:2020
  d <- data.frame(
    Species = "Nuthatch",
    Year = yrs,
    Count = c(999, rep(1, 10), rep(4, 10)),
    field_hours = hours
  )
  ch <- species_changes(d)
  expect_equal(ch$Ratio, 4)
  expect_equal(ch$Change, "Increasing")
  expect_equal(attr(ch, "early"), c(2001, 2010))
})

test_that("changes give a range, allow for many species and mark absences", {
  hours <- rep(c(50, 100), each = 10)
  noisy <- c(3, 0, 9, 1, 5, 2, 8, 0, 4, 6)
  d <- do.call(rbind, list(
    make("Steady", rep(c(20, 40), each = 10), hours), # same birds per hour
    make("Doubled", rep(c(20, 80), each = 10), hours),
    make("Noisy", c(noisy, 3 * noisy), hours),
    make("New", rep(c(0, 5), each = 10), hours),
    make("Gone", rep(c(5, 0), each = 10), hours)
  ))
  ch <- species_changes(d)
  row <- function(s) ch[ch$Species == s, ]
  expect_equal(row("Steady")$Ratio, 1)
  expect_equal(row("Doubled")$Ratio, 2)
  expect_true(row("Doubled")$Low < 2 && row("Doubled")$High > 2)
  expect_equal(row("Doubled")$Change, "Increasing")
  expect_equal(row("Noisy")$Change, "Unclear")
  expect_equal(row("New")$Change, "Only in latest")
  expect_equal(row("Gone")$Change, "Only in earlier")
  expect_true(all(ch$AdjustedP >= ch$P, na.rm = TRUE))
})

test_that("recent mean needs a full set of previous counts", {
  v <- setNames(1:12, 2001:2012)
  expect_equal(recent_mean(v, 2012), mean(2:11))
  expect_true(is.na(recent_mean(v, 2005)))
})

test_that("colour slots stay put when a species is removed", {
  s <- assign_slots(integer(), c("A", "B", "C"))
  s <- assign_slots(s, c("B", "C"))
  expect_equal(s, c(B = 2, C = 3))
  expect_equal(assign_slots(s, c("B", "C", "D"))[["D"]], 1)
})

test_that("species trends recover a known change and allow for runs of years", {
  year <- 1995:2025
  trend <- function(birds) {
    species_trend(data.frame(Year = year, Count = birds, field_hours = 100))
  }
  doubling <- round(50 * 2^((year - 2010) / 10))
  t <- trend(doubling)
  expect_equal(t$ratio, 2, tolerance = 0.02)
  expect_equal(trend_direction(t$low, t$high), "Increasing")
  expect_equal(nrow(t$line), 31)

  # The same ups and downs give a wider range when good years come together
  mixed <- trend(50 + 20 * rep(c(1, -1), length.out = 31))
  runs <- trend(50 + 20 * rep(c(1, -1), each = 4, length.out = 31))
  expect_gt(log(runs$high / runs$low), 1.4 * log(mixed$high / mixed$low))
})

test_that("species trends need 10 counts with birds, and skip gaps in effort", {
  d <- data.frame(
    Year = 2001:2020, Count = rep(c(-1, 4), c(11, 9)), field_hours = 10
  )
  expect_null(species_trend(d))
  d$Count <- 4
  d$field_hours[1:5] <- NA
  expect_equal(species_trend(d)$line$Year, 2006:2020)
  expect_null(species_trend(d, from = 2015))
})

test_that("ratios are put into words", {
  expect_equal(
    ratio_words(c(0.6, 1, 1.3, 2.54, 12.2)),
    c("down 40%", "no change", "up 30%", "2.5 times", "12 times")
  )
})
