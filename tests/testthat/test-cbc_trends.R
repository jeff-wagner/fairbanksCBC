# Run from the app folder with: testthat::test_dir("tests/testthat")
app <- file.path("..", "..")
for (f in c("cbc_data.R", "cbc_summaries.R", "cbc_trends.R")) {
  source(file.path(app, "R", f))
}
field <- load_cbc_data(file.path(app, "data"))$field
saved <- load_species_trends(file.path(app, "data"))

test_that("the saved trends were fitted to the current counts", {
  field <- identified_species(field)
  birds <- count_matrix(field)
  found <- rowSums(birds > 0)
  refit <- "Counts or field hours changed. Run: Rscript data-raw/fit_trends.R"
  expect_setequal(saved$trends$Species, names(found)[found >= 5])
  expect_equal(sort(unique(saved$lines$Year)), sort(unique(field$Year)), info = refit)

  row <- match(
    paste(saved$lines$Species, saved$lines$Year), paste(field$Species, field$Year)
  )
  expect_equal(saved$lines$Birds, pmax(field$Count[row], 0), info = refit)
  expect_equal(
    saved$lines$FieldHours, field$field_hours[row],
    tolerance = 1e-6, info = refit
  )
})

test_that("saved trends are complete and make sense", {
  t <- saved$trends
  expect_false(anyNA(t))
  expect_true(all(t$Low < t$RatioPerDecade & t$RatioPerDecade < t$High))
  expect_equal(t$ProbIncrease >= 0.5, t$RatioPerDecade >= 1)
  # The line rises or falls by about the trend. Both are medians, so use the
  # species with the narrowest interval
  best <- which.min(t$High / t$Low)
  line <- species_trend(saved, t$Species[best])$line
  first <- line[which.min(line$Year), ]
  last <- line[which.max(line$Year), ]
  expect_equal(
    (last$Fit / first$Fit)^(10 / (last$Year - first$Year)),
    t$RatioPerDecade[best],
    tolerance = 0.05
  )
})

test_that("species the model leaves out have no trend", {
  expect_null(species_trend(saved, "Total (all species)"))
})

test_that("trends are called clear, likely or unclear", {
  expect_equal(
    trend_call(
      low = c(1.1, 0.9, 0.7, 0.4, 0.3),
      high = c(3, 3, 1.6, 1.1, 0.9),
      prob_increase = c(0.98, 0.96, 0.6, 0.04, 0.01)
    ),
    c(
      "Clear increase", "Likely increase", "Unclear", "Likely decrease",
      "Clear decrease"
    )
  )
})

test_that("chances are put into words", {
  expect_equal(
    chance_words(c(0.954, 0.034, 0.999)),
    c("95% chance of an increase", "96% chance of a decrease", "over 99% chance of an increase")
  )
})
