source(file.path("..", "..", "R", "cbc_summaries.R"))
source(file.path("..", "..", "R", "cbc_areas.R"))

# Area A gains, area B loses, and a rare bird turns up once
set.seed(1)
birds <- expand.grid(Year = 2003:2025, Area = LETTERS[1:6])
birds$Species <- "Raven"
birds$FieldHours <- 10
slope <- c(A = 0.9, B = -0.9, C = 0, D = 0, E = 0, F = 0)[as.character(birds$Area)]
birds$Birds <- rpois(nrow(birds), 40 * exp(slope * (birds$Year - 2014) / 10))
rare <- transform(birds, Species = "Murre", Birds = as.numeric(seq_along(Birds) == 1))
birds <- rbind(birds, rare)

test_that("only species found in half the area counts get trends", {
  expect_equal(area_trend_species(birds), "Raven")
})

test_that("rates pool the birds and hours of the latest counts", {
  r <- area_rates(birds, "Raven")
  a <- birds[birds$Species == "Raven" & birds$Area == "A" & birds$Year >= 2016, ]
  expect_equal(r$Rate[r$Area == "A"], sum(a$Birds) / 100)
  expect_equal(attr(r, "years"), c(2016, 2025))
})

test_that("area trends find the areas that differ", {
  t <- area_trends(birds, "Raven")
  expect_equal(t$Change[t$Area == "A"], "Increasing")
  expect_equal(t$Change[t$Area == "B"], "Decreasing")
  expect_true(all(t$Low < t$Ratio & t$Ratio < t$High))
  expect_equal(t$Ratio[t$Area == "A"], exp(0.9), tolerance = 0.15)
  expect_true("Average area" %in% t$Area)
})
