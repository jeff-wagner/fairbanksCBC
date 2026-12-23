# ---------------------------------------------------------------------------
# Field birds by count area (2003 on), for the Count Areas tab.
# ---------------------------------------------------------------------------

# All field birds together, including those not identified to species
ALL_BIRDS <- "All birds"

# `birds`: one row per identified species (or ALL_BIRDS), year and area with
#   field hours, zeros included.
# `shapes`: outline and label point of each area, in km from the circle's center.
load_area_data <- function(dir = "data") {
  counts <- read.csv(file.path(dir, "cbc_area_counts.csv"))
  effort <- read.csv(file.path(dir, "cbc_area_effort.csv"))
  effort <- effort[!is.na(effort$FieldHours), c("Year", "Area", "FieldHours")]
  counts$Species[grepl("Redpoll", counts$Species)] <- "Redpoll"
  all <- counts
  all$Species <- ALL_BIRDS
  counts <- rbind(counts[!grepl(" sp\\.$", counts$Species), ], all)
  counts <- counts[counts$Field > 0, ]
  counts <- stats::aggregate(Field ~ Species + Year + Area, counts, sum)

  birds <- merge(effort, data.frame(Species = unique(counts$Species)))
  key <- function(d) paste(d$Species, d$Year, d$Area)
  birds$Birds <- counts$Field[match(key(birds), key(counts))]
  birds$Birds[is.na(birds$Birds)] <- 0
  list(
    birds = birds,
    shapes = read.csv(file.path(dir, "cbc_area_shapes.csv"))
  )
}

# Species found often enough to compare trends among areas: in at least half of
# all the area counts. All birds together are left out: redpolls and ravens are
# more than half of them, so their trend would hide what other species do.
area_trend_species <- function(birds) {
  birds <- birds[birds$Species != ALL_BIRDS, ]
  found <- tapply(birds$Birds > 0, birds$Species, mean)
  sort(names(found)[found >= 0.5])
}

# Birds per field hour in each area over the latest counts
area_rates <- function(birds, species, n = RECENT_COUNTS) {
  d <- birds[birds$Species == species, ]
  years <- utils::tail(sort(unique(d$Year)), n)
  d <- d[d$Year %in% years, ]
  out <- stats::aggregate(cbind(Birds, FieldHours) ~ Area, d, sum)
  out$Rate <- out$Birds / out$FieldHours
  attr(out, "years") <- range(years)
  out
}

# Change per decade in birds per field hour in each area. One area on its own
# has too few hours a year for a steady estimate, so a single model covers all
# of them: each area has its own level and trend, but trends are drawn towards
# the average as far as the data call for it. Years have a shared effect, for
# good and bad years across Fairbanks. The intervals are approximate 95% credible
# intervals.
# In simulations with data like these they held an area's true trend 88-98% of
# the time. Year effects are treated as independent: in the species compared,
# their correlation from one count to the next is 0.2 at most.
area_trends <- function(birds, species) {
  d <- birds[birds$Species == species, ]
  d$Area <- factor(d$Area)
  d$YearEffect <- factor(d$Year)
  d$Decade <- (d$Year - mean(range(d$Year))) / 10
  fit <- mgcv::gam(
    Birds ~ Decade + s(Area, bs = "re") + s(Area, Decade, bs = "re") +
      s(YearEffect, bs = "re") + offset(log(FieldHours)),
    family = mgcv::nb(), data = d, method = "REML"
  )
  areas <- levels(d$Area)
  at <- function(decade) {
    stats::predict(
      fit, type = "lpmatrix",
      newdata = data.frame(
        Area = factor(areas, areas), YearEffect = d$YearEffect[1],
        FieldHours = 1, Decade = decade
      )
    )
  }
  x <- at(1) - at(0) # what one decade adds, on the log scale
  average <- as.numeric(names(stats::coef(fit)) == "Decade")
  x <- rbind(x, average)
  b <- drop(x %*% stats::coef(fit))
  se <- sqrt(rowSums((x %*% stats::vcov(fit, unconditional = TRUE)) * x))
  out <- data.frame(
    Area = c(areas, "Average area"),
    Ratio = exp(b), Low = exp(b - 1.96 * se), High = exp(b + 1.96 * se),
    row.names = NULL
  )
  out$Change <- trend_direction(out$Low, out$High)
  attr(out, "years") <- range(d$Year)
  out
}
