# Trends per decade for each species, from the Bayesian model fitted by
# data-raw/fit_trends.R. The app only reads the saved results.

# Probability of an increase (or a decrease) from which a trend is called likely
LIKELY <- 0.95

load_species_trends <- function(folder = "data") {
  trends <- utils::read.csv(file.path(folder, "species_trends.csv"))
  trends$Change <- trend_call(trends$Low, trends$High, trends$ProbIncrease)
  list(
    trends = trends[order(-trends$RatioPerDecade), ],
    lines = utils::read.csv(file.path(folder, "species_trend_lines.csv"))
  )
}

# A trend is clear when its 95% interval leaves out "no change"
trend_call <- function(low, high, prob_increase) {
  direction <- trend_direction(low, high)
  ifelse(
    direction == "Increasing", "Clear increase",
    ifelse(
      direction == "Decreasing", "Clear decrease",
      ifelse(
        prob_increase >= LIKELY, "Likely increase",
        ifelse(prob_increase <= 1 - LIKELY, "Likely decrease", "Unclear")
      )
    )
  )
}

# The trend for one species, or NULL if the model leaves it out
species_trend <- function(species_trends, species) {
  trend <- species_trends$trends[species_trends$trends$Species == species, ]
  if (!nrow(trend)) {
    return(NULL)
  }
  c(
    as.list(trend),
    list(line = species_trends$lines[species_trends$lines$Species == species, ])
  )
}

# The chance that the more likely direction is right: "95% chance of an increase"
chance_words <- function(prob_increase) {
  up <- prob_increase >= 0.5
  percent <- floor(100 * ifelse(up, prob_increase, 1 - prob_increase))
  paste0(
    ifelse(percent >= 99, "over 99", percent), "% chance of ",
    ifelse(up, "an increase", "a decrease")
  )
}
