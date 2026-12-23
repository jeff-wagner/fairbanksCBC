# ---------------------------------------------------------------------------
# Fit the species trends shown on the Species Observations page.
#
# Run this once a year, after adding the new count and passing the data checks:
#   Rscript data-raw/fit_trends.R
#
# It takes about five minutes and saves data/species_trends.csv and
# data/species_trend_lines.csv, which the app reads. The app itself does not
# need NIMBLE. NIMBLE needs a C++ compiler (Rtools on Windows); see
# https://r-nimble.org/download.
#
# The model, for species s and count t:
#   birds[s,t]  ~ Poisson(hours[t] * exp(eta[s,t]))
#   eta[s,t]    = a[s] + b[s] * decade[t] + g[t] + e[s,t]
#   e[s,]       = AR(1) with standard deviation sigma[s] and correlation rho[s]
#   g[t]        = good and bad years shared by all species
# Trends b[s] each have their own weakly informative prior: 95% of species change
# by less than a factor of 7 per decade. A narrower prior (sd = 0.5) hid large
# real changes, both in simulations and for the Bald Eagle here. Species share
# information about how much, and how persistently, their numbers vary, which one
# short series says little about. See www/methods.Rmd for how the model did in
# simulations.
# ---------------------------------------------------------------------------

CHAINS <- 4
ITERATIONS <- 70000
BURN_IN <- 20000
THIN <- 10
MIN_FOUND <- 5 # counts in which a species must be found

source("R/cbc_data.R")
source("R/cbc_summaries.R")

field <- identified_species(load_cbc_data()$field)
field <- field[order(field$Year), ]
birds <- count_matrix(field, "Count")
birds <- birds[rowSums(birds > 0) >= MIN_FOUND, ]
years <- as.integer(colnames(birds))
hours <- field$field_hours[match(years, field$Year)]
decade <- (years - mean(years)) / 10

run_chain <- function(seed, birds, hours, decade, iterations, burn_in, thin) {
  library(nimble)
  set.seed(seed)
  code <- nimbleCode({
    for (s in 1:S) {
      a[s] ~ dnorm(0, sd = 5)
      b[s] ~ dnorm(0, sd = 1)
      log_sigma[s] ~ dnorm(mu_log_sigma, sd = sd_log_sigma)
      sigma[s] <- exp(log_sigma[s])
      z[s] ~ dnorm(mu_z, sd = sd_z)
      rho[s] <- tanh(z[s])
      level[s, 1:N] <- a[s] + b[s] * decade[1:N] + g[1:N]
      eta[s, 1] ~ dnorm(level[s, 1], sd = sigma[s])
      birds[s, 1] ~ dpois(hours[1] * exp(eta[s, 1]))
      for (t in 2:N) {
        eta[s, t] ~ dnorm(
          level[s, t] + rho[s] * (eta[s, t - 1] - level[s, t - 1]),
          sd = sigma[s] * sqrt(1 - rho[s]^2)
        )
        birds[s, t] ~ dpois(hours[t] * exp(eta[s, t]))
      }
    }
    for (t in 1:N) {
      g[t] ~ dnorm(0, sd = sd_g)
    }
    sd_g ~ T(dnorm(0, sd = 0.5), 0, )
    mu_log_sigma ~ dnorm(-0.3, sd = 0.7)
    sd_log_sigma ~ T(dnorm(0, sd = 0.5), 0, )
    mu_z ~ dnorm(0, sd = 0.5)
    sd_z ~ T(dnorm(0, sd = 0.3), 0, )
  })
  S <- nrow(birds)
  N <- ncol(birds)
  start <- log(sweep(birds + 0.5, 2, hours, "/"))
  model <- nimbleModel(
    code,
    constants = list(S = S, N = N, decade = decade, hours = hours),
    data = list(birds = birds),
    inits = list(
      a = rowMeans(start), b = rnorm(S, 0, 0.1), eta = start, g = rep(0, N),
      log_sigma = rnorm(S, -0.3, 0.2), z = rnorm(S, 0.1, 0.1), sd_g = 0.1,
      mu_log_sigma = -0.3, sd_log_sigma = 0.3, mu_z = 0.1, sd_z = 0.2
    )
  )
  setup <- configureMCMC(
    model, print = FALSE,
    monitors = c("a", "b", "sigma", "rho", "sd_g", "mu_z", "mu_log_sigma")
  )
  # A species' level and trend move together, so also sample them as a pair
  for (s in seq_len(S)) {
    setup$addSampler(paste0(c("a[", "b["), s, "]"), type = "RW_block")
  }
  compiled <- compileNimble(model)
  mcmc <- compileNimble(buildMCMC(setup), project = model)
  runMCMC(
    mcmc, niter = iterations, nburnin = burn_in, thin = thin,
    samplesAsCodaMCMC = TRUE
  )
}

cluster <- parallel::makeCluster(min(CHAINS, max(1, parallel::detectCores() - 1)))
chains <- parallel::parLapplyLB(
  cluster, seq_len(CHAINS), run_chain,
  birds = birds, hours = hours, decade = decade,
  iterations = ITERATIONS, burn_in = BURN_IN, thin = THIN
)
parallel::stopCluster(cluster)
chains <- coda::as.mcmc.list(chains)

# Stop rather than save results from chains that do not agree
rhat <- coda::gelman.diag(chains, multivariate = FALSE, autoburnin = FALSE)$psrf[, 1]
size <- coda::effectiveSize(chains)
trends <- startsWith(names(size), "b[")
cat(sprintf(
  "Largest R-hat: %.3f (%s). Smallest effective sample size for a trend: %.0f\n",
  max(rhat), names(which.max(rhat)), min(size[trends])
))
if (max(rhat) > 1.05 || min(size[trends]) < 1000) {
  stop("The chains have not settled. Raise ITERATIONS and run this again.")
}

draws <- do.call(rbind, chains)
column <- function(name) {
  draws[, paste0(name, "[", seq_len(nrow(birds)), "]"), drop = FALSE]
}
a <- column("a")
b <- column("b")
quantiles <- function(x) {
  signif(unname(stats::quantile(exp(x), c(0.5, 0.025, 0.975))), 4)
}

ratio <- t(apply(b, 2, quantiles))
write.csv(
  data.frame(
    Species = rownames(birds), From = min(years), To = max(years),
    CountsFound = rowSums(birds > 0),
    RatioPerDecade = ratio[, 1], Low = ratio[, 2], High = ratio[, 3],
    ProbIncrease = round(colMeans(b > 0), 3)
  ),
  "data/species_trends.csv", row.names = FALSE
)

# Birds per field hour in a typical (median) year. The birds and hours used are
# saved too, so a test can tell when the data have changed since.
lines <- lapply(seq_len(nrow(birds)), function(s) {
  rate <- t(vapply(
    seq_along(years), function(t) quantiles(a[, s] + b[, s] * decade[t]), numeric(3)
  ))
  data.frame(
    Species = rownames(birds)[s], Year = years, Birds = birds[s, ],
    FieldHours = hours, Fit = rate[, 1], Low = rate[, 2], High = rate[, 3]
  )
})
write.csv(do.call(rbind, lines), "data/species_trend_lines.csv", row.names = FALSE)
cat("Saved trends for", nrow(birds), "species\n")
