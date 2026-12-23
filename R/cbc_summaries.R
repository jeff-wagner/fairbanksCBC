# ---------------------------------------------------------------------------
# Summary calculations shared by the app's tabs.
#
# These functions take `cbc_long` (one row per species and count year, with
# columns Species, Year, Count and field_hours; see R/cbc_data.R). In the raw
# data a Count of -1 means "seen during count week but not on count day".
#
# Comparisons use the previous N *counts*, not calendar years, because there
# was no 1967 count.
# ---------------------------------------------------------------------------

# How many previous counts "recent history" refers to throughout the app
RECENT_COUNTS <- 10

# Keep rows that represent one identified species. This drops the grand total,
# unidentified birds ("Duck sp.") and the pre-2024 redpoll names, which are
# already included in the combined "Redpoll" row.
identified_species <- function(cbc_long) {
  cbc_long[
    !grepl(" sp\\.$|^Total", cbc_long$Species) &
      !cbc_long$Species %in% c("Common Redpoll", "Hoary Redpoll"),
  ]
}

count_years <- function(cbc_long) sort(unique(cbc_long$Year))

# Species x year matrix of counts
count_matrix <- function(data, value = "Count") {
  years <- count_years(data)
  species <- unique(data$Species)
  m <- matrix(
    NA_real_,
    length(species),
    length(years),
    dimnames = list(species, years)
  )
  m[cbind(match(data$Species, species), match(data$Year, years))] <-
    data[[value]]
  m
}

# Everything the Year in Review tab needs for one count
year_review <- function(cbc_long, year) {
  m <- count_matrix(identified_species(cbc_long))
  years <- as.integer(colnames(m))
  now <- m[, as.character(year)]
  now[is.na(now)] <- 0
  before <- m[, years < year, drop = FALSE]
  before[is.na(before)] <- 0
  after <- m[, years > year, drop = FALSE]
  after[is.na(after)] <- 0
  recent <- before[, utils::tail(seq_len(ncol(before)), RECENT_COUNTS), drop = FALSE]

  row_max <- function(x) if (ncol(x)) apply(x, 1, max) else rep(0, nrow(x))
  prev_high <- pmax(row_max(before), 0)
  seen_recent <- rowSums(recent > 0)
  # With little history behind it, nearly everything is a "record"
  enough_history <- ncol(before) >= RECENT_COUNTS

  pick <- function(keep, ...) {
    out <- data.frame(Species = rownames(m), Count = unname(now), ...)
    out <- out[keep, , drop = FALSE]
    rownames(out) <- NULL
    out
  }

  top <- pick(now > 0)
  highs <- pick(
    enough_history & now > prev_high & prev_high > 0,
    Previous = unname(prev_high),
    Stands = unname(now >= row_max(after))
  )
  misses <- pick(
    enough_history & now <= 0 & seen_recent >= 7,
    Seen = unname(seen_recent),
    CountWeek = unname(now == -1)
  )

  list(
    enough_history = enough_history,
    n_species = sum(now > 0),
    n_count_week = sum(now == -1),
    top = top[order(-top$Count, top$Species), ],
    highs = highs[order(-highs$Count), ],
    firsts = pick(enough_history & now != 0 & rowSums(before != 0) == 0),
    misses = misses[order(-misses$Seen, misses$Species), ],
    count_week = pick(now == -1)
  )
}

# Mean of the previous N counts for a named vector of yearly values
recent_mean <- function(values, year) {
  values <- values[as.integer(names(values)) < year]
  values <- utils::tail(values, RECENT_COUNTS)
  if (length(values) < RECENT_COUNTS || all(is.na(values))) {
    return(NA_real_)
  }
  mean(values, na.rm = TRUE)
}

# One row per species: how often, when first and last, and the high count
species_records <- function(cbc_long) {
  m <- count_matrix(identified_species(cbc_long))
  m[is.na(m)] <- 0
  years <- as.integer(colnames(m))
  rows <- lapply(rownames(m), function(s) {
    v <- m[s, ]
    if (!any(v != 0)) {
      return(NULL)
    }
    high <- max(v, 0)
    high_years <- if (high > 0) years[v == high] else integer()
    data.frame(
      Species = s,
      CountDays = sum(v > 0),
      CountWeekOnly = sum(v == -1),
      First = min(years[v != 0]),
      Last = max(years[v != 0]),
      High = if (high > 0) high else NA_real_,
      # Most recent year the high was reached
      HighYear = if (high > 0) max(high_years) else NA_integer_,
      HighTied = length(high_years) > 1,
      Latest = unname(v[length(v)])
    )
  })
  do.call(rbind, rows)
}

# Group species by how many of the last N counts recorded them, counting
# count-week sightings because the list is meant for finding birds
watch_list <- function(cbc_long) {
  m <- count_matrix(identified_species(cbc_long))
  m[is.na(m)] <- 0
  recent <- m[, utils::tail(seq_len(ncol(m)), RECENT_COUNTS), drop = FALSE]
  seen <- rowSums(recent != 0)
  typical <- apply(recent, 1, function(v) {
    if (any(v > 0)) stats::median(v[v > 0]) else NA_real_
  })
  last <- apply(m, 1, function(v) {
    max(c(as.integer(colnames(m))[v != 0], -Inf))
  })
  out <- data.frame(
    Species = rownames(m),
    Seen = unname(seen),
    Typical = unname(typical),
    Last = unname(last),
    Group = as.character(cut(
      seen,
      c(-1, 0, 2, 6, Inf),
      labels = c("Not recent", "Rare", "Possible", "Expected")
    ))
  )
  out <- out[out$Seen > 0, ]
  out <- out[order(-out$Seen, out$Species), ]
  rownames(out) <- NULL
  out
}

# Ratio of the later to the earlier rate, with a 95% interval and p-value.
#
# A quasi-Poisson model of the counts with field hours as an offset. The
# dispersion lets the interval widen for species whose numbers swing from year
# to year. It is never taken as less than 1 (plain Poisson), so that a run of
# similar small counts doesn't look more certain than it is.
rate_ratio <- function(count, hours, late) {
  if (!any(count[late] > 0) || !any(count[!late] > 0)) {
    return(c(Low = NA_real_, High = NA_real_, P = NA_real_))
  }
  fit <- stats::glm(
    count ~ late, offset = log(hours), family = stats::quasipoisson()
  )
  s <- summary(fit, dispersion = max(1, summary(fit)$dispersion))$coefficients
  b <- s["lateTRUE", "Estimate"]
  se <- s["lateTRUE", "Std. Error"]
  df <- fit$df.residual
  reach <- stats::qt(0.975, df) * se
  c(
    Low = exp(b - reach),
    High = exp(b + reach),
    P = 2 * stats::pt(-abs(b / se), df)
  )
}

# Compare birds per field hour between the latest N counts and an earlier set.
# Counts without field hours are skipped.
species_changes <- function(cbc_long, baseline = c("previous", "earliest")) {
  baseline <- match.arg(baseline)
  data <- identified_species(cbc_long)
  data <- data[!is.na(data$field_hours) & data$field_hours > 0, ]
  data$Birds <- pmax(data$Count, 0, na.rm = TRUE)
  m <- count_matrix(data, "Birds")
  hours <- data$field_hours[match(colnames(m), data$Year)]
  n <- ncol(m)
  stopifnot(n >= 2 * RECENT_COUNTS)
  late <- (n - RECENT_COUNTS + 1):n
  early <- if (baseline == "previous") {
    late - RECENT_COUNTS
  } else {
    seq_len(RECENT_COUNTS)
  }

  # Half the counts in at least one period, so a few stray birds don't
  # show up as a huge percentage change
  m <- m[
    rowSums(m[, early, drop = FALSE] > 0) >= 5 |
      rowSums(m[, late, drop = FALSE] > 0) >= 5, ,
    drop = FALSE
  ]
  used <- c(early, late)
  tests <- vapply(
    rownames(m),
    function(s) rate_ratio(m[s, used], hours[used], used %in% late),
    numeric(3)
  )
  out <- data.frame(
    Species = rownames(m),
    Early = unname(rowSums(m[, early, drop = FALSE])) / sum(hours[early]),
    Late = unname(rowSums(m[, late, drop = FALSE])) / sum(hours[late]),
    t(tests),
    row.names = NULL
  )
  out$Ratio <- out$Late / out$Early
  # Benjamini-Hochberg: of the species called increasing or decreasing, about
  # 5% at most are expected to be false alarms
  out$AdjustedP <- stats::p.adjust(out$P, "BH")
  out$Change <- ifelse(
    is.na(out$P),
    ifelse(out$Late > 0, "Only in latest", "Only in earlier"),
    ifelse(
      out$AdjustedP >= 0.05,
      "Unclear",
      ifelse(out$Ratio > 1, "Increasing", "Decreasing")
    )
  )
  out <- out[order(-out$Ratio, out$Species), ]
  rownames(out) <- NULL
  years <- as.integer(colnames(m))
  attr(out, "early") <- range(years[early])
  attr(out, "late") <- range(years[late])
  out
}

# Keep each species on the same colour slot when others are added or removed
assign_slots <- function(previous, selected, n = 4) {
  slots <- previous[names(previous) %in% selected]
  for (s in setdiff(selected, names(slots))) {
    slots[s] <- setdiff(seq_len(n), slots)[1]
  }
  slots[selected]
}
