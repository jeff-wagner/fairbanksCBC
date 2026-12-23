# Looks for slips that are easy to make when adding a year by hand. Returns one
# row per problem: the year, a short name for the check, and what was found.
data_issues <- function(counts, effort) {
  issue <- function(bad, year, check, detail) {
    bad <- which(bad)
    data.frame(
      Year = as.integer(year[bad]), Check = rep(check, length(bad)),
      Detail = detail[bad]
    )
  }

  total <- counts[counts$Species == "Total (all species)", ]
  # "Redpoll" is added on loading and repeats the three rows it combines
  parts <- counts[!counts$Species %in% c("Total (all species)", "Redpoll"), ]
  birds <- tapply(pmax(parts$Count, 0), parts$Year, sum, na.rm = TRUE)
  birds <- as.vector(birds[as.character(total$Year)])

  years <- sort(unique(effort$Year))
  get <- function(type) {
    e <- effort[effort$effort_type == type, ]
    e$Value[match(years, e$Year)]
  }
  add <- function(types) {
    m <- vapply(types, get, numeric(length(years)))
    ifelse(rowSums(!is.na(m)) == 0, NA, rowSums(m, na.rm = TRUE))
  }
  hours <- add(c("field_hours", "hours_feeder"))
  miles <- add(c("miles_car", "miles_foot", "miles_ski_snowshoe", "miles_other"))
  found <- function(what, parts, total) {
    paste0(what, " add up to ", parts, " but the total is ", total)
  }

  rbind(
    issue(
      abs(birds - total$Count) > 0.01 * total$Count, total$Year,
      "species total", found("species", birds, total$Count)
    ),
    issue(
      abs(hours - get("total_hours")) > 2, years,
      "hours total", found("hours", hours, get("total_hours"))
    ),
    issue(
      abs(miles - get("total_miles")) > 5, years,
      "miles total", found("miles", miles, get("total_miles"))
    ),
    issue(
      get("hours_feeder") == 0, years, "zero feeder hours",
      rep("0 feeder hours; leave blank if they were not recorded", length(years))
    ),
    issue(
      get("total_hours") == 0 | get("total_miles") == 0, years, "zero total",
      rep("total hours or miles is 0; leave blank if not recorded", length(years))
    )
  )
}
