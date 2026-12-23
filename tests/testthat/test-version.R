# The version is written in two places, which must agree
version <- trimws(readLines(file.path("..", "..", "VERSION")))
notes <- readLines(file.path("..", "..", "www", "releases.Rmd"), warn = FALSE)
headings <- grep("^### \\[v", notes, value = TRUE)

test_that("VERSION is a single major.minor.patch number", {
  expect_length(version, 1)
  expect_match(version, "^(0|[1-9]\\d*)\\.(0|[1-9]\\d*)\\.(0|[1-9]\\d*)$")
})

test_that("the newest release note is for the current version", {
  expect_match(headings[1], paste0("[v", version, "]"), fixed = TRUE)
})

test_that("each release note links to its own tag", {
  labels <- sub("^### \\[(v[^]]+)\\].*", "\\1", headings)
  links <- sub(".*/releases/tag/([^)]+)\\).*", "\\1", headings)
  expect_equal(links, labels)
})
