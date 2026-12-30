# Regressions found in the review of bedrock 0.1.31

test_that("locf keeps the class of dates and date-times", {
  d <- as.Date(c("2026-01-01", NA, "2026-01-03"))
  expect_identical(locf(d), d[c(1, 1, 3)])
  p <- as.POSIXct(d)
  expect_identical(locf(p), p[c(1, 1, 3)])
  expect_s3_class(locf(data.frame(d = d))$d, "Date")
  expect_identical(locf(as.Date(c(NA, "2026-01-03", NA))),
                   as.Date(c(NA, "2026-01-03", "2026-01-03")))
})

test_that("mGsub handles patterns containing digits", {
  expect_identical(mGsub("a1b2", c("a", "1"), c("X", "Y")), "XYb2")
  expect_identical(mGsub("abc1", c("a", "b", "1"), c("1", "2", "3")), "12c3")
  expect_identical(mGsub("aab", c("a", "b"), c("b", "a")), "bba")
  # more than nine patterns
  expect_identical(mGsub(paste(letters, collapse = ""), letters, LETTERS),
                   paste(LETTERS, collapse = ""))
})

test_that("ptInPoly returns NA for missing points", {
  px <- c(0, 1, 1, 0); py <- c(0, 0, 1, 1)
  expect_identical(ptInPoly(c(NA, 0.5, 0.5, 5), c(0.5, NaN, 0.5, 5), px, py),
                   c(NA, NA, 1L, 0L))
  expect_identical(ptInPoly(c(Inf, -Inf), c(0.5, Inf), px, py), c(0L, 0L))
  expect_error(ptInPoly(0.5, 0.5, c(0, 1, NA), c(0, 0, 1)), "finite")
})

test_that("flags and sortX work on tibbles", {
  skip_if_not_installed("tibble")
  d <- data.frame(a = 1:4, b = c(0, 1, 0, 1), c = letters[4:1])
  tb <- tibble::as_tibble(d)
  expect_identical(flags(tb, output = "names"), "b")
  expect_equal(as.data.frame(sortX(tb, by = "c")),
               sortX(d, by = "c"), ignore_attr = TRUE)
})

test_that("setLength keeps factors, dates and names", {
  f <- factor(c("x", "y"))
  expect_identical(setLength(f, 3), factor(c("x", "y", NA)))
  expect_identical(setLength(f, 3, fill = "y"), factor(c("x", "y", "y")))
  expect_identical(setLength(as.Date("2026-01-01"), 2),
                   as.Date(c("2026-01-01", NA)))
  expect_identical(setLength(c(a = 1), 2, fill = 0), c(a = 1, 0))
})

test_that("combSet treats a single value as one element", {
  expect_identical(combSet(5, 1), matrix(5))
  expect_error(combSet(5, 2))
  expect_identical(combSet("a", 2, replace = TRUE, ordered = TRUE),
                   matrix("a", 1, 2))
  expect_identical(combSet(5, 2, replace = TRUE), matrix(5, 1, 2))
})

test_that("appendX and multMerge keep non-syntactic column names", {
  d <- data.frame(`my col` = 1:2, b = 3:4, check.names = FALSE)
  expect_identical(names(appendX(d, 5:6, newNames = "new col")),
                   c("my col", "b", "new col"))
  r <- appendX(d, list(9L, 9L), rows = TRUE)
  expect_identical(r[["my col"]], c(1L, 2L, 9L))
  expect_identical(names(multMerge(d, data.frame(z = 1:2))),
                   c("my col", "b", "z"))
})

test_that("mixed sorting keeps numbers numeric next to text", {
  expect_identical(sortX(c("10", "9", "a", "2"), method = "mixed"),
                   c("2", "9", "10", "a"))
  expect_identical(sortX(c("x10", "xa", "x9", "x"), method = "mixed"),
                   c("x", "x9", "x10", "xa"))
})

test_that("quot returns a valid time series", {
  x <- ts(c(1, 2, 4, 8), start = 2000)
  expect_equal(quot(x), ts(c(2, 2, 2), start = 2001))
  expect_equal(tsp(quot(AirPassengers, 12)), tsp(diff(AirPassengers, 12)))
})
