# Regressions from the external review of bedrock 0.1.32

test_that("ptInPoly handles closed polygons and repeated vertices", {
  px <- c(0, 1, 1, 0); py <- c(0, 0, 1, 1)
  x <- c(2, 0.5, 0, 0.5, -1); y <- c(2, 0.5, 0, 1, 0)
  ref <- c(0L, 1L, 1L, 1L, 0L)
  expect_identical(ptInPoly(x, y, px, py), ref)
  expect_identical(ptInPoly(x, y, c(px, 0), c(py, 0)), ref)
  expect_identical(ptInPoly(x, y, px[c(1, 2, 2, 3, 4)], py[c(1, 2, 2, 3, 4)]), ref)
})

test_that("ptInPoly does not depend on the unit of the coordinates", {
  px <- c(0, 1, 1, 0); py <- c(0, 0, 1, 1)
  x <- c(5, 0.5, 0, 0.5); y <- c(5, 0.5, 0.5, 1)
  for (s in c(1e-7, 1, 1e7))
    expect_identical(ptInPoly(x * s, y * s, px * s, py * s), c(0L, 1L, 1L, 1L))
})

test_that("mixed sorting keeps empty strings and removes single NAs", {
  expect_identical(sortX(c("", ""), method = "mixed"), c("", ""))
  d <- data.frame(a = c("", ""), b = 1:2)
  expect_identical(sortX(d, by = "a", method = "mixed"), d)
  expect_identical(sortX(NA_character_, method = "mixed"), character(0))
  expect_identical(sortX(NA_character_, method = "mixed", na.last = TRUE),
                   NA_character_)
  d <- data.frame(a = c(NA, 1), b = c(1, NA))
  expect_identical(nrow(sortX(d, method = "mixed", na.last = NA)), 0L)
})

test_that("groupApply keeps the class of the results", {
  d <- as.Date("2026-12-30") + 0:1
  expect_identical(groupApply(d, 1:2, min)$x, d)
  p <- as.POSIXct("2026-12-30", tz = "UTC") + 0:1
  expect_equal(groupApply(p, 1:2, min)$x, p)
  expect_identical(groupApply(1:3, 1:3, function(z) factor(letters[z]))$x,
                   factor(c("a", "b", "c")))
  expect_identical(groupApply(d, 1:2, range)$V2, d)
  # a plain NA in the first group
  expect_identical(groupApply(1:2, 1:2, function(z) if (z == 1) NA else d[z])$x,
                   c(as.Date(NA), d[2]))
})

test_that("permn does not alter numeric values", {
  x <- c(0.1 + 0.2, 0.3)
  r <- permn(x)
  expect_identical(nrow(r), 2L)
  expect_setequal(r, x)
})

test_that("combSet with replacement accepts missing values", {
  expect_identical(combSet(c(1, NA), 2, replace = TRUE),
                   rbind(c(1, 1), c(1, NA), c(NA, NA)))
})

test_that("toLong makes composed row names unique", {
  d <- data.frame(c = 1:2, b.c = 3:4, row.names = c("a.b", "a"))
  expect_identical(toLong(d)$x, 1:4)
})

test_that("moveAvg keeps small values next to large ones", {
  expect_equal(moveAvg(c(1e18, 1, 1, 1), 2, "right"), c(NA, 5e17, 1, 1))
  set.seed(1)
  x <- rnorm(50)
  for (k in c(2, 3, 7, 25, 49, 50))
    expect_equal(moveAvg(x, k, "right")[k:50],
                 vapply(k:50, function(i) mean(x[(i - k + 1):i]), 0))
})

test_that("ptInPoly does not depend on the orientation of the polygon", {
  px <- c(0, 1, 1, 0); py <- c(0, 0, 1, 1)
  x <- c(0.1, 0.9, 0.5, 0.1); y <- c(-5e-13, -5e-13, 0.5, -1e-6)
  expect_identical(ptInPoly(x, y, px, py), c(1L, 1L, 1L, 0L))
  expect_identical(ptInPoly(x, y, rev(px), rev(py)), c(1L, 1L, 1L, 0L))
})

test_that("groupApply returns POSIXlt results as POSIXct", {
  p <- as.POSIXct("2026-01-01", tz = "UTC") + 0:2
  r <- groupApply(as.POSIXlt(p), c(1, 1, 2), min)
  expect_named(r, c("group", "x"))
  expect_s3_class(r$x, "POSIXct")
  expect_equal(r$x, p[c(1, 3)])
  expect_equal(groupApply(as.POSIXlt(p), c(1, 1, 2), range)$V2, p[2:3])
})
