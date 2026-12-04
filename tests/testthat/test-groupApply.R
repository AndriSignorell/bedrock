
# == structure ===================================================================

test_that("a single value gives one column named after the response", {
  r <- groupApply(breaks ~ tension, data = warpbreaks, FUN = mean)

  expect_s3_class(r, "data.frame")
  expect_named(r, c("tension", "breaks"))
  expect_equal(r$breaks,
               as.vector(tapply(warpbreaks$breaks, warpbreaks$tension, mean)))
})

test_that("a named vector gives one plain column per element", {
  f <- function(x) c(est = mean(x), lo = min(x), hi = max(x))
  r <- groupApply(breaks ~ tension + wool, data = warpbreaks, FUN = f)

  expect_named(r, c("tension", "wool", "est", "lo", "hi"))
  expect_true(all(vapply(r[3:5], is.numeric, logical(1))))
  expect_null(dim(r$est))

  # same values as aggregate(), just without the matrix column
  a <- aggregate(breaks ~ tension + wool, data = warpbreaks, FUN = f)
  expect_equal(unname(as.matrix(r[3:5])), unname(a$breaks))
})

test_that("unnamed vectors get V1, V2, ...", {
  r <- groupApply(breaks ~ wool, data = warpbreaks, FUN = range)
  expect_named(r, c("wool", "V1", "V2"))
})

test_that("a one-row data frame gives its columns", {
  f <- function(x) data.frame(mean = mean(x), n = length(x))
  r <- groupApply(breaks ~ wool, data = warpbreaks, FUN = f)

  expect_named(r, c("wool", "mean", "n"))
  expect_equal(r$n, c(27L, 27L))
})


# == groups ======================================================================

test_that("groups are sorted with the first variable varying fastest", {
  r <- groupApply(breaks ~ tension + wool, data = warpbreaks, FUN = length)

  expect_equal(as.character(r$tension), rep(c("L", "M", "H"), 2))
  expect_equal(as.character(r$wool), rep(c("A", "B"), each = 3))
  expect_equal(levels(r$tension), levels(warpbreaks$tension))
})

test_that("ordered factors stay ordered", {
  o <- factor(warpbreaks$tension, ordered = TRUE)
  r <- groupApply(warpbreaks$breaks, by = list(tension = o), FUN = mean)

  expect_true(is.ordered(r$tension))
})

test_that("drop controls empty combinations", {
  d <- warpbreaks[!(warpbreaks$wool == "B" & warpbreaks$tension == "H"), ]

  expect_equal(nrow(groupApply(breaks ~ tension + wool, d, length)), 5L)

  r <- groupApply(breaks ~ tension + wool, d, length, drop = FALSE)
  expect_equal(nrow(r), 6L)
  expect_equal(r$breaks[6], 0L)
})

test_that("unnamed grouping variables are named group, group1, ...", {
  expect_named(groupApply(1:4, by = c(1, 1, 2, 2), FUN = sum),
               c("group", "x"))
  expect_named(groupApply(1:4, by = list(c(1, 1, 2, 2), c(1, 2, 1, 2)),
                          FUN = sum),
               c("group1", "group2", "x"))
})

test_that("result names clashing with group names are made unique", {
  r <- groupApply(1:4, by = list(g = c(1, 1, 2, 2)),
                  FUN = function(x) c(g = sum(x)))
  expect_named(r, c("g", "g.1"))
})


# == missing values ==============================================================

test_that("missing values in x are left to FUN", {
  x <- warpbreaks$breaks
  x[1] <- NA

  r1 <- groupApply(x, by = list(tension = warpbreaks$tension), FUN = mean)
  r2 <- groupApply(x, by = list(tension = warpbreaks$tension), FUN = mean,
                   na.rm = TRUE)

  expect_true(is.na(r1$x[1]))
  expect_false(anyNA(r2$x))

  d <- warpbreaks
  d$breaks[1] <- NA
  expect_true(is.na(groupApply(breaks ~ tension, d, mean)$breaks[1]))
})

test_that("observations with a missing group are left out", {
  g <- c("a", "a", NA, "b")
  r <- groupApply(1:4, by = g, FUN = sum)

  expect_equal(r$x, c(3L, 4L))
})


# == errors ======================================================================

test_that("invalid input is rejected", {
  expect_error(groupApply(~ tension, warpbreaks, mean), "left-hand side")
  expect_error(groupApply(1:4, by = 1:3, FUN = sum), "same length")
  expect_error(groupApply(breaks ~ tension, warpbreaks,
                          function(x) x[x > 30]),
               "same length")
  expect_error(groupApply(breaks ~ tension, warpbreaks,
                          function(x) data.frame(v = x)),
               "one row")
})
