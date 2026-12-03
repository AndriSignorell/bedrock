
test_that("pos reverses logical and numeric input", {
  expect_identical(asBinary(c(0, 1, NA), pos = 0), c(1, 0, NA))
  expect_identical(asBinary(c(TRUE, FALSE), pos = FALSE), c(0, 1))
  expect_identical(asBinary(c(0L, 1L), pos = 1), c(0, 1))
  expect_identical(as.vector(bin(c(0, 1), pos = 0)), c(TRUE, FALSE))
})

test_that("pos other than 0/1 is rejected for logical and numeric input", {
  expect_error(asBinary(c(0, 1), pos = 2), "must be 0 or 1")
})

test_that("pos must be a single non-missing value for every input type", {
  msg <- "single non-missing value"
  expect_error(asBinary(c(TRUE, FALSE), pos = NA), msg)
  expect_error(asBinary(c(0, 1), pos = c(0, 1)), msg)
  expect_error(asBinary(c("no", "yes"), pos = c("no", "yes")), msg)
  expect_error(asBinary(factor(c("a", "b")), pos = NA_character_), msg)
  expect_error(asBinary(c("no", "yes"), pos = character(0)), msg)
})

test_that("the documented input rules hold", {
  expect_identical(asBinary(c(1, 1)), c(1, 1))           # one code only
  expect_error(asBinary(c(1, 2)), "only 0, 1, or NA")
  expect_identical(asBinary(factor("a", levels = c("a", "b")), warn = FALSE),
                   structure(0, coding = c(a = 0L, b = 1L)))
  expect_error(asBinary(c("a", "a")), "exactly 2 distinct")
})
