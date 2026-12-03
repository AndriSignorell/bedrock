
test_that("num(), int(), chr() and nchr() keep names, dim and dimnames", {
  expect_identical(dim(num(VADeaths)), dim(VADeaths))
  expect_identical(dimnames(chr(VADeaths)), dimnames(VADeaths))
  expect_identical(num(c(a = "1", b = "2")), c(a = 1, b = 2))
  expect_identical(dim(int(array(1:8, c(2, 2, 2)))), c(2L, 2L, 2L))
})

test_that("a table keeps its dims but loses its class", {
  r <- int(table(c(1, 1, 2)))
  expect_false(inherits(r, "table"))
  expect_identical(names(dimnames(r)), "")
  expect_identical(as.vector(r), c(2L, 1L))
})

test_that("factors: num() gives codes, nchr() the label values", {
  f <- factor(c(x = "1.5", y = "2.0", z = "1.5"))
  expect_identical(num(f), c(x = 1, y = 2, z = 1))
  expect_identical(nchr(f), c(x = 1.5, y = 2, z = 1.5))
})

test_that("nchr() keeps precision and converts logicals", {
  expect_identical(nchr(0.1 + 0.2), 0.1 + 0.2)
  expect_identical(nchr(c(TRUE, FALSE)), c(1, 0))
  expect_identical(nchr(factor(c("10", "2", NA))), c(10, 2, NA))
})

test_that("nchr() does not warn about unused factor levels", {
  f <- factor(c(a = "1"), levels = c("1", "unknown"))
  expect_no_warning(r <- nchr(f))
  expect_identical(r, c(a = 1))
})

test_that("bin() reverses values and coding together via pos", {
  b <- bin(c("no", "yes", "no"), pos = "no")
  expect_identical(as.vector(b), c(TRUE, FALSE, TRUE))
  expect_identical(attr(b, "coding"), c(yes = 0L, no = 1L))
})

test_that("bin() passes warn on to asBinary()", {
  expect_warning(bin(c("no", "yes"), warn = TRUE), "using 'yes' as '1'")
  expect_no_warning(bin(c("no", "yes")))
})

test_that("plain vectors behave as with base coercion", {
  expect_identical(num("3.14"), 3.14)
  expect_identical(int(3.9), 3L)
  expect_identical(chr(1:3), c("1", "2", "3"))
  expect_identical(num(data.frame(a = 1)), c(a = 1))
})
