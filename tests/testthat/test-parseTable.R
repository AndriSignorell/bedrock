
# --- structure detection -----------------------------------------------------

test_that("row and column names are detected", {
  tab <- parseTable("
       B1 B2 B3
    A1 10 20 30
    A2 40 50 60
  ")
  expect_s3_class(tab, "table")
  expect_equal(dim(tab), c(2L, 3L))
  expect_equal(rownames(tab), c("A1", "A2"))
  expect_equal(colnames(tab), c("B1", "B2", "B3"))
  expect_identical(as.vector(t(unclass(tab))), c(10L, 20L, 30L, 40L, 50L, 60L))
})

test_that("dnn sets the names of the dimnames", {
  tab <- parseTable("x y\na 1 2\nb 3 4", dnn = c("A", "B"))
  expect_equal(names(dimnames(tab)), c("A", "B"))
})

test_that("quoted numeric labels become column names", {
  tab <- parseTable("
    '2020' '2021'
    10 20
    30 40
  ")
  expect_equal(dim(tab), c(2L, 2L))
  expect_equal(colnames(tab), c("2020", "2021"))
})

test_that("unquoted numeric header is read as data", {
  tab <- parseTable("2020 2021\n1 2")
  expect_equal(dim(tab), c(2L, 2L))
  expect_equal(unclass(tab)[1L, ], c(2020L, 2021L), ignore_attr = TRUE)
})

test_that("quoted row label 'NA' is a label, not a missing value", {
  tab <- parseTable("'NA' 1\nB 2")
  expect_equal(rownames(tab), c("NA", "B"))
  expect_equal(dim(tab), c(2L, 1L))
})

test_that("double quotes may enclose whitespace", {
  tab <- parseTable("\"a b\" c\n1 2")
  expect_equal(colnames(tab), c("a b", "c"))
})

test_that("tabs and CRLF line endings are accepted", {
  tab <- parseTable("A\tB\r\n1\t2\r\n3\t4\r\n")
  expect_equal(dim(tab), c(2L, 2L))
  expect_equal(colnames(tab), c("A", "B"))
})

test_that("a single numeric row gives a 1 x n table", {
  expect_equal(dim(parseTable("1 2 3")), c(1L, 3L))
})


# --- storage mode, NA and NaN ------------------------------------------------

test_that("whole numbers give an integer table", {
  expect_type(unclass(parseTable("1 2\n3 4")), "integer")
})

test_that("decimals and negatives give a double table", {
  tab <- parseTable("-1.5 2\n3 4")
  expect_type(unclass(tab), "double")
  expect_equal(unclass(tab)[1L, 1L], -1.5)
})

test_that("values beyond the integer range stay double", {
  expect_type(unclass(parseTable("2147483648 1")), "double")
})

test_that("Inf is a value, not a label", {
  tab <- parseTable("Inf 1\n2 3")
  expect_equal(dim(tab), c(2L, 2L))
  expect_type(unclass(tab), "double")
  expect_true(is.infinite(unclass(tab)[1L, 1L]))
})

test_that("NA is a value and does not warn", {
  # as.numeric("NA") warns; must not surface, also not under warn = 2
  expect_no_warning(tab <- parseTable("1 NA\n2 3"))
  expect_type(unclass(tab), "integer")
  expect_true(is.na(unclass(tab)[1L, 2L]))
})

test_that("NaN is a value, not a label, and keeps the table double", {
  tab <- parseTable("NaN 1\nNaN 2")
  expect_equal(dim(tab), c(2L, 2L))
  expect_type(unclass(tab), "double")
  expect_true(all(is.nan(unclass(tab)[, 1L])))
})


# --- errors ------------------------------------------------------------------

test_that("x must be a single non-missing string", {
  expect_error(parseTable(1), "single character string")
  expect_error(parseTable(c("1", "2")), "single character string")
  expect_error(parseTable(NA_character_), "single character string")
})

test_that("dnn is validated", {
  expect_error(parseTable("1 2", dnn = "A"), "'dnn'")
  expect_error(parseTable("1 2", dnn = 1:2), "'dnn'")
})

test_that("empty input is rejected", {
  expect_error(parseTable(""), "empty")
  expect_error(parseTable("  \n \t \n"), "empty")
})

test_that("a header without data is rejected", {
  expect_error(parseTable("A B"), "no data")
})

test_that("adjacent quoted tokens without separator are rejected", {
  expect_error(parseTable("'A''B'\n1 2"), "Invalid quoting")
})

test_that("unbalanced quotes are rejected", {
  expect_error(parseTable("'A B\n1 2"), "Invalid quoting")
  expect_error(parseTable("ab'c d\n1 2"), "Invalid quoting")
})

test_that("ragged rows are rejected", {
  expect_error(parseTable("1 2\n3"), "same number of values")
})

test_that("header length must match the number of columns", {
  expect_error(parseTable("A B C\n1 2\n3 4"), "Column names")
})

test_that("non-numeric entries are rejected", {
  expect_error(parseTable("A B\n1 x\n2 3"), "must be numeric")
})

test_that("form feeds separate fields and whitespace-only lines are skipped", {
  tab <- parseTable("1\f2\n\v\n3 4")
  expect_identical(dim(tab), c(2L, 2L))
  expect_identical(as.vector(t(unclass(tab))), 1:4)
})

test_that("quoted numbers in data cells are rejected", {
  expect_error(parseTable("1 '2'\n3 4"), "must be numeric")
})

