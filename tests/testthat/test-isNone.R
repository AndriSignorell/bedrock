test_that("FALSE and a single NA of any type mean nothing", {
  expect_true(isNone(FALSE))
  expect_true(isNone(NA))
  expect_true(isNone(NA_integer_))
  expect_true(isNone(NA_real_))
  expect_true(isNone(NA_character_))
  expect_true(isNone(NaN))
})

test_that("NULL, TRUE and selections are not nothing", {
  expect_false(isNone(NULL))
  expect_false(isNone(TRUE))
  expect_false(isNone(1))
  expect_false(isNone(1:2))
  expect_false(isNone("lakes"))
  expect_false(isNone(list(col = "blue")))
})

test_that("vectors of length other than one are never nothing", {
  expect_false(isNone(logical(0)))
  expect_false(isNone(c(FALSE, FALSE)))
  expect_false(isNone(c(NA, NA)))
})

test_that("attributes do not change the result", {
  expect_true(isNone(c(a = FALSE)))
  expect_true(isNone(structure(NA, label = "x")))
})

test_that("a list holding NA is not nothing", {
  expect_false(isNone(list(NA)))
})

test_that("the result is always a single TRUE or FALSE", {
  for (v in list(FALSE, NA, NULL, TRUE, 1:3, list(NA), logical(0))) {
    r <- isNone(v)
    expect_type(r, "logical")
    expect_length(r, 1L)
    expect_false(is.na(r))
  }
})
