test_that("generatePassword returns n alphanumeric characters", {
  skip_if_not_installed("openssl")
  p <- generatePassword()
  expect_type(p, "character")
  expect_equal(nchar(p), 32L)
  expect_match(p, "^[A-Za-z0-9]+$")
  expect_equal(nchar(generatePassword(1)), 1L)
  expect_false(identical(generatePassword(), generatePassword()))
})

test_that("generatePassword ignores the R seed", {
  skip_if_not_installed("openssl")
  set.seed(1); a <- generatePassword()
  set.seed(1); b <- generatePassword()
  expect_false(identical(a, b))
})

test_that("generatePassword samples all characters roughly uniformly", {
  skip_if_not_installed("openssl")
  tab <- table(strsplit(generatePassword(62000), "")[[1]])
  expect_length(tab, 62L)
  expect_gt(chisq.test(tab)$p.value, 1e-4)
})

test_that("generatePassword validates n", {
  for (bad in list(0, 1.5, NA, "8", c(8, 9), 2e6))
    expect_error(generatePassword(bad), "whole number")
})
