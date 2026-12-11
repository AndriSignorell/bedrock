# Regressions from the external review of bedrock 0.1.28 (numbers 01-16
# refer to that review).

test_that("01 groupApply preserves cell identity with punctuation", {
  r <- groupApply(c(10,20), list(a=c("a.b","a"), b=c("c","b.c")), sum)
  expect_equal(r$x[match(c("a.b","a"), r$a)], c(10,20))
})

test_that("02 resolveFormula preserves distinct cells containing colons", {
  d <- data.frame(y=1:2, a=c("a:b","a"), b=c("c","b:c"))
  r <- resolveFormula(y ~ a:b, d, allowed=c("one-sample","two-sample-independent"))
  expect_identical(r$type, "two-sample-independent")
})

test_that("03 moveAvg recovers after a missing observation", {
  expect_equal(moveAvg(c(1,NA,3,4,5), 2, "right"), c(NA,NA,NA,3.5,4.5))
})

test_that("04 moveAvg handles integer running sums beyond INT_MAX", {
  expect_equal(moveAvg(rep(1000000000L,5),2,"right"), c(NA,rep(1e9,4)))
})

test_that("05 toWide keeps the key first for a single group", {
  r <- toWide(11:12, c("a","a"), by=1:2)
  expect_equal(r, data.frame(by=1:2, a=11:12))
})

test_that("06 toWide accepts a single group without a key", {
  expect_equal(toWide(11:12, c("a","a")), data.frame(a=11:12))
})

test_that("07 toWide aligns named vectors by position when by is NULL", {
  r <- toWide(c(a=2,b=3,c=4,d=5), rep(1:2,each=2))
  expect_equal(unname(as.matrix(r)), matrix(2:5,2))
})

test_that("08 recodeX distinguishes original NA from unmatched levels", {
  expect_identical(recodeX(c("a","b",NA), M=c("a",NA)), c("M",NA,"M"))
})

test_that("09 recodeX retains a level used only for missing observations", {
  expect_identical(recodeX(c("a","b",NA), A="a", M=NA), c("A",NA,"M"))
})

test_that("10 collapseTable preserves an explicit missing category", {
  t <- table(g=c("a",NA,"b"), h=c("1","2","2"), useNA="ifany")
  r <- collapseTable(t, h=c("both","both"))
  expect_equal(sum(r), sum(t))
})

test_that("11 combN gives exact counts when choosing one ordered item", {
  expect_true(combN(1e9,1,ordered=TRUE) == 1e9)
})

test_that("12 combN counts ordered pairs exactly in the safe range", {
  expect_true(combN(1e6,2,ordered=TRUE) == 1e6 * (1e6-1))
})

test_that("13 LCM rejects results outside the exact integer range", {
  expect_error(LCM(100000001,100000003,3), "2\\^53")
  expect_error(LCM(100000001,3,100000003), "2\\^53")
})

test_that("14 untable converts both dimensions to numeric", {
  t <- as.table(matrix(1L,2,2,dimnames=list(a=c("1","2"),b=c("3","4"))))
  expect_equal(untable(t,type="as.numeric"),
               data.frame(a=c(1,2,1,2),b=c(3,3,4,4)))
})

test_that("15 groupApply aligns uniquely named results by name", {
  r <- groupApply(1:2,1:2,function(z) if(z==1) c(A=1,B=2) else c(B=3,A=4))
  expect_equal(r$A,c(1,4))
})

test_that("16 untable rejects fractional frequencies", {
  expect_error(untable(c(1.9,2.9)))
})


# ── further regressions found with the review ────────────────────────────────

test_that("groupApply keeps all combinations with drop = FALSE", {
  r <- groupApply(c(10,20), list(a=c("a.b","a"), b=c("c","b.c")), sum,
                  drop = FALSE)
  expect_equal(nrow(r), 4L)
  expect_equal(sum(r$x), 30)
})

test_that("groupApply rejects named results with other names", {
  expect_error(groupApply(1:2, 1:2, function(z)
    if (z == 1) c(A=1, B=2) else c(A=3, C=4)), "same names")
})

test_that("resolveFormula labels colliding cells uniquely", {
  d <- data.frame(y=1:2, a=c("a:b","a"), b=c("c","b:c"))
  r <- resolveFormula(y ~ a:b, d,
                      allowed=c("one-sample","two-sample-independent"))
  expect_equal(nlevels(r$group), 2L)
  expect_false(anyDuplicated(levels(r$group)) > 0)
})

test_that("moveAvg matches direct window means around NA and Inf", {
  x <- c(1, NA, 3, 4, Inf, 6, 7, -Inf, Inf, 10)
  ref <- c(NA, vapply(2:10, function(i) mean(x[(i-1):i]), 0))
  expect_identical(is.na(moveAvg(x, 2, "right")), is.na(ref))
  expect_equal(moveAvg(x, 2, "right")[!is.na(ref)], ref[!is.na(ref)])
})

test_that("collapseTable keeps the margins of untouched dimensions", {
  t <- table(g=c("a",NA,"b","a"), h=c("1","2","2","3"), useNA="ifany")
  r <- collapseTable(t, h=c("x","y","y"))
  expect_equal(c(margin.table(r, 1)), c(margin.table(t, 1)))
  expect_identical(dimnames(r)$g, dimnames(t)$g)
})

test_that("toWide rejects duplicate keys within a group", {
  expect_error(toWide(1:2, c("a","a"), by=c(1,1)), "duplicate")
})

test_that("recodeX places a level used only for NAs in definition order", {
  expect_identical(levels(recodeX(factor(c("a",NA)), M=NA, A="a")),
                   c("M","A"))
})

test_that("GCD and LCM reject inputs beyond 2^53", {
  expect_error(GCD(2^54, 2), "2\\^53")
  expect_error(LCM(2^54, 2), "2\\^53")
  expect_equal(GCD(2^53, 2^52), 2^52)
})

test_that("untable keeps explicit labels of a one-dimensional table", {
  expect_equal(untable(table(c(1,1,3)), type="as.numeric")[[1]], c(1,1,3))
  expect_equal(untable(c(2,0,1), type="as.numeric")[[1]], c(1,1,3))
  expect_error(untable(data.frame(f=1:2, Freq=c(1.5,1))), "whole numbers")
})


# ── regressions of 0.1.29 found in the second review ─────────────────────────

test_that("grouping variables named like arguments of paste()/order()", {
  for (nm in c("method", "sep", "collapse", "decreasing", "na.last")) {
    r <- groupApply(1:3, setNames(list(c("a","b","a")), nm), sum)
    expect_equal(r$x, c(4L, 2L), info = nm)
  }
  d <- data.frame(y = 1:4, sep = c("a","b","a","b"), method = c("u","u","v","v"))
  r <- resolveFormula(y ~ sep:method, d, allowed = "n-sample-independent")
  expect_equal(nlevels(r$group), 4L)
})

test_that("LCM gives 0 for a zero anywhere", {
  expect_equal(LCM(2^53, 3, 0), 0)
  expect_equal(LCM(0, 2^53, 3), 0)
})

test_that("collapseTable does not overflow on integer counts", {
  t <- as.table(array(c(2000000000L, 1000000000L), dim = 2,
                      dimnames = list(g = c("a", "b"))))
  expect_equal(c(collapseTable(t, g = c("x", "x"))), c(x = 3e9))
  expect_type(collapseTable(table(g = c("a","b","b")), g = c("x","x")), "integer")
})
