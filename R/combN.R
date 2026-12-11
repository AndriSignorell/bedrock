
#' Number of Combinations of a Set
#'
#' Return the number of combinations with and without replacement and order.
#'
#' @param n number of elements from which to choose.
#' @param m number of elements to choose. For `combSet` can `m` be a
#' numeric vector too.
#' @param replace logical; whether repetition of the same element is allowed.
#' Defaults to `FALSE`.
#' @param ordered logical. Does the order matter? Default is `FALSE`.
#'
#' @return a numeric value.
#'
#' @seealso [combn()], [choose()], [factorial()],
#' `vignette("Combinatorics", package = "bedrock")`
#'
#' @examples
#' n <- 5; m <- 2
#' combN(n, m, replace=TRUE, ordered=FALSE)
#' combN(n, m, replace=TRUE, ordered=TRUE)
#' combN(n, m, replace=FALSE, ordered=TRUE)
#' combN(n, m, replace=FALSE, ordered=FALSE)
#'
#' @family combinatorics
#' @concept combinatorics
#' @concept number-theory
#' @export
combN <- function(n, m, replace = FALSE, ordered = FALSE) {
  # return the number for the 4 combinatoric cases

  if (replace) {
    res <- n^m
    if (!ordered) {
      res <- choose(n + m - 1, m)
    }
  } else {
    if (m > n)
      return(0)

    if (ordered) {
      # the falling factorial n * (n-1) * ... * (n-m+1)
      res <- .fallingFactorial(n, m)
    } else {
      res <- choose(n, m)
    }
  }

  return(res)

}



# Falling factorial n * (n-1) * ... * (n-m+1), the number of ordered
# selections of m out of n.
#
# For whole non-negative arguments the product is formed directly, so the
# result is exact as long as it stays below 2^53. The former
# exp(lgamma(n + 1) - lgamma(n - m + 1)) took the difference of two large,
# nearly equal numbers and lost the last digits before the exponential;
# rounding afterwards could not recover them (combN(1e9, 1, ordered = TRUE)
# gave 1000000765). The loop ends at the latest when the product
# overflows, which for large n happens after a few hundred factors, so
# no seq_len(m) is ever materialised. Other arguments keep the gamma
# function formula.
#' @noRd
.fallingFactorial <- function(n, m) {

  if (!(n >= 0 && m >= 0 && n %% 1 == 0 && m %% 1 == 0))
    return(round(exp(lgamma(n + 1) - lgamma(n - m + 1))))

  res <- 1
  k   <- 0
  while (k < m) {
    res <- res * (n - k)
    if (is.infinite(res)) break
    k <- k + 1
  }
  res
}
