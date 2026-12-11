#' Test Whether an Argument Asks for Nothing
#'
#' @description
#' Tests whether an argument value means "draw nothing" or "use none" in the
#' suite's flexible argument pattern: `FALSE` or a single `NA` of any type.
#' Use it in functions whose arguments accept `TRUE`, `FALSE`/`NA`, a
#' selection vector or a list (design rules §6.3), so that every function
#' reads "nothing" the same way instead of testing for one of the two values
#' only.
#'
#' @details
#' `NULL` is not "nothing": in the flexible pattern it stands for the
#' package option or the theme, and is resolved by the caller. Neither is a
#' vector of length other than one, even if all its elements are `FALSE`
#' or `NA`; such a vector is a selection and is left to the caller to
#' validate.
#'
#' `NA` of any type counts (`NA`, `NA_integer_`, `NA_real_`,
#' `NA_character_`), and so does `NaN`, consistent with the suite's
#' missing-value policy.
#'
#' @param x the argument value to test.
#'
#' @return `TRUE` if `x` is `FALSE` or a single `NA`, otherwise `FALSE`.
#'   Always a single logical value, never `NA`.
#'
#' @seealso [callIf()], which applies the same pattern when calling a
#'   drawing function.
#'
#' @family data.predicate
#' @concept missing-value
#' @concept programming
#' @concept type-test
#'
#' @examples
#' isNone(FALSE)
#' ## [1] TRUE
#' isNone(NA)
#' ## [1] TRUE
#' isNone(NA_integer_)
#' ## [1] TRUE
#'
#' isNone(TRUE)
#' ## [1] FALSE
#' isNone(NULL)                 # default, not "nothing"
#' ## [1] FALSE
#' isNone(1:2)                  # a selection
#' ## [1] FALSE
#' isNone(c(FALSE, FALSE))      # length 2: a selection, not "nothing"
#' ## [1] FALSE
#'
#' # typical use in a function with a selection argument
#' drawRivers <- function(rivers = FALSE) {
#'   if (isNone(rivers)) return(invisible(integer(0)))
#'   if (isTRUE(rivers)) rivers <- 1:2
#'   rivers
#' }
#' drawRivers()
#' drawRivers(TRUE)
#' ## [1] 1 2
#'
#' @export
isNone <- function(x) {
  isFALSE(x) || (length(x) == 1L && is.atomic(x) && is.na(x))
}
