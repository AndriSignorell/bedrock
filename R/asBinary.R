
#' Coerce a Vector to Binary (0/1)
#'
#' A unified conversion utility for binary variables. Converts a logical,
#' numeric, factor, or character vector to a binary numeric vector coded
#' as 0 and 1.
#'
#' For **logical** input, `TRUE` is mapped to 1 and `FALSE`
#' to 0.
#'
#' For **numeric** input, values must already be 0 or 1 (or `NA`);
#' any other value raises an error. Both codes need not occur.
#'
#' For both, `pos = 0` (or `FALSE`) reverses the coding, `pos = 1` (or
#' `TRUE`) keeps it.
#'
#' For **factor** input, the vector must have exactly two levels; one of
#' them may be unobserved. By default the second level is coded as 1. Use
#' `pos` to specify which level should be coded as 1.
#'
#' For **character** input, the vector must have exactly two distinct
#' non-missing values, both observed. By default the alphabetically second
#' value is coded as 1. The same `pos` logic applies.
#'
#' @param x a logical, numeric, integer, factor, or character vector.
#' @param pos optional positive value, a single non-missing value. If
#'   supplied, observations equal to `pos` are coded as 1 and all others
#'   as 0. Must be one of the observed values or factor levels; for
#'   logical or numeric input, 0/`FALSE` or 1/`TRUE`.
#' @param warn logical. If `TRUE` (default), a warning is issued when
#'   a factor or character vector is coerced to binary without an explicit
#'   `pos`, indicating which value is coded as 1.
#'
#' @return a numeric vector of 0s and 1s (and `NA`s where present in
#'   `x`). For factor and character input, the result carries a
#'   `"coding"` attribute, a named integer vector documenting which
#'   original value was mapped to 0 and which to 1.
#'
#' @examples
#' # logical
#' asBinary(c(TRUE, FALSE, TRUE))
#'
#' # numeric (already binary), and reversed
#' asBinary(c(0, 1, 1, 0))
#' asBinary(c(0, 1, 1, 0), pos = 0)
#'
#' # factor: second level coded as 1 by default
#' asBinary(factor(c("control", "treatment", "control")))
#'
#' # factor with explicit positive value
#' asBinary(factor(c("control", "treatment", "control")), pos = "treatment")
#'
#' # character
#' asBinary(c("no", "yes", "no", "yes"))
#'
#' # character with explicit positive value
#' asBinary(c("F", "U", "F", "U"), pos = "F")
#'
#' @family data.recode
#' @concept binary
#' @concept encoding
#' @export
asBinary <- function(x, pos = NULL, warn = TRUE) {

  if (!is.null(pos) && (length(pos) != 1L || anyNA(pos)))
    stop("'pos' must be a single non-missing value")

  ## -------------------------------------------------------------------
  ## logical / numeric / integer: already 0/1, 'pos' may only reverse
  ## -------------------------------------------------------------------
  if (is.logical(x) || is.numeric(x)) {

    if (is.numeric(x) && !all(x %in% c(0, 1, NA)))
      stop("numeric 'x' must contain only 0, 1, or NA")

    result <- as.numeric(x)

    if (is.null(pos))
      return(result)

    if (!pos %in% c(0, 1))
      stop("'pos' must be 0 or 1 (FALSE or TRUE) for logical or numeric 'x'")

    return(if (pos == 1) result else 1 - result)
  }

  ## -------------------------------------------------------------------
  ## factor
  ## -------------------------------------------------------------------
  if (is.factor(x)) {

    lev <- levels(x)

    if (length(lev) != 2L)
      stop("factor 'x' must have exactly 2 levels")

    if (is.null(pos)) {
      pos <- lev[2L]

      if (warn)
        warning(
          gettextf("coercing factor to binary (0/1): using '%s' as '1'", pos),
          call. = FALSE
        )

    } else if (!pos %in% lev) {
      stop("'pos' must be one of the factor levels: ",
           paste(lev, collapse = ", "))
    }

    result <- as.numeric(x == pos)
    attr(result, "coding") <- setNamesX(c(0L, 1L), c(setdiff(lev, pos), pos))

    return(result)

  }

  ## -------------------------------------------------------------------
  ## character
  ## -------------------------------------------------------------------
  if (is.character(x)) {

    u <- sort(unique(x[!is.na(x)]))

    if (length(u) != 2L)
      stop("character 'x' must have exactly 2 distinct non-missing values")

    if (is.null(pos)) {
      pos <- u[2L]

      if (warn)
        warning(
          gettextf("coercing character to binary (0/1): using '%s' as '1'", pos),
          call. = FALSE
        )

    } else if (!pos %in% u) {
      stop("'pos' must be one of the unique values: ",
           paste(u, collapse = ", "))
    }

    result <- as.numeric(x == pos)
    attr(result, "coding") <- setNamesX(c(0L, 1L), c(setdiff(u, pos), pos))

    return(result)

  }

  ## -------------------------------------------------------------------
  ## fallback
  ## -------------------------------------------------------------------
  stop("unsupported type for 'x': ", class(x)[1L])
}
