
#' Type Coercion Shortcuts
#'
#' Concise aliases for common base R coercion functions.
#' `num()`, `int()`, `chr()` wrap `as.numeric()`, `as.integer()`, and
#' `as.character()`, but keep the shape of `x`.
#' `nchr()` handles the common pitfall of coercing factors to numeric.
#' `bin()` converts a binary vector to logical.
#'
#' @details
#' The base coercion functions drop all attributes, so a matrix comes back
#' as a plain vector. `num()`, `int()`, `chr()` and `nchr()` change only the
#' type: names, and `dim` and `dimnames` of a matrix, array or table, are
#' kept. The class is not (a table becomes a matrix or array), nor are
#' other attributes. This holds for conversions that keep the length; if a
#' class-specific method returns a different length, its result is passed
#' on unchanged.
#'
#' \describe{
#'   \item{`num(x, ...)`}{`as.numeric(x)`, keeping the shape. A factor
#'     gives its integer codes, as in base R; use `nchr()` for the
#'     values of the labels.}
#'   \item{`int(x, ...)`}{`as.integer(x)`, keeping the shape.}
#'   \item{`chr(x, ...)`}{`as.character(x)`, keeping the shape.}
#'   \item{`nchr(x)`}{numeric values of `x`, keeping the shape. For a
#'     factor these are the values of its labels, avoiding the trap of
#'     `as.numeric(factor)` returning the internal integer codes; any
#'     other input goes to `as.numeric()` directly, so numbers keep their
#'     full precision and logicals become 0/1, which a detour through
#'     `as.character()` would lose.}
#'   \item{`bin(x, ...)`}{`as.logical(asBinary(x))`: 1 becomes `TRUE`,
#'     0 `FALSE`. Which input is accepted and which value is coded as 1
#'     is decided by [asBinary()], see there. To reverse, name the value
#'     that becomes `TRUE` with `pos` (passed to [asBinary()]):
#'     `bin(x, pos = "no")` turns the values and the `"coding"` attribute
#'     together. `!bin(x)` would turn the values only and leave `coding`
#'     describing the opposite mapping.}
#' }
#'
#' @param x a vector. For `bin()`, any input [asBinary()] accepts.
#' @param ... further arguments passed to the underlying base function
#'   (`as.numeric`, `as.integer`, `as.character`, or
#'   [asBinary()]).
#' @param warn logical, passed to [asBinary()]. `FALSE` (default)
#'   suppresses its warning.
#'
#' @return a vector, matrix or array of the target type with the names,
#'   `dim` and `dimnames` of `x`; for `bin()`, a logical vector of the
#'   same length as `x`.
#'
#' @examples
#' num("3.14")
#' num(c(a = "1", b = "2"))                # names kept
#' str(num(VADeaths))                      # still a 5 x 4 matrix
#' int(table(c(1, 1, 2)))                  # dims kept, class dropped
#' int(3.9)                               # truncates, does not round
#' chr(1:3)
#' nchr(factor(c("1.5", "2.0", "1.5"))) # correct: 1.5 2.0 1.5
#' as.numeric(factor(c("1.5", "2.0")))  # wrong:   1   2
#'
#' bin(c(0L, 1L, 0L, 1L))
#' bin(c("no", "yes", "no"))            # "no" -> FALSE, "yes" -> TRUE
#' bin(c("no", "yes", "no"), pos = "no") # reversed: "no" -> TRUE
#' bin(factor(c("m", "w", "m")))        # "m" -> FALSE, "w" -> TRUE
#'
#' @seealso [nf()], [asBinary()] 
#' @name type-aliases
#' @family data.coerce
#' @concept type-coercion
#' @aliases num int chr nchr bin
NULL


#' @rdname type-aliases
#' @export
num <- function(x, ...) .keepShape(as.numeric(x, ...), x)

#' @rdname type-aliases
#' @export
int <- function(x, ...) .keepShape(as.integer(x, ...), x)

#' @rdname type-aliases
#' @export
chr <- function(x, ...) .keepShape(as.character(x, ...), x)

#' @rdname type-aliases
#' @export
nchr <- function(x) {
  # only the labels that occur: converting levels(x) would warn about
  # unused non-numeric levels, e.g. after filtering. Numeric input goes to
  # as.numeric() directly and keeps its full precision.
  val <- if (is.factor(x)) as.character(x) else x
  .keepShape(as.numeric(val), x)
}

#' @rdname type-aliases
#' @export
bin <- function(x, ..., warn = FALSE) {
  b <- asBinary(x, ..., warn = warn)
  result <- as.logical(b)
  attr(result, "coding") <- attr(b, "coding")
  result
}


# Base coercion drops all attributes: put the shape of 'x' back on the
# result, names for a vector, dim and dimnames for a matrix, array or
# table. Class and further attributes stay dropped, as in base R.
.keepShape <- function(out, x) {

  if (length(out) != length(x))
    return(out)

  # is.array(), not dim(): a data frame has dims but is no array
  if (is.array(x)) {
    dim(out)      <- dim(x)
    dimnames(out) <- dimnames(x)
  } else {
    names(out) <- names(x)
  }

  out
}
