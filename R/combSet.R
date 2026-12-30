
#' Samples for Combinations of a Set
#'
#' Return the value sets of combinations.
#'
#' @details
#' Depending on `output`, the result is returned either as:
#'
#' \itemize{
#'   \item a matrix with one combination per row
#'   \item a flat list where each element represents one combination
#' }
#'
#' If `m` contains more than one value, combinations are generated
#' independently for each value of `m`.
#'
#' @param x a vector of numeric values or characters.
#'   Character values need not be unique.
#' @param m number of elements to choose.
#'   May be a vector.
#' @param replace logical. Should repetition of the same element
#'   be allowed? Default is `FALSE`.
#' @param ordered logical; whether order matters.
#'   Default is `FALSE`.
#' @param output character string specifying the output representation.
#'   One of `"matrix"` (return combinations as a matrix, the default)
#'   or `"list"` (return combinations as a flat list).
#'
#' @return
#' if `output = "matrix"`:
#'
#' \itemize{
#'   \item a matrix with one combination per row.
#'   \item if `length(m) > 1`, a list of matrices.
#' }
#'
#' If `output = "list"`:
#'
#' \itemize{
#'   \item a flat list with one element per combination.
#' }
#'
#' @seealso
#' [combn()], [choose()], [factorial()],
#' `vignette("Combinatorics")`
#'
#' @examples
#' x <- letters[1:4]
#' m <- 2
#'
#' # combinations with replacement
#' combSet(x, m, replace = TRUE, ordered = FALSE)
#'
#' # ordered combinations with replacement
#' combSet(x, m, replace = TRUE, ordered = TRUE)
#'
#' # ordered combinations without replacement
#' combSet(x, m, replace = FALSE, ordered = TRUE)
#'
#' # unordered combinations without replacement
#' combSet(x, m, replace = FALSE, ordered = FALSE)
#'
#' # return as flat list
#' x <- letters[1:5]
#'
#' combSet(
#'   x = x,
#'   m = c(1, 3, 5),
#'   output = "list"
#' )
#'
#' @family combinatorics
#' @concept combinatorics
#' @concept sampling
#' @export
combSet <- function(x,
                    m,
                    replace = FALSE,
                    ordered = FALSE,
                    output = c("matrix", "list")) {

  output <- match.arg(output)

  if (length(m) > 1L) {

    res <- lapply(
      m,
      function(i)
        combSet(
          x       = x,
          m       = i,
          replace = replace,
          ordered = ordered,
          output  = "matrix"
        )
    )

  } else {

    if (replace) {

      res <- as.matrix(
        do.call(
          expand.grid,
          c(rep(list(x), m), list(stringsAsFactors = FALSE))
        )
      )

      dimnames(res) <- NULL

      if (!ordered) {
        if (m > 1L) {
          res <- unique(t(apply(res, 1L, sort, na.last = TRUE)))
        } else {
          # apply() would drop the dimension for m = 1 and t() would
          # flip the result into a single row
          res <- unique(res)
        }
      }

    } else {

      # combine positions, not values: combn(5, m) would mean 1:5
      idx <- combn(seq_along(x), m)

      if (ordered) {

        # permn() returns a matrix directly
        res <- do.call(
          rbind,
          lapply(seq_len(ncol(idx)), function(j) permn(x[idx[, j]]))
        )

      } else {

        res <- matrix(x[idx], ncol = m, byrow = TRUE)
      }
    }
  }

  if (output == "list") {

    if (is.list(res)) {

      res <- do.call(
        c,
        lapply(
          res,
          function(x) {
            as.list(
              as.data.frame(t(x), stringsAsFactors = FALSE)
            )
          }
        )
      )

    } else {

      res <- as.list(
        as.data.frame(
          t(res),
          stringsAsFactors = FALSE
        )
      )
    }

    names(res) <- NULL
  }

  res

}
