
#' Apply a Function by Groups and Return a Data Frame
#'
#' Splits a vector into groups, applies a function to each group and
#' returns the results as a plain data frame with one row per group: the
#' grouping variables first, then one column per element of the result.
#' This is the task [tapply()] and [aggregate()] cover with less handy
#' return values: [tapply()] returns a list matrix as soon as the function
#' yields more than one value, [aggregate()] a data frame with a matrix
#' column that looks like separate columns but cannot be addressed as such.
#'
#' The result of `FUN` determines the columns:
#' \describe{
#'   \item{a single value}{one column, named after the variable on the
#'     left-hand side of the formula (`name` in the default method), or
#'     after the value's name if it has one}
#'   \item{a named vector of length k}{k columns with these names, e.g.
#'     `est`, `lci`, `uci` for a confidence interval}
#'   \item{a one-row data frame}{its columns}
#' }
#' `FUN` must return results of the same length for all groups; anything
#' else is an error. Named results are matched by their names: the same
#' names in another order are rearranged to the order of the first group,
#' other names are an error. Unnamed results are taken by position.
#'
#' @param x a vector to be split into groups.
#' @param by a factor, or a list or data frame of factors, defining the
#'   groups. Other vectors are converted with [as.factor()]. Unnamed
#'   grouping variables are called `group` (one) or `group1`, `group2`,
#'   ... (several)
#' @param formula a formula `y ~ g1 + g2 + ...`, where `y` is the variable
#'   to be summarized and `g1`, `g2`, ... are the grouping variables
#' @param data a data frame containing the variables in `formula`
#' @param FUN the function applied to each group. Its first argument
#'   receives the values of the group
#' @param ... further arguments passed to `FUN`, e.g. `na.rm = TRUE`
#' @param drop logical; if `TRUE` (default), combinations of the grouping
#'   variables that do not occur in the data are dropped. If `FALSE`, they
#'   are kept and `FUN` is called with a zero-length vector
#' @param name the column name for a result of length one without a name.
#'   The formula method uses the name of the left-hand side
#'
#' @return A data frame with one row per group. The grouping variables come
#'   first, as factors with the levels (and ordering) of the input, sorted
#'   with the first one varying fastest as in [aggregate()]. The results
#'   follow, one column per element. Result names that clash with those of
#'   the grouping variables are made unique with [make.unique()]. The row
#'   names are reset.
#'
#' @details Observations with a missing value in a grouping variable are
#'   left out, as in [tapply()]. Missing values in `x` are passed on to
#'   `FUN` unchanged (the formula method uses `na.action = na.pass`), so
#'   that `FUN` decides how to treat them, e.g. via `na.rm = TRUE`.
#'
#' @seealso [tapply()], [aggregate()], [split()]
#'
#' @examples
#' # one value per group: one column
#' groupApply(breaks ~ tension, data = warpbreaks, FUN = mean)
#'
#' # several values per group: one column each
#' groupApply(breaks ~ tension + wool, data = warpbreaks, FUN = range)
#' groupApply(breaks ~ tension + wool, data = warpbreaks,
#'            FUN = quantile, probs = c(0.25, 0.5, 0.75))
#'
#' # the columns can be addressed directly
#' r <- groupApply(breaks ~ wool, data = warpbreaks, FUN = fivenum)
#' r
#' r$V3
#'
#' # a function returning a one-row data frame
#' meanSd <- function(x) data.frame(mean = mean(x), sd = sd(x))
#' groupApply(breaks ~ tension + wool, data = warpbreaks, FUN = meanSd)
#'
#' # the default method, with missing values left to FUN
#' x <- warpbreaks$breaks
#' x[1] <- NA
#' groupApply(x, by = list(tension = warpbreaks$tension),
#'            FUN = mean, na.rm = TRUE)
#'
#' # a confidence interval per group, e.g. with lumen::meanCI()
#' \dontrun{
#' groupApply(breaks ~ tension + wool, data = warpbreaks,
#'            FUN = lumen::meanCI)
#' }
#'
#' @family data.aggregation
#' @concept grouping
#' @export
groupApply <- function(x, ...) {
  UseMethod("groupApply")
}


#' @rdname groupApply
#' @export
groupApply.formula <- function(formula, data, FUN, ..., drop = TRUE) {

  if (length(formula) != 3L)
    stop("'formula' must have a left-hand side: y ~ g1 + g2 + ...",
         call. = FALSE)

  mf <- stats::model.frame(formula, data = data, na.action = stats::na.pass)

  if (ncol(mf) < 2L)
    stop("'formula' needs at least one grouping variable on the right",
         call. = FALSE)

  groupApply.default(mf[[1L]], by = mf[-1L], FUN = FUN, ...,
                     drop = drop, name = names(mf)[1L])
}


#' @rdname groupApply
#' @export
groupApply.default <- function(x, by, FUN, ..., drop = TRUE, name = "x") {

  FUN <- match.fun(FUN)

  if (!is.list(by))
    by <- list(by)
  by <- as.list(by)

  if (any(lengths(by) != length(x)))
    stop("all grouping variables in 'by' must have the same length as 'x'",
         call. = FALSE)

  nms <- names(by) %||% character(length(by))
  unnamed <- !nzchar(nms)
  nms[unnamed] <- if (length(by) == 1L) "group" else
    paste0("group", seq_along(by))[unnamed]
  names(by) <- nms

  by <- lapply(by, as.factor)

  # cells from the integer codes of the factors, the first one varying
  # fastest as in aggregate(); the keys keep the levels and the ordering
  # of the input
  cells <- .cells(by, drop = drop)
  keys  <- .cellKeys(by, cells)
  idx   <- split(seq_along(x), factor(cells$id, levels = seq_len(cells$n)))

  if (!length(idx)) {
    rownames(keys) <- NULL
    return(keys)
  }

  # POSIXlt is a list inside and no valid column; data.frame() converts it too
  res <- lapply(idx, function(i) {
    r <- FUN(x[i], ...)
    if (inherits(r, "POSIXlt")) as.POSIXct(r) else r
  })

  if (all(vapply(res, is.data.frame, logical(1L)))) {

    if (any(vapply(res, nrow, integer(1L)) != 1L))
      stop("'FUN' must return a data frame with one row", call. = FALSE)
    out <- do.call(rbind, unname(res))

  } else {

    if (any(vapply(res, is.data.frame, logical(1L))))
      stop("'FUN' must return either vectors or data frames for all groups",
           call. = FALSE)
    if (length(unique(lengths(res))) != 1L)
      stop("'FUN' must return results of the same length for all groups",
           call. = FALSE)

    # named results are matched by name, not by position: a result with
    # the same unique names in another order is rearranged, one with other
    # names is an error. Unnamed results are taken by position.
    resNames <- names(res[[1L]])
    if (!is.null(resNames) && !anyDuplicated(resNames) && all(nzchar(resNames))) {
      res <- lapply(res, function(r) {
        nr <- names(r)
        if (is.null(nr) || identical(nr, resNames))
          return(r)
        if (anyDuplicated(nr) || !setequal(nr, resNames))
          stop("'FUN' must return results with the same names for all groups",
               call. = FALSE)
        r[resNames]
      })
    }

    k <- length(res[[1L]])
    if (k == 0L || any(vapply(res, is.list, logical(1L)))) {
      out <- as.data.frame(do.call(rbind, lapply(unname(res), unclass)),
                           stringsAsFactors = FALSE)
    } else {
      # column by column, so that factors, dates etc. keep their class
      out <- lapply(seq_len(k), function(j)
        .combine(lapply(unname(res), `[[`, j)))
      out <- structure(out, names = paste0("V", seq_len(k)),
                       class = "data.frame",
                       row.names = .set_row_names(length(res)))
    }

    names(out) <- if (!is.null(resNames)) resNames
                  else if (ncol(out) == 1L) name
                  else paste0("V", seq_len(ncol(out)))
  }

  allNames <- make.unique(c(names(keys), names(out)))
  names(out) <- allNames[-seq_along(keys)]

  out <- cbind(keys, out)
  rownames(out) <- NULL
  out
}


# == internal helper functions =================================================

# Combine single values with c(), keeping the class. c() dispatches on its
# first argument only, so a plain NA (a group without a result) is first
# given the class of the others.
#' @noRd
.combine <- function(lst) {
  obj <- vapply(lst, is.object, logical(1L))
  if (any(obj)) {
    missingValue <- lst[[which(obj)[1L]]][NA_integer_]
    plainNA <- !obj & vapply(lst, function(z) is.na(z), logical(1L))
    lst[plainNA] <- list(missingValue)
  }
  do.call(c, lst)
}
