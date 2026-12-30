
#' Reshape Between Long and Wide Format
#'
#' Reshape data between long and wide format using a grouping variable.
#'
#' `toLong()` expects `x` to be a matrix, table, data frame, or list and
#' reshapes it to a long data frame representation. `toWide()` expects a vector
#' `x` and a grouping vector `groups`, and reshapes the values into one column
#' per group.
#'
#' @name long-wide-reshape
#'
#' @param x object to reshape. For `toLong()`, a matrix, table, data frame, or
#'   list. For `toWide()`, a vector.
#' @param groups grouping vector used to define the columns in the wide result.
#' @param by optional vector used to align values row-wise when reshaping to
#'   wide format. If `NULL`, values are aligned by their order within each
#'   group; names of `x` are ignored. Otherwise the rows are the sorted
#'   unique values of `by`, returned as first column `by`; a value of `by`
#'   must not occur twice within the same group.
#' @param varNames optional character vector of column names for the result.
#' @param includeRowNames logical. If `TRUE`, append a column containing the row
#'   names of `x` when reshaping to long format.
#'
#' @return
#' a reshaped object of class `data.frame`.
#'
#' @seealso [reshape()], [stack()], [unstack()]
#'
#' @examples
#' d.x <- read.table(header = TRUE, text = "
#' AA BB CC DD EE FF GG
#' 7.9 18.1 13.3 6.2 9.3 8.3 10.6
#' 9.8 14.0 13.6 7.9 2.9 9.1 13.0
#' 6.4 17.4 16.0 10.9 8.6 11.7 17.5
#' ")
#'
#' toLong(d.x)
#'
#' # to wide by row order
#' toWide(PlantGrowth$weight, PlantGrowth$group)
#'
#' # to wide aligned by key
#' set.seed(41)
#' PlantGrowth$nr <- c(sample(12, 10), sample(12, 10), sample(12, 10))
#' toWide(PlantGrowth$weight, PlantGrowth$group, by = PlantGrowth$nr)
#'


#' @family data.reshape
#' @concept reshape
#' @concept table
#' @export
toLong <- function(x, varNames = NULL, includeRowNames = FALSE) {
  if (!is.list(x)) {
    if (is.table(x)) {
      # as.data.frame() would return the long frequency form (Var1,
      # Var2, Freq) -- we need the rectangular structure
      if (length(dim(x)) != 2L)
        stop("only 2-dimensional tables are supported")
      x <- as.data.frame.matrix(x)
    } else if (is.matrix(x)) {
      x <- as.data.frame(x)
    }
    lst <- as.list(x)
  } else {
    lst <- x
  }
  
  groupNames <- names(lst)
  if (is.null(groupNames)) {
    groupNames <- paste0("X", seq_along(lst))
  }
  
  res <- data.frame(
    rep(groupNames, lengths(lst)),
    unlist(lst),
    stringsAsFactors = FALSE
  )
  
  rownames(res) <- NULL
  
  if (!is.null(rownames(x))) {
    # "a.b" + "c" and "a" + "b.c" give the same label
    rownames(res) <- make.unique(do.call(
      paste,
      c(expand.grid(rownames(x), groupNames), sep = ".")
    ))
  }
  
  if (includeRowNames && !is.null(rownames(x))) {
    res <- appendX(
      res,
      rep(rownames(x), times = length(lst)),
      after = 2
    )
  }
  
  if (is.null(varNames)) {
    varNames <- c("groups", "x", "rowNames")
  }
  
  colnames(res) <- varNames[seq_len(ncol(res))]
  
  res
}


#' @rdname long-wide-reshape
#' @family data.reshape
#' @concept reshape
#' @concept table
#' @export
toWide <- function(x, groups, by = NULL, varNames = NULL) {

  if (length(groups) != length(x))
    stop("'groups' must have the same length as 'x'", call. = FALSE)
  if (!is.null(by) && length(by) != length(x))
    stop("'by' must have the same length as 'x'", call. = FALSE)

  groups <- factor(groups)
  lev    <- levels(groups)
  ok     <- !is.na(groups)

  # names of x play no part: the values are aligned by their position
  # within the group, or by 'by'
  x <- unname(x)

  if (is.null(by)) {
    # running number within the group
    row <- integer(length(x))
    row[ok] <- stats::ave(seq_len(sum(ok)), groups[ok], FUN = seq_along)
    nr  <- max(0L, row[ok])
  } else {
    if (anyDuplicated(data.frame(by = by, g = groups)[ok, , drop = FALSE]))
      stop("'by' must not contain duplicate values within a group",
           call. = FALSE)
    keys <- sort(unique(by[ok]), na.last = TRUE)
    row  <- match(by, keys)
    nr   <- length(keys)
  }

  # one column per group, built directly in its final position; x[NA]
  # yields a missing value of the type and class of x
  cols <- lapply(lev, function(l) {
    i <- which(ok & groups == l)
    v <- x[rep(NA_integer_, nr)]
    v[row[i]] <- x[i]
    v
  })
  names(cols) <- varNames %||% lev

  if (!is.null(by))
    cols <- c(list(by = keys), cols)

  as.data.frame(cols, optional = TRUE, stringsAsFactors = FALSE)
}
