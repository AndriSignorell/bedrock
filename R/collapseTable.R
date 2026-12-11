
#' Collapse Table Dimensions by Remapping Factor Levels
#'
#' Aggregates a `table` or `ftable` object by reassigning the levels
#' of one or more dimensions according to user-supplied mappings, and summing
#' the frequencies within each resulting level combination.
#'
#' @param x a `table` or `ftable` object with named dimensions.
#' @param ... named or unnamed mapping vectors specifying how levels of each
#'   dimension should be collapsed. Each mapping vector must have length equal
#'   to the number of levels in the corresponding dimension.
#' @param strict logical (default `TRUE`). Controls error handling.
#'
#' @details
#' Mapping vectors define how factor levels are reassigned. Element `i`
#' specifies the new label for the `i`-th original level. Repeated values
#' in a mapping vector cause the corresponding levels to be merged.
#'
#' **Argument matching**
#' \itemize{
#'   \item Named arguments are matched to dimensions by name
#'   (e.g., `age = c("young", "adult")`).
#'   \item Unnamed arguments are assigned to dimensions in order.
#'   \item Mixed usage assigns named arguments first, then remaining unnamed
#'   arguments in order.
#' }
#'
#' **Constraints**
#' \itemize{
#'   \item Each dimension may be specified at most once.
#'   \item Mapping vectors must have the same length as the number of levels
#'   of the corresponding dimension.
#'   \item `NA` values in mapping vectors are not allowed.
#' }
#'
#' **Level ordering**
#' The order of the resulting levels follows the first occurrence of each value
#' in the mapping vector.
#'
#' **Error handling**
#' \itemize{
#'   \item If `strict = TRUE`, unknown dimension names result in an error,
#'   and positional assignment of unnamed arguments produces a warning.
#'   \item If `strict = FALSE`, unknown dimensions produce a warning
#'   (and are ignored), and positional assignment is silent.
#' }
#'
#' @return a collapsed `table` object with updated dimensions and
#'   aggregated frequencies.
#'
#' @examples
#' tab <- xtabs(~ gear + cyl, data = mtcars)
#' tab
#'
#' # merge the 4- and 6-cylinder categories
#' collapseTable(tab, cyl = c("le6", "le6", "8"))
#'
#' # positional assignment (first dimension), silent with strict = FALSE
#' collapseTable(tab, c("3-4", "3-4", "5"), strict = FALSE)
#'
#' @family data.reshape
#' @concept reshape
#' @concept table
#' @export
collapseTable <- function(x, ..., strict = TRUE) {
  
  # --- 1. Input checks ---
  if (inherits(x, "ftable")) {
    x <- as.table(x)
  }
  
  if (!inherits(x, "table")) {
    stop("Argument 'x' must be a table or ftable object")
  }
  
  args   <- list(...)
  n_args <- length(args)
  
  if (n_args == 0L) {
    return(x)
  }
  
  tvars <- names(dimnames(x))
  if (is.null(tvars)) {
    stop("Table must have named dimensions")
  }
  
  if (n_args > length(tvars)) {
    stop(sprintf(
      "%d argument(s) passed but table has only %d dimension(s)",
      n_args, length(tvars)
    ))
  }
  
  # --- 2. Resolve argument names ---
  arg_names <- names(args)
  
  if (is.null(arg_names)) {
    # All unnamed: assign positionally; warn only in strict mode
    if (strict) warning("All arguments are unnamed; assigning to dimensions by position")
    names(args) <- tvars[seq_len(n_args)]
  } else {
    missing_idx <- which(!nzchar(arg_names))
    
    if (length(missing_idx) > 0L) {
      unused <- setdiff(tvars, arg_names[nzchar(arg_names)])
      
      if (length(unused) < length(missing_idx)) {
        stop("Not enough table dimensions for unnamed arguments")
      }
      
      names(args)[missing_idx] <- unused[seq_along(missing_idx)]
      
      if (strict)
        warning("Unnamed argument(s) assigned to dimension(s) by position: ",
                paste(names(args)[missing_idx], collapse = ", "))
    }
  }
  
  # --- 3. Map the level codes of each dimension ---
  # Everything works on integer codes and the original dimnames. The former
  # route via as.data.frame.table(), aggregate() and xtabs() went through
  # factors and a formula, and lost the cells of a dimension whose label is
  # NA (table(..., useNA = "ifany")) - in an untouched dimension, too.
  d     <- dim(x)
  dn    <- dimnames(x)
  map   <- lapply(d, seq_len)         # old code -> new code, per dimension
  newDn <- dn

  for (i in seq_len(n_args)) {

    var  <- names(args)[i]    # original dimension name
    vals <- args[[i]]

    if (!(var %in% tvars)) {
      msg <- sprintf("Dimension '%s' not found in table", var)
      if (strict) stop(msg) else { warning(msg); next }
    }

    k    <- match(var, tvars)
    nlev <- d[k]

    if (length(vals) != nlev) {
      stop(sprintf(
        "Mapping for '%s' has length %d but dimension has %d level(s)",
        var, length(vals), nlev
      ))
    }

    if (anyNA(vals)) {
      stop(sprintf("NA values in mapping for '%s' are not allowed", var))
    }

    vals       <- as.character(vals)
    new_levels <- vals[!duplicated(vals)]   # first-occurrence order
    map[[k]]   <- match(vals, new_levels)
    newDn[[k]] <- new_levels
  }

  # --- 4. Aggregate the cells by their new linear index ---
  newD <- lengths(newDn, use.names = FALSE)
  old  <- arrayInd(seq_along(x), d)
  lin  <- 1
  mult <- 1
  for (k in seq_along(d)) {
    lin  <- lin + (map[[k]][old[, k]] - 1L) * mult
    mult <- mult * newD[k]
  }

  # summed in double precision, as rowsum() overflows on integers; integer
  # counts are returned as integers again as long as the sums fit
  s   <- rowsum(as.double(x), lin, reorder = TRUE)
  res <- array(0, dim = newD, dimnames = newDn)
  res[as.numeric(rownames(s))] <- s[, 1L]
  if (is.integer(x) && all(abs(res) <= .Machine$integer.max, na.rm = TRUE))
    storage.mode(res) <- "integer"

  class(res) <- "table"

  res
}
