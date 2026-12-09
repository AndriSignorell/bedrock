#' Convert a Text Table to a Table Object
#'
#' Parses a whitespace-separated text table into an object of class
#' \code{"table"}. Row and column names are detected automatically: a
#' first row (column) consisting only of non-numeric tokens is used as
#' column (row) names. Numeric labels must be quoted.
#'
#' @param x a single character string containing the text table.
#' @param dnn optional character vector of length 2, the names of the
#'   dimnames (row variable, column variable).
#'
#' @return A two-dimensional object of class \code{"table"}. If all
#'   non-missing entries are representable as R integers and no entry
#'   is \code{NaN}, the storage mode is integer.
#'
#' @examples
#' parseTable("
#'      B1 B2 B3
#'   A1 10 20 30
#'   A2 40 50 60
#' ", dnn = c("A", "B"))
#'
#' parseTable("
#'   '2020' '2021'
#'   10 20
#'   30 40
#' ")
#'
#' @export
parseTable <- function(x, dnn = NULL) {

  if (!is.character(x) || length(x) != 1L || is.na(x))
    stop("'x' must be a single character string.")

  if (!is.null(dnn) && (!is.character(dnn) || length(dnn) != 2L))
    stop("'dnn' must be a character vector of length 2.")

  lines <- trimws(strsplit(x, "\n", fixed = TRUE)[[1L]], whitespace = "[[:space:]]")
  lines <- lines[nzchar(lines)]

  if (!length(lines))
    stop("The table is empty.")

  # tokens: double-quoted, single-quoted or unquoted,
  # each delimited by whitespace or the line boundary
  pattern <- "(?<!\\S)(?:\"[^\"]*\"|'[^']*'|[^[:space:]'\"]+)(?!\\S)"

  fields <- lapply(lines, function(line) {
    if (nzchar(trimws(gsub(pattern, "", line, perl = TRUE), whitespace = "[[:space:]]")))
      stop("Invalid quoting in line: ", line)
    regmatches(line, gregexpr(pattern, line, perl = TRUE))[[1L]]
  })

  isQuoted <- function(z) grepl("^(['\"]).*\\1$", z, perl = TRUE)
  unquote  <- function(z) sub("^(['\"])(.*)\\1$", "\\2", z, perl = TRUE)
  isNumber <- function(z) {
    num <- suppressWarnings(as.numeric(z))
    !isQuoted(z) & (z == "NA" | !is.na(num) | is.nan(num))
  }

  # column names
  colNames <- NULL
  if (!any(isNumber(fields[[1L]]))) {
    colNames <- unquote(fields[[1L]])
    fields <- fields[-1L]
  }

  if (!length(fields))
    stop("The table contains no data.")

  # row names
  first <- vapply(fields, `[`, "", 1L)
  rowNames <- NULL
  if (!any(isNumber(first))) {
    rowNames <- unquote(first)
    fields <- lapply(fields, `[`, -1L)
  }

  widths <- lengths(fields)

  if (widths[1L] == 0L || any(widths != widths[1L]))
    stop("All data rows must have the same number of values.")

  if (!is.null(colNames) && length(colNames) != widths[1L])
    stop("Column names do not match the number of columns.")

  values <- unlist(fields, use.names = FALSE)

  if (!all(isNumber(values)))
    stop("All table entries must be numeric.")

  # as.numeric("NA") warns (R_strtod does not parse "NA"), so map it first
  values[values == "NA"] <- NA_character_
  values <- as.numeric(values)

  if (!any(is.nan(values)) &&
      all(values == trunc(values) &
          abs(values) <= .Machine$integer.max, na.rm = TRUE))
    values <- as.integer(values)

  dn <- list(rowNames, colNames)
  names(dn) <- dnn

  as.table(matrix(values, nrow = length(fields), byrow = TRUE,
                  dimnames = dn))
}
