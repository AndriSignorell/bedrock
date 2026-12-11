
# Cells of several grouping factors
#
# The common mechanism behind groupApply() and resolveFormula(): the cells
# are identified by the integer codes of the factors, never by their
# labels. interaction() and paste() build the cells from the labels, so
# that two different combinations whose labels concatenate to the same
# string, ("a.b", "c") and ("a", "b.c") with sep = ".", fall into one cell.
# No separator avoids this, since the labels may contain any of them.
#
# With drop = TRUE only the observed combinations are coded and sorted, so
# that the cost depends on the number of observations, not on the product
# of the numbers of levels (2 factors with 10'000 levels each would
# otherwise yield 1e8 potential cells).
#
# Value: a list with
#   id    integer, the cell of each observation, NA if a factor is missing
#   codes list of integer vectors, the level codes of each factor per cell,
#         the first factor varying fastest (as interaction(lex.order = FALSE))
#   n     the number of cells
#
# Observations with a missing value in one of the factors belong to no
# cell. A level NA, which a factor may contain (addNA()), has a code and
# is an ordinary level.
#' @noRd
.cells <- function(fl, drop = TRUE) {

  fl    <- lapply(fl, as.factor)
  # unnamed: in do.call(paste, ...) and do.call(order, ...) below, the
  # names of the grouping variables would otherwise be taken as arguments
  # (a variable called 'sep', 'collapse' or 'method')
  codes <- unname(lapply(fl, as.integer))
  ok    <- !Reduce(`|`, lapply(codes, is.na), FALSE)

  # integer codes joined by a non-digit cannot collide
  .key <- function(cl) do.call(paste, c(cl, sep = "."))

  if (drop) {
    obs   <- lapply(codes, `[`, ok)
    key   <- .key(obs)
    first <- !duplicated(key)
    grid  <- lapply(obs, `[`, first)
    o     <- do.call(order, rev(grid))
    grid  <- lapply(grid, `[`, o)
    gkey  <- key[first][o]
  } else {
    grid  <- unname(as.list(expand.grid(lapply(fl, function(f) seq_len(nlevels(f))),
                                        KEEP.OUT.ATTRS = FALSE)))
    gkey  <- .key(grid)
    key   <- .key(lapply(codes, `[`, ok))
  }

  id     <- rep(NA_integer_, length(ok))
  id[ok] <- match(key, gkey)

  list(id = id, codes = grid, n = length(gkey))
}


# The cells as factors with the levels and the ordering of the input, one
# per grouping variable
#' @noRd
.cellKeys <- function(fl, cells) {
  keys <- Map(function(f, cd)
    structure(cd, levels = levels(f),
              class = c(if (is.ordered(f)) "ordered", "factor")),
    lapply(fl, as.factor), cells$codes)
  structure(keys, names = names(fl), class = "data.frame",
            row.names = .set_row_names(cells$n))
}


# The cells as one factor with readable labels. Labels are built only
# after the cells have been formed; should two different cells still get
# the same label, they are told apart by make.unique().
#' @noRd
.cellFactor <- function(fl, drop = TRUE, sep = ":") {
  cells <- .cells(fl, drop = drop)
  fl    <- lapply(fl, as.factor)
  lab   <- do.call(paste, c(Map(function(f, cd) levels(f)[cd], unname(fl), cells$codes),
                            sep = sep))
  structure(cells$id, levels = make.unique(lab), class = "factor")
}
