
#' Moving Average
#'
#' Computes a simple moving average (running mean) of a numeric vector
#' or time series.
#'
#' @details
#' The core computation uses block-wise partial sums for O(n) efficiency.
#' No differences are taken, so that small values next to very large ones keep
#' their precision:
#' \deqn{
#'   \bar x_i = \frac{1}{k}\sum_{j} x_{i+j}
#' }
#' where the summation range depends on `align`.
#'
#' **Even-order windows and center alignment**
#'
#' For even `order`, centering is ambiguous.  This implementation
#' averages the two adjacent right-aligned windows of width `order`,
#' which is the convention used by `forecast::ma()`.
#'
#' **Boundary handling (`endrule = "trim"`)**
#'
#' At the boundaries the window is contracted to include only the
#' available observations.  For center alignment with even `order`,
#' the boundary window width at position \eqn{i} is
#' \eqn{i + \lfloor order/2 \rfloor}.
#'
#' **Missing and non-finite values**
#'
#' A moving-average value is `NA` exactly when its window contains a
#' missing value (`NA` or `NaN`); the windows before and after are not
#' affected. A window containing `Inf` yields `Inf`, one containing `-Inf`
#' yields `-Inf`, and one containing both yields `NaN`, as [mean()] would.
#' The sums are accumulated in double precision, so integer input cannot
#' overflow. There is no `na.rm` option; pre-filter with `x[!is.na(x)]` if
#' needed (note this changes index positions).
#'
#' @param x       a univariate numeric vector or `ts` object.
#'   Matrices and multi-column objects are not supported.
#' @param order   a single positive integer giving the window width.
#'   Must satisfy `1 <= order <= length(x)`.
#' @param align   a character string controlling how the window is
#'   positioned relative to each output value:
#'   \describe{
#'     \item{`"center"`}{default.  The window is centred on the
#'       current observation.  For odd `order` the window is
#'       symmetric; for even `order` see Details.}
#'     \item{`"left"`}{the window starts at the current observation
#'       and extends to the right.}
#'     \item{`"right"`}{the window ends at the current observation
#'       and extends to the left.}
#'   }
#' @param endrule a character string indicating how boundary values
#'   (where a full window is unavailable) are handled:
#'   \describe{
#'     \item{`"NA"`}{default.  Boundary values are left as
#'       `NA`.}
#'     \item{`"keep"`}{boundary values are taken from the original
#'       `x`.}
#'     \item{`"constant"`}{boundary values are filled with the
#'       nearest computed moving-average value.}
#'     \item{`"trim"`}{boundary values are computed from all
#'       available observations in a progressively smaller window.}
#'   }
#'
#' @return a vector of the same length and class as `x`, with
#'   `NA` at boundary positions unless `endrule` specifies
#'   otherwise.
#'
#' @examples
#' moveAvg(AirPassengers, order = 5)
#' moveAvg(AirPassengers, order = 5, endrule = "trim")
#' moveAvg(AirPassengers, order = 4, align = "right", endrule = "constant")
#'
#' @seealso `zoo::rollmean()`, `forecast::ma()`, [runmed()]
#'
#' @family vector.window
#' @concept moving-window
#' @export
moveAvg <- function(x,
                    order,
                    align   = c("center", "left", "right"),
                    endrule = c("NA", "keep", "constant", "trim")) {
  
  # --- input checks --------------------------------------------------
  if (!is.null(dim(x)))
    stop("'x' must be a univariate vector or time series, not a matrix.")
  if (!is.numeric(x))
    stop("'x' must be numeric.")
  
  if (!is.numeric(order) || length(order) != 1L ||
      is.na(order) || order < 1L || order %% 1 != 0)
    stop("'order' must be a single positive integer.")
  
  n <- length(x)
  order <- as.integer(order)
  
  if (order > n)
    stop("'order' must be <= length(x) (", n, ").")
  
  # order == 1: moving average is the series itself
  if (order == 1L)
    return(x)
  
  align   <- match.arg(align)
  endrule <- match.arg(endrule)
  
  # --- cumulative-sum core -------------------------------------------
  # cs[i+1] - cs[j] = sum(x[j:i]), so a window of width `order` ending
  # at position i is cs[i+1] - cs[i - order + 1].
  # `ma` contains right-aligned running means for positions order..n.
  ma <- .winMean(x, order)
  
  # --- align running means into output --------------------------------
  z <- rep(NA_real_, n)
  
  if (align == "right") {
    
    z[order:n] <- ma
    bnd       <- seq_len(order - 1L)
    bndConst <- rep(order, length(bnd))
    
  } else if (align == "left") {
    
    z[1:(n - order + 1L)] <- ma
    bnd       <- (n - order + 2L):n
    bndConst <- rep(n - order + 1L, length(bnd))
    
  } else {
    # center alignment
    k2 <- order %/% 2L
    
    if (order %% 2L == 1L) {
      # odd window: exactly symmetric
      z[(k2 + 1L):(n - k2)] <- ma
    } else if (n > order) {
      # even window: average the two adjacent right-aligned windows
      z[(k2 + 1L):(n - k2)] <-
        (ma[seq_len(length(ma) - 1L)] + ma[seq_len(length(ma) - 1L) + 1L]) / 2
    }
    # even window with order == n: no interior points, all cells are
    # boundary cells and are handled by the endrule below
    
    bnd       <- c(seq_len(k2), (n - k2 + 1L):n)
    bndConst <- c(rep(k2 + 1L, k2), rep(n - k2, k2))
  }
  
  # --- end rules ------------------------------------------------------
  if (endrule == "keep") {
    
    z[bnd] <- x[bnd]
    
  } else if (endrule == "constant") {
    
    z[bnd] <- z[bndConst]
    
  } else if (endrule == "trim") {
    
    if (align == "right") {
      for (i in seq_len(order - 1L))
        z[i] <- mean(x[seq_len(i)])
      
    } else if (align == "left") {
      for (i in seq_len(order - 1L))
        z[n - i + 1L] <- mean(x[(n - i + 1L):n])
      
    } else {
      k2 <- order %/% 2L
      for (i in seq_len(k2)) {
        z[i]          <- mean(x[seq_len(i + k2)])
        z[n - i + 1L] <- mean(x[(n - k2 - i + 1L):n])
      }
    }
  }
  # endrule == "NA": boundaries stay NA — nothing to do
  
  # --- preserve ts attributes (tsp, class) ----------------------------
  mostattributes(z) <- attributes(x)
  z
}


# Right-aligned means of all complete windows of width `order`, i.e. for
# the positions order..n, in O(n).
#
# The window sums are built without any subtraction: the series is cut into
# blocks of length 'order', and a window is the tail of one block plus the
# head of the next. The difference of two cumulative sums would also be O(n),
# but loses small values next to large ones (1e18, 1, 1). Non-finite values
# are replaced by 0 and counted separately; a window is then masked by the
# number of special values it contains.
#' @noRd
.winMean <- function(x, order) {

  x   <- as.double(x)
  n   <- length(x)
  lo  <- 1L:(n - order + 1L)
  hi  <- order:n
  mid <- (lo - 1L) %% order != 0L    # window spans two blocks
  win <- function(v) {
    m    <- matrix(c(v, numeric(-n %% order)), nrow = order)
    head <- tail <- m
    for (i in seq_len(order)[-1L])
      head[i, ] <- head[i - 1L, ] + m[i, ]
    for (i in rev(seq_len(order - 1L)))
      tail[i, ] <- tail[i + 1L, ] + m[i, ]
    tail[lo] + ifelse(mid, head[hi], 0)
  }

  fin <- is.finite(x)
  ma  <- win(ifelse(fin, x, 0)) / order

  if (!all(fin)) {
    nNA  <- win(is.na(x))
    nPos <- win(!is.na(x) & x ==  Inf)
    nNeg <- win(!is.na(x) & x == -Inf)
    ma[nPos > 0 & nNeg == 0] <-  Inf
    ma[nNeg > 0 & nPos == 0] <- -Inf
    ma[nPos > 0 & nNeg >  0] <- NaN
    ma[nNA > 0]              <- NA_real_
  }

  ma
}
