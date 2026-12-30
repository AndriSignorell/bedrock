#' Generate a cryptographically secure password
#'
#' Generates a uniformly sampled alphanumeric password from OpenSSL's
#' cryptographically secure random bytes, using rejection sampling to avoid
#' modulo bias. The result does not depend on R's random seed. A 32-character
#' password carries about 190 bits of entropy.
#'
#' @param n Number of characters, a whole number between 1 and 1e6.
#'   Defaults to 32.
#'
#' @return A character scalar containing the password.
#' @export
#' @examples
#' if (requireNamespace("openssl", quietly = TRUE)) {
#'   generatePassword()
#'   generatePassword(24)
#' }
generatePassword <- function(n = 32L) {

  if (!requireNamespace("openssl", quietly = TRUE))
    stop("package 'openssl' is required for generatePassword(), please install it",
         call. = FALSE)
  
  if (!is.numeric(n) || length(n) != 1L || is.na(n) ||
      n < 1 || n > 1e6 || n != trunc(n))
    stop("'n' must be a single whole number between 1 and 1e6.",
         call. = FALSE)
  n <- as.integer(n)

  chars <- c(letters, LETTERS, 0:9)
  k <- length(chars)
  limit <- 256L - 256L %% k     # largest multiple of k not above 256

  idx <- integer(0)
  while (length(idx) < n) {
    bytes <- as.integer(openssl::rand_bytes(n - length(idx)))
    idx <- c(idx, bytes[bytes < limit] %% k)
  }

  paste0(chars[idx + 1L], collapse = "")
}
