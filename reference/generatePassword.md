# Generate a cryptographically secure password

Generates a uniformly sampled alphanumeric password from OpenSSL's
cryptographically secure random bytes, using rejection sampling to avoid
modulo bias. The result does not depend on R's random seed. A
32-character password carries about 190 bits of entropy.

## Usage

``` r
generatePassword(n = 32L)
```

## Arguments

- n:

  Number of characters, a whole number between 1 and 1e6. Defaults to
  32.

## Value

A character scalar containing the password.

## Examples

``` r
if (requireNamespace("openssl", quietly = TRUE)) {
  generatePassword()
  generatePassword(24)
}
#> [1] "BoEwU6SZ6Y2oNpGA8H8iXWI6"
```
