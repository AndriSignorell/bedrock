# Test Whether an Argument Asks for Nothing

Tests whether an argument value means "draw nothing" or "use none" in
the suite's flexible argument pattern: `FALSE` or a single `NA` of any
type. Use it in functions whose arguments accept `TRUE`, `FALSE`/`NA`, a
selection vector or a list (design rules §6.3), so that every function
reads "nothing" the same way instead of testing for one of the two
values only.

## Usage

``` r
isNone(x)
```

## Arguments

- x:

  the argument value to test.

## Value

`TRUE` if `x` is `FALSE` or a single `NA`, otherwise `FALSE`. Always a
single logical value, never `NA`.

## Details

`NULL` is not "nothing": in the flexible pattern it stands for the
package option or the theme, and is resolved by the caller. Neither is a
vector of length other than one, even if all its elements are `FALSE` or
`NA`; such a vector is a selection and is left to the caller to
validate.

`NA` of any type counts (`NA`, `NA_integer_`, `NA_real_`,
`NA_character_`), and so does `NaN`, consistent with the suite's
missing-value policy.

## See also

[`callIf()`](https://andrisignorell.github.io/bedrock/reference/callIf.md),
which applies the same pattern when calling a drawing function.

Other data.predicate:
[`flags()`](https://andrisignorell.github.io/bedrock/reference/flags.md),
[`isDichotomous()`](https://andrisignorell.github.io/bedrock/reference/isDichotomous.md),
[`isEuclid()`](https://andrisignorell.github.io/bedrock/reference/isEuclid.md),
[`isLowCardinality()`](https://andrisignorell.github.io/bedrock/reference/isLowCardinality.md),
[`isNumeric()`](https://andrisignorell.github.io/bedrock/reference/isNumeric.md),
[`isWholeLike()`](https://andrisignorell.github.io/bedrock/reference/isWholeLike.md),
[`isZero()`](https://andrisignorell.github.io/bedrock/reference/isZero.md),
[`nUnique()`](https://andrisignorell.github.io/bedrock/reference/nunique.md)

## Examples

``` r
isNone(FALSE)
#> [1] TRUE
## [1] TRUE
isNone(NA)
#> [1] TRUE
## [1] TRUE
isNone(NA_integer_)
#> [1] TRUE
## [1] TRUE

isNone(TRUE)
#> [1] FALSE
## [1] FALSE
isNone(NULL)                 # default, not "nothing"
#> [1] FALSE
## [1] FALSE
isNone(1:2)                  # a selection
#> [1] FALSE
## [1] FALSE
isNone(c(FALSE, FALSE))      # length 2: a selection, not "nothing"
#> [1] FALSE
## [1] FALSE

# typical use in a function with a selection argument
drawRivers <- function(rivers = FALSE) {
  if (isNone(rivers)) return(invisible(integer(0)))
  if (isTRUE(rivers)) rivers <- 1:2
  rivers
}
drawRivers()
drawRivers(TRUE)
#> [1] 1 2
## [1] 1 2
```
