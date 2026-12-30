# Check Whether a String Is a File Path

Returns `TRUE` if the given string looks like a local file path
(absolute or relative, Unix/Windows style), `FALSE` otherwise.
Convenience wrapper around the internal `.detectInputType()` helper.

## Usage

``` r
isFilePath(x)
```

## Arguments

- x:

  `character(1)` - the string to test.

## Value

`logical(1)` - `TRUE` if `x` is a file path, `FALSE` otherwise.

## See also

[`isUrl()`](https://andrisignorell.github.io/bedrock/reference/isUrl.md)
for the complementary URL check.

Other file.path:
[`buildPath()`](https://andrisignorell.github.io/bedrock/reference/buildPath.md),
[`findDownload()`](https://andrisignorell.github.io/bedrock/reference/findDownload.md),
[`isUrl()`](https://andrisignorell.github.io/bedrock/reference/isUrl.md),
[`splitPath()`](https://andrisignorell.github.io/bedrock/reference/splitPath.md),
[`urlExists()`](https://andrisignorell.github.io/bedrock/reference/urlExists.md)

## Examples

``` r
isFilePath("/home/user/data/file.csv")   # TRUE
#> [1] TRUE
isFilePath("~/documents/report.pdf")     # TRUE
#> [1] TRUE
isFilePath("./relative/path/file.R")     # TRUE
#> [1] TRUE
isFilePath("../other/folder/data.rds")   # TRUE
#> [1] TRUE
isFilePath("C:/Users/Hans/file.xlsx")    # TRUE
#> [1] TRUE
isFilePath("https://example.com/f.csv")  # FALSE
#> [1] FALSE
```
