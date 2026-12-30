# Check if a File Exists at a URL

Performs an HTTP request to determine whether a resource exists at a
given URL. Uses a `HEAD` request by default and falls back to `GET` if
necessary.

## Usage

``` r
urlExists(url, timeout = 5)
```

## Arguments

- url:

  character string. The full URL to check.

- timeout:

  numeric. Timeout in seconds for the HTTP request. Default is 5.

## Value

logical value indicating whether the resource exists (`TRUE`) or not
(`FALSE`).

The returned value has additional attributes:

- `status`: HTTP status code returned by the server (e.g. 200, 404).

- `error`: error message (if a request error occurred).

## Details

The function first sends an HTTP `HEAD` request to minimize data
transfer. If the server responds with a status indicating that `HEAD`
itself is not supported (403, 405, 501), a `GET` request is attempted as
a fallback. A plain 404 is taken at face value, so that non-existing
files do not trigger a second request.

If the request fails (e.g., due to network issues or invalid URLs), the
function returns `FALSE` and stores the error message as an attribute.

## See also

Other file.path:
[`buildPath()`](https://andrisignorell.github.io/bedrock/reference/buildPath.md),
[`findDownload()`](https://andrisignorell.github.io/bedrock/reference/findDownload.md),
[`isFilePath()`](https://andrisignorell.github.io/bedrock/reference/isFilePath.md),
[`isUrl()`](https://andrisignorell.github.io/bedrock/reference/isURL.md),
[`splitPath()`](https://andrisignorell.github.io/bedrock/reference/splitPath.md)

## Examples

``` r
# \donttest{
# needs an internet connection; an unreachable host is reported
# through the attributes rather than by an error
urlExists("https://www.example.com/data.csv")
#> [1] FALSE
#> attr(,"status")
#> [1] 404

res <- urlExists("https://invalid-url.test/file.csv")
attr(res, "status")
#> [1] NA
attr(res, "error")
#> [1] "Could not resolve hostname [invalid-url.test]:\nCould not resolve host: invalid-url.test"
# }
```
