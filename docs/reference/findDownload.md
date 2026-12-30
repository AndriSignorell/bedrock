# Locate a File in the Downloads Directory

Returns the full path to a file located in the user's Downloads
directory.

## Usage

``` r
findDownload(file)
```

## Arguments

- file:

  character string. Name of the file.

## Value

a character string giving the full path to the file.

## Details

The function resolves the path to the user's Downloads directory using
an internal helper and appends `file`. It does not perform any
downloading; it only locates files that already exist locally.

If the file does not exist, an error is thrown.

## See also

Other file.path:
[`buildPath()`](https://andrisignorell.github.io/bedrock/reference/buildPath.md),
[`isFilePath()`](https://andrisignorell.github.io/bedrock/reference/isFilePath.md),
[`isUrl()`](https://andrisignorell.github.io/bedrock/reference/isUrl.md),
[`splitPath()`](https://andrisignorell.github.io/bedrock/reference/splitPath.md),
[`urlExists()`](https://andrisignorell.github.io/bedrock/reference/urlExists.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# cannot be run automatically: reads the personal Downloads
# directory of the user, where no such file exists
findDownload("data.csv")
} # }
```
