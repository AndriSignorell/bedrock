# List Keywords For R Manual Pages

List the keywords for specific R man pages or return a list of valid R
keywords.

## Usage

``` r
funKeywords(topic)
```

## Arguments

- topic:

  optional, object or man page topic.

## Value

if `topic` is missing, the R keywords documentation file is opened for
display via [`file.show()`](https://rdrr.io/r/base/file.show.html),
invisibly returning `NULL`. Otherwise, a character vector of topic names
whose keywords match `topic`.

## Details

If `topic` is provided, return a list of the Keywords associated with
`topic`. Otherwise, display the list of valid R Keywords from the R
doc/Keywords file.

## Note

Substantially based on the `keywords()` function from the gtools package
by Gregory R. Warnes, with minor adaptations by the package author.

## See also

[`help()`](https://rdrr.io/r/utils/help.html)

Other pkg.funinfo:
[`auditNames()`](https://andrisignorell.github.io/bedrock/reference/auditNames.md),
[`funArgs()`](https://andrisignorell.github.io/bedrock/reference/funArgs.md),
[`funCalls()`](https://andrisignorell.github.io/bedrock/reference/funCalls.md),
[`funList()`](https://andrisignorell.github.io/bedrock/reference/funList.md),
[`rdLabels()`](https://andrisignorell.github.io/bedrock/reference/rdLabels.md),
[`rdTitle()`](https://andrisignorell.github.io/bedrock/reference/rdTitle.md)

## Examples

``` r
# \donttest{
## Show all valid R Keywords
funKeywords()

## Show Keywords associated with the 'merge' function
funKeywords(merge)
#> [1] "data"     "manip"    "array"    "methods1" "methods2" "spatial1" "spatial2"
funKeywords("merge")
#> [1] "data"     "manip"    "array"    "methods1" "methods2" "spatial1" "spatial2"
# }
```
