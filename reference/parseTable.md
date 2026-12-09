# Convert a Text Table to a Table Object

Parses a whitespace-separated text table into an object of class
`"table"`. Row and column names are detected automatically: a first row
(column) consisting only of non-numeric tokens is used as column (row)
names. Numeric labels must be quoted.

## Usage

``` r
parseTable(x, dnn = NULL)
```

## Arguments

- x:

  a single character string containing the text table.

- dnn:

  optional character vector of length 2, the names of the dimnames (row
  variable, column variable).

## Value

A two-dimensional object of class `"table"`. If all non-missing entries
are representable as R integers and no entry is `NaN`, the storage mode
is integer.

## Examples

``` r
parseTable("
     B1 B2 B3
  A1 10 20 30
  A2 40 50 60
", dnn = c("A", "B"))
#>     B
#> A    B1 B2 B3
#>   A1 10 20 30
#>   A2 40 50 60

parseTable("
  '2020' '2021'
  10 20
  30 40
")
#>   2020 2021
#> A   10   20
#> B   30   40
```
