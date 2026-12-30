# Changelog

## bedrock 0.1.34

### New functions

- [`generatePassword()`](https://andrisignorell.github.io/bedrock/reference/generatePassword.md)
  creates a cryptographically secure alphanumeric password (needs the
  package ‘openssl’).

### Changes in behaviour

- [`combSet()`](https://andrisignorell.github.io/bedrock/reference/combSet.md)
  treats a single number as one element, not as `1:x`, so that
  `combSet(5, 2)` is now an error.
- [`GCD()`](https://andrisignorell.github.io/bedrock/reference/GCD-LCM.md)
  and
  [`LCM()`](https://andrisignorell.github.io/bedrock/reference/GCD-LCM.md)
  reduce the whole vector in 64-bit integers. Arguments and least common
  multiples beyond `2^53` are an error; before, intermediates were
  rounded and the result depended on the order of the arguments.
- [`groupApply()`](https://andrisignorell.github.io/bedrock/reference/groupApply.md)
  matches named results by name: the same names in another order are
  rearranged, other names are an error.
- [`ptInPoly()`](https://andrisignorell.github.io/bedrock/reference/ptInPoly.md)
  returns `NA` for points with a missing coordinate, which were reported
  as inside. Non-finite polygon vertices are an error.
- [`toWide()`](https://andrisignorell.github.io/bedrock/reference/long-wide-reshape.md):
  names of `x` no longer act as keys, and duplicate values of `by`
  within a group are an error.
- [`untable()`](https://andrisignorell.github.io/bedrock/reference/untable.md)
  rejects fractional, negative or infinite frequencies instead of
  truncating them.

### Bug fixes

- [`appendX()`](https://andrisignorell.github.io/bedrock/reference/appendX.md)
  and
  [`multMerge()`](https://andrisignorell.github.io/bedrock/reference/multMerge.md)
  keep non-syntactic column names. Appending a row to a data frame with
  such names failed.
- [`collapseTable()`](https://andrisignorell.github.io/bedrock/reference/collapseTable.md)
  aggregates on integer dimension codes and no longer loses cells whose
  label is `NA` (`useNA = "ifany"`), also in untouched dimensions.
  Totals and the margins of untouched dimensions are kept.
- `combN(ordered = TRUE)` computes the falling factorial directly and is
  exact up to `2^53` (`combN(1e9, 1, ordered = TRUE)` gave 1000000765).
- `combSet(replace = TRUE)` handles missing values in `x` and returns
  the right shape for a single element.
- [`flags()`](https://andrisignorell.github.io/bedrock/reference/flags.md)
  and
  [`sortX()`](https://andrisignorell.github.io/bedrock/reference/sortX.md)
  work on tibbles:
  [`flags()`](https://andrisignorell.github.io/bedrock/reference/flags.md)
  returned every column,
  [`sortX()`](https://andrisignorell.github.io/bedrock/reference/sortX.md)
  failed.
- [`groupApply()`](https://andrisignorell.github.io/bedrock/reference/groupApply.md)
  and
  [`resolveFormula()`](https://andrisignorell.github.io/bedrock/reference/resolveFormula.md)
  form the cells of several grouping variables from the level codes
  instead of the labels. Combinations whose labels concatenate to the
  same text, such as (`"a.b"`, `"c"`) and (`"a"`, `"b.c"`), were merged
  into one cell:
  [`groupApply()`](https://andrisignorell.github.io/bedrock/reference/groupApply.md)
  then returned wrong sums through recycling, and
  [`resolveFormula()`](https://andrisignorell.github.io/bedrock/reference/resolveFormula.md)
  could pick the wrong design. Colliding cell labels in
  [`resolveFormula()`](https://andrisignorell.github.io/bedrock/reference/resolveFormula.md)
  are made unique. With `drop = TRUE` the cost no longer grows with the
  product of the numbers of levels.
- [`groupApply()`](https://andrisignorell.github.io/bedrock/reference/groupApply.md)
  keeps the class of the results (factors, dates, date-times); factors
  were reduced to their codes. `POSIXlt` results become `POSIXct`.
- [`locf()`](https://andrisignorell.github.io/bedrock/reference/locf.md)
  keeps the class of dates and date-times, also in the columns of a data
  frame; they were returned as numbers.
- [`mGsub()`](https://andrisignorell.github.io/bedrock/reference/mGsub.md)
  no longer returns garbled text if a pattern contains digits.
- [`moveAvg()`](https://andrisignorell.github.io/bedrock/reference/moveAvg.md)
  recovers after a missing value: only windows containing it are `NA`.
  `Inf` and `-Inf` follow [`mean()`](https://rdrr.io/r/base/mean.html),
  integer input no longer overflows, and small values next to very large
  ones keep their precision.
- [`permn()`](https://andrisignorell.github.io/bedrock/reference/permn.md)
  distinguishes numbers that differ beyond the 15th digit and returns
  them unchanged.
- [`ptInPoly()`](https://andrisignorell.github.io/bedrock/reference/ptInPoly.md)
  accepts explicitly closed polygons and repeated vertices, with which
  every point was reported as inside. The boundary tolerance is relative
  to the length of the edge, so that very small polygons are classified
  correctly.
- [`quot()`](https://andrisignorell.github.io/bedrock/reference/quot.md)
  returns a valid series for `ts` input.
- [`recodeX()`](https://andrisignorell.github.io/bedrock/reference/recodeX.md)
  assigns an explicit NA rule only to the originally missing values, not
  to those set to `NA` by `elseLevel = NA`, and keeps a level that
  receives the NAs alone.
- [`setLength()`](https://andrisignorell.github.io/bedrock/reference/setLength.md)
  keeps the class of factors when extending them.
- `sortX(method = "mixed")` compares numbers numerically even if other
  elements have text in the same position (`"9"`, `"10"`, `"a"`), no
  longer drops all rows if the key consists of empty strings only, and
  removes a single `NA` with `na.last = NA`.
- [`toLong()`](https://andrisignorell.github.io/bedrock/reference/long-wide-reshape.md)
  no longer fails if composed row names coincide.
- [`toWide()`](https://andrisignorell.github.io/bedrock/reference/long-wide-reshape.md)
  is rebuilt without [`merge()`](https://rdrr.io/r/base/merge.html).
  With a single group it returned key and values swapped (with `by`) or
  failed (without).
- [`untable()`](https://andrisignorell.github.io/bedrock/reference/untable.md)
  keeps the labels of every dimension with `type = "as.numeric"`; a 2x2
  table failed.

## bedrock 0.1.24

CRAN release: 2026-11-25

### New functions

- [`caseWhen()`](https://andrisignorell.github.io/bedrock/reference/caseWhen.md)
  recodes vectors using ordered `condition ~ value` rules. The first
  match wins. A missing condition yields `NA` for elements still
  awaiting a match. Use `na = "skip"` to continue to the next rule.
- [`groupApply()`](https://andrisignorell.github.io/bedrock/reference/groupApply.md)
  applies a function to a vector by groups and returns a plain data
  frame with one row per group: the grouping variables first, then one
  column per element of the result. A single value gives one column, a
  named vector one column per element (e.g. `est`, `lci`, `uci`), a
  one-row data frame its columns. Unlike
  [`tapply()`](https://rdrr.io/r/base/tapply.html) there is no list
  matrix, and unlike
  [`aggregate()`](https://rdrr.io/r/stats/aggregate.html) no matrix
  column. Methods for vectors (`by =`) and for formulas (`y ~ g1 + g2`).
- [`parseTable()`](https://andrisignorell.github.io/bedrock/reference/parseTable.md)
  converts a whitespace-separated text table into a `table` object,
  detecting row and column names automatically.

### Updates

- [`resolveContingency()`](https://andrisignorell.github.io/bedrock/reference/resolveContingency.md)
  with `square = TRUE` now accepts paired ratings when at least two
  categories occur across the two raters, even if one rater always
  assigns the same category.

## bedrock 0.1.20

CRAN release: 2026-10-16

- [`toBaseR()`](https://andrisignorell.github.io/bedrock/reference/toBaseR.md)
  gains a method for `data.table`: key, secondary indices and the
  internal self-reference are dropped, and a deep copy is returned.
  `haven_labelled` columns are converted to factors, as for tibbles.
- [`toBaseR()`](https://andrisignorell.github.io/bedrock/reference/toBaseR.md)
  on tibbles no longer breaks up list and matrix columns.

## bedrock 0.1.17

- `courseData()` has been renamed to
  [`readCourseData()`](https://andrisignorell.github.io/bedrock/reference/readCourseData.md),
  which describes the function better.

## bedrock 0.1.15

- [`resolveFormula()`](https://andrisignorell.github.io/bedrock/reference/resolveFormula.md):
  `subset` now follows base R semantics (evaluated in `data`, as in
  [`lm()`](https://rdrr.io/r/stats/lm.html)); new
  [`resolveFormulaFromCall()`](https://andrisignorell.github.io/bedrock/reference/resolveFormula.md)
  for formula methods. `y ~ a:b` is accepted as the cells of several
  grouping variables.
- New
  [`conceptMap()`](https://andrisignorell.github.io/bedrock/reference/concepts.md)
  and
  [`conceptAudit()`](https://andrisignorell.github.io/bedrock/reference/concepts.md);
  [`getConcepts()`](https://andrisignorell.github.io/bedrock/reference/concepts.md)
  is now exported.
- Fixed a test failing on macOS arm64 (CRAN M1mac).

## bedrock 0.1.9

CRAN release: 2026-09-29

### Initial CRAN release

- First public release of bedrock, the base layer of the DescToolsX
  package suite: data manipulation and reshaping, predicates for data
  inspection, vector and string operations, labels and metadata, and
  routines from number theory and combinatorics.
- Performance critical routines are implemented in C++ via Rcpp.
- Documented in the vignette “Combinatorics”.

### Acknowledgements

Parts of the code and documentation were reviewed with the help of large
language models (OpenAI Codex, Anthropic Claude). Every suggestion was
assessed, edited and verified by the maintainer, who remains solely
responsible for the content of this package.
