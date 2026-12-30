# 📦 bedrock <img src="man/figures/logo.png" align="right" height="139" alt="bedrock logo" />

<!-- badges: start -->
[![CRAN status](https://www.r-pkg.org/badges/version/bedrock)](https://CRAN.R-project.org/package=bedrock)
[![R-CMD-check](https://github.com/AndriSignorell/bedrock/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/AndriSignorell/bedrock/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/AndriSignorell/bedrock/graph/badge.svg)](https://app.codecov.io/gh/AndriSignorell/bedrock)
[![Downloads](https://cranlogs.r-pkg.org/badges/bedrock)](https://CRAN.R-project.org/package=bedrock)
[![License: GPL v2](https://img.shields.io/badge/License-GPL%20v2-blue.svg)](https://www.gnu.org/licenses/old-licenses/gpl-2.0.html)
<!-- badges: end -->

**Base Functions for the DescToolsX Ecosystem**

## 🧩 Overview

`bedrock` is the foundation layer of the **DescToolsX ecosystem**. It
provides low-level, generic utilities and basic routines — data
manipulation, inspection, vector operations, string handling, math and
combinatorics — that serve as building blocks for the higher-level
statistical, graphics, and modelling packages of the suite.

It does not depend on any other package of the suite and is equally
useful on its own.

It follows the DescToolsX design rules: a consistent lowerCamelCase API,
generic functions with S3 methods, predictable argument names and
ordering, and performance-critical routines implemented in Rcpp.

📖 **Documentation:** <https://andrisignorell.github.io/bedrock/>

## ⚙️ Installation

Install the released version from CRAN:

``` r
install.packages("bedrock")
```

Or the development version from GitHub:

``` r
remotes::install_github("AndriSignorell/bedrock")
```

## 📚 Core Features

A selection; the [reference](https://andrisignorell.github.io/bedrock/reference/)
lists all functions.

### 🔹 Data Manipulation

Appending, recoding, renaming, sorting, and reshaping of vectors,
factors, matrices, and data frames.

-   `appendX()`, `appendRowNames()`, `appendEnum()`
-   `caseWhen()`, `recodeX()`, `revCode()`, `combLevels()`, `dummy()`
-   `sortX()`, `revX()`, `renameX()`, `setNamesX()`
-   `splitX()`, `splitAt()`, `toLong()` / `toWide()`
-   `groupApply()` — apply a function by groups, returning a plain data
    frame
-   `multMerge()`, `compareDataFrames()`
-   `toBaseR()`, `stringsAsFactors()`
-   Type coercion shortcuts: `num()`, `int()`, `chr()`, `nchr()`, `bin()`

### 🔹 Data Inspection & Validation

Predicates and checks for data quality and structure.

-   `isNumeric()`, `isDichotomous()`, `isLowCardinality()`,
    `isWholeLike()`, `isZero()`, `isNA()`
-   `allDuplicated()`, `allIdentical()`, `nUnique()`, `flags()`
-   `completeColumns()`, `countCompCases()`
-   `isFilePath()`, `isUrl()`, `isEuclid()`
-   Argument checks: `checkFlag()`, `checkCount()`, `checkString()`,
    `checkConfLevel()`

### 🔹 Ranges & Intervals

-   Between operators: `%[]%`, `%()%`, `%[)%`, `%(]%`
-   Outside operators: `%][%`, `%)(%`, `%](%`, `%)[%`
-   `overlaps()`, `overlapSize()`, `distance()`

### 🔹 Vector Operations

-   `coalesceX()`, `closest()`, `locf()`
-   `naIf()`, `naReplace()`, `nz()`
-   `trim()`, `winsorize()`, `setLength()`, `recycle()`
-   `moveAvg()`, `quot()`, `midx()`, `vRot()`, `vShift()`
-   `pairApply()`, `unwhich()`

### 🔹 String Utilities

-   `mGsub()`, `mReplace()`
-   `strSplitToCol()`, `strSplitToDummy()`
-   `charToAscii()` / `asciiToChar()`, `asCDateFmt()`
-   `columnWrap()`, `generatePassword()`

### 🔹 Mathematical Functions

-   `roundTo()`, `linScale()`, `logit()` / `logitInv()`
-   `nDec()`, `maxDec()`, `prec()`, `frac()`
-   `rankX()`, `percentRank()`
-   `dotProd()`, `crossProd()`, `crossProdN()`
-   `unirootAll()`, `ptInPoly()`

### 🔹 Number Theory & Combinatorics

-   `primes()`, `isPrime()`, `factorize()`, `divisors()`
-   `GCD()` / `LCM()`, `fibonacci()`, `digitSum()`, `isOdd()`
-   Base conversions: `decToBin()`, `decToHex()`, `decToOct()`,
    `baseToBase()`, `romanToInt()`
-   `combN()`, `combSet()`, `combPairs()`, `permn()`
-   `sampleX()`, `randGroupSplit()`, `withSeed()`

### 🔹 Tables

-   `parseTable()`, `collapseTable()`, `untable()`, `printCharMatrix()`

### 🔹 Labels & Metadata

-   `label()` — get or set variable labels
-   `setAttr()`, `removeAttr()`, `keepAttr()`
-   `openDataObject()`, `dataDescription()` — Excel data with codes
    and labels

### 🔹 File Utilities

-   `buildPath()`, `splitPath()`
-   `findDownload()`, `readDownload()`, `peekFile()`
-   `urlExists()`, `pdfManual()`
-   `parseSasDatalines()` — parse SAS DATALINES blocks into a
    data frame

### 🔹 Programming & Introspection

-   `callIf()`, `mergeArgs()`, `extractArgs()`, `getDotsArg()`
-   `resolveFormula()`, `resolveGroups()`, `resolveContingency()`
-   `funArgs()`, `funCalls()`, `funList()`, `funKeywords()`
-   `rdTitle()`, `rdLabels()`, `strX()`

### 🔹 Datasets

Teaching and example datasets: `Cards`, `Pizza`, `Roulette`, `Tarot`,
plus `readCourseData()` for loading course material.

## 🚀 Design Principles

-   **Consistent** — lowerCamelCase API and uniform argument
    conventions across the whole DescToolsX suite
-   **Fast** — performance-critical routines implemented in Rcpp
-   **Generic** — S3 generics with methods for vectors, factors,
    matrices, tables, and data frames
-   **Robust** — validated inputs, informative errors, extensive
    testthat coverage

## 🧪 Example

``` r
library(bedrock)

# range operators
x <- 1:10
x %[]% c(3, 6)

# first non-missing value
coalesceX(c(NA, NA, 5, 3))
#> [1] 5

# round to arbitrary multiples
roundTo(c(1.23, 4.56), 0.25)
#> [1] 1.25 4.50

# all 2-element subsets
combSet(letters[1:4], 2)

# parse a SAS data step
sas <- "
  data mydata;
    input name $ age score;
  datalines;
  Alice 30 95.5
  Bob   25 88.0
  ;
"
parseSasDatalines(sas)
#>    name age score
#> 1 Alice  30  95.5
#> 2   Bob  25  88.0
```

## 🙏 Acknowledgements

Parts of the code and documentation were reviewed with the help of large
language models (OpenAI Codex, Anthropic Claude). Every suggestion was
assessed, edited and verified by the maintainer, who remains solely
responsible for the content of this package.

## 📜 License

GPL (≥ 2)
