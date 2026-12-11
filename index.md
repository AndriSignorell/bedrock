# 📦 bedrock

**Title:** Base Functions for the DescToolsX Ecosystem  
**License:** GPL (≥ 2)

## 🧩 Overview

`bedrock` is the foundation layer of the **DescToolsX ecosystem**. It
provides low-level, generic utilities and basic routines — data
manipulation, inspection, vector operations, string handling, math and
combinatorics — that serve as building blocks for the higher-level
statistical, graphics, and modelling packages of the suite.

The package is self-contained. It has no dependency on any other package
of the suite and is equally useful on its own.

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

### 🔹 Data Manipulation

Appending, recoding, renaming, sorting, and reshaping of vectors,
factors, matrices, and data frames.

- [`appendX()`](https://andrisignorell.github.io/pharos/reference/appendX.md),
  [`appendRowNames()`](https://andrisignorell.github.io/pharos/reference/appendRowNames.md),
  [`appendEnum()`](https://andrisignorell.github.io/pharos/reference/appendEnum.md)
- [`recodeX()`](https://andrisignorell.github.io/pharos/reference/recodeX.md),
  [`revCode()`](https://andrisignorell.github.io/pharos/reference/revCode.md),
  [`combLevels()`](https://andrisignorell.github.io/pharos/reference/combLevels.md),
  [`dummy()`](https://andrisignorell.github.io/pharos/reference/dummy.md)
- [`sortX()`](https://andrisignorell.github.io/pharos/reference/sortX.md),
  [`revX()`](https://andrisignorell.github.io/pharos/reference/revX.md),
  [`renameX()`](https://andrisignorell.github.io/pharos/reference/renameX.md),
  [`setNamesX()`](https://andrisignorell.github.io/pharos/reference/setNamesX.md)
- [`splitX()`](https://andrisignorell.github.io/pharos/reference/splitX.md),
  [`splitAt()`](https://andrisignorell.github.io/pharos/reference/splitAt.md),
  [`toLong()`](https://andrisignorell.github.io/pharos/reference/long-wide-reshape.md)
  /
  [`toWide()`](https://andrisignorell.github.io/pharos/reference/long-wide-reshape.md)
- [`recycle()`](https://andrisignorell.github.io/pharos/reference/recycle.md),
  [`columnWrap()`](https://andrisignorell.github.io/pharos/reference/columnWrap.md),
  [`compareDataFrames()`](https://andrisignorell.github.io/pharos/reference/compareDataFrames.md)
- [`toBaseR()`](https://andrisignorell.github.io/pharos/reference/toBaseR.md),
  [`stringsAsFactors()`](https://andrisignorell.github.io/pharos/reference/stringsAsFactors.md)
- Type coercion shortcuts:
  [`num()`](https://andrisignorell.github.io/pharos/reference/type-aliases.md),
  [`int()`](https://andrisignorell.github.io/pharos/reference/type-aliases.md),
  [`chr()`](https://andrisignorell.github.io/pharos/reference/type-aliases.md),
  [`nchr()`](https://andrisignorell.github.io/pharos/reference/type-aliases.md),
  [`bin()`](https://andrisignorell.github.io/pharos/reference/type-aliases.md)

### 🔹 Data Inspection & Validation

Predicates and checks for data quality and structure.

- [`isNumeric()`](https://andrisignorell.github.io/pharos/reference/isNumeric.md),
  [`isDichotomous()`](https://andrisignorell.github.io/pharos/reference/isDichotomous.md),
  [`isLowCardinality()`](https://andrisignorell.github.io/pharos/reference/isLowCardinality.md),
  [`isWholeLike()`](https://andrisignorell.github.io/pharos/reference/isWholeLike.md),
  [`isZero()`](https://andrisignorell.github.io/pharos/reference/isZero.md),
  [`isNA()`](https://andrisignorell.github.io/pharos/reference/isNA.md)
- [`allDuplicated()`](https://andrisignorell.github.io/pharos/reference/allDuplicated.md),
  [`allIdentical()`](https://andrisignorell.github.io/pharos/reference/allIdentical.md),
  [`completeColumns()`](https://andrisignorell.github.io/pharos/reference/completeColumns.md),
  [`countCompCases()`](https://andrisignorell.github.io/pharos/reference/countCompCases.md),
  [`flags()`](https://andrisignorell.github.io/pharos/reference/flags.md)
- Between operators: `%[]%`, `%()%`, `%[)%`, `%(]%`
- [`isFilePath()`](https://andrisignorell.github.io/pharos/reference/isFilePath.md),
  [`isUrl()`](https://andrisignorell.github.io/pharos/reference/isURL.md),
  [`isEuclid()`](https://andrisignorell.github.io/pharos/reference/isEuclid.md)

### 🔹 Vector Operations

- [`coalesceX()`](https://andrisignorell.github.io/pharos/reference/coalesceX.md),
  [`closest()`](https://andrisignorell.github.io/pharos/reference/closest.md),
  [`locf()`](https://andrisignorell.github.io/pharos/reference/locf.md)
- [`naIf()`](https://andrisignorell.github.io/pharos/reference/naIf.md),
  [`naReplace()`](https://andrisignorell.github.io/pharos/reference/naReplace.md),
  [`nz()`](https://andrisignorell.github.io/pharos/reference/nz.md)
- [`trim()`](https://andrisignorell.github.io/pharos/reference/trim.md),
  [`winsorize()`](https://andrisignorell.github.io/pharos/reference/winsorize.md),
  [`setLength()`](https://andrisignorell.github.io/pharos/reference/setLength.md)
- [`moveAvg()`](https://andrisignorell.github.io/pharos/reference/moveAvg.md),
  [`midx()`](https://andrisignorell.github.io/pharos/reference/midx.md),
  [`vRot()`](https://andrisignorell.github.io/pharos/reference/vRot.md),
  [`vShift()`](https://andrisignorell.github.io/pharos/reference/vShift.md),
  [`pairApply()`](https://andrisignorell.github.io/pharos/reference/pairApply.md)

### 🔹 String Utilities

- [`mGsub()`](https://andrisignorell.github.io/pharos/reference/mGsub.md),
  [`mReplace()`](https://andrisignorell.github.io/pharos/reference/mReplace.md)
- [`strSplitToCol()`](https://andrisignorell.github.io/pharos/reference/strSplitToCol.md),
  [`strSplitToDummy()`](https://andrisignorell.github.io/pharos/reference/strSplitToDummy.md)
- [`charToAscii()`](https://andrisignorell.github.io/pharos/reference/char-ascii-conversion.md)
  /
  [`asciiToChar()`](https://andrisignorell.github.io/pharos/reference/char-ascii-conversion.md),
  [`asCDateFmt()`](https://andrisignorell.github.io/pharos/reference/asCDateFmt.md)

### 🔹 Mathematical Functions

- [`roundTo()`](https://andrisignorell.github.io/pharos/reference/roundTo.md),
  [`linScale()`](https://andrisignorell.github.io/pharos/reference/linScale.md),
  [`logit()`](https://andrisignorell.github.io/pharos/reference/logit.md)
- [`nDec()`](https://andrisignorell.github.io/pharos/reference/precision.md),
  [`prec()`](https://andrisignorell.github.io/pharos/reference/precision.md),
  [`frac()`](https://andrisignorell.github.io/pharos/reference/precision.md),
  `maxDigits()`
- [`rankX()`](https://andrisignorell.github.io/pharos/reference/rankX.md),
  [`percentRank()`](https://andrisignorell.github.io/pharos/reference/percentRank.md),
  [`nUnique()`](https://andrisignorell.github.io/pharos/reference/nunique.md)
- [`dotProd()`](https://andrisignorell.github.io/pharos/reference/dotProd.md),
  [`crossProd()`](https://andrisignorell.github.io/pharos/reference/crossProd.md),
  [`crossProdN()`](https://andrisignorell.github.io/pharos/reference/crossProdN.md)
- [`unirootAll()`](https://andrisignorell.github.io/pharos/reference/unirootAll.md),
  [`untable()`](https://andrisignorell.github.io/pharos/reference/untable.md)

### 🔹 Number Theory & Combinatorics

- [`primes()`](https://andrisignorell.github.io/pharos/reference/primes.md),
  [`isPrime()`](https://andrisignorell.github.io/pharos/reference/isPrime.md),
  [`factorize()`](https://andrisignorell.github.io/pharos/reference/factorize.md),
  [`divisors()`](https://andrisignorell.github.io/pharos/reference/divisors.md)
- [`GCD()`](https://andrisignorell.github.io/pharos/reference/GCD-LCM.md)
  /
  [`LCM()`](https://andrisignorell.github.io/pharos/reference/GCD-LCM.md),
  [`fibonacci()`](https://andrisignorell.github.io/pharos/reference/fibonacci.md),
  [`digitSum()`](https://andrisignorell.github.io/pharos/reference/digitSum.md),
  [`isOdd()`](https://andrisignorell.github.io/pharos/reference/isOdd.md)
- Base conversions:
  [`decToBin()`](https://andrisignorell.github.io/pharos/reference/numeric-conversions.md),
  [`decToHex()`](https://andrisignorell.github.io/pharos/reference/numeric-conversions.md),
  [`decToOct()`](https://andrisignorell.github.io/pharos/reference/numeric-conversions.md),
  [`baseToBase()`](https://andrisignorell.github.io/pharos/reference/numeric-conversions.md),
  [`romanToInt()`](https://andrisignorell.github.io/pharos/reference/numeric-conversions.md)
- [`combN()`](https://andrisignorell.github.io/pharos/reference/combN.md),
  [`combSet()`](https://andrisignorell.github.io/pharos/reference/combSet.md),
  [`combPairs()`](https://andrisignorell.github.io/pharos/reference/combPairs.md),
  [`permn()`](https://andrisignorell.github.io/pharos/reference/permn.md)
- [`sampleX()`](https://andrisignorell.github.io/pharos/reference/sampleX.md),
  [`randGroupSplit()`](https://andrisignorell.github.io/pharos/reference/randGroupSplit.md),
  [`unwhich()`](https://andrisignorell.github.io/pharos/reference/unwhich.md)

### 🔹 Tables & Merging

- [`collapseTable()`](https://andrisignorell.github.io/pharos/reference/collapseTable.md),
  [`multMerge()`](https://andrisignorell.github.io/pharos/reference/multMerge.md),
  [`printCharMatrix()`](https://andrisignorell.github.io/pharos/reference/printCharMatrix.md)

### 🔹 Labels & Metadata

- [`label()`](https://andrisignorell.github.io/pharos/reference/Label.md)
  — get or set variable labels
- [`setAttr()`](https://andrisignorell.github.io/pharos/reference/setAttr-removeAttr-keepAttr.md),
  [`removeAttr()`](https://andrisignorell.github.io/pharos/reference/setAttr-removeAttr-keepAttr.md),
  [`keepAttr()`](https://andrisignorell.github.io/pharos/reference/setAttr-removeAttr-keepAttr.md)
- [`openDataObject()`](https://andrisignorell.github.io/pharos/reference/openDataObject.md),
  [`dataDescription()`](https://andrisignorell.github.io/pharos/reference/dataDescription.md)
  — Excel data with codes and labels

### 🔹 File Utilities

- [`buildPath()`](https://andrisignorell.github.io/pharos/reference/buildPath.md),
  [`splitPath()`](https://andrisignorell.github.io/pharos/reference/splitPath.md)
- [`findDownload()`](https://andrisignorell.github.io/pharos/reference/findDownload.md),
  [`readDownload()`](https://andrisignorell.github.io/pharos/reference/readDownload.md),
  [`peekFile()`](https://andrisignorell.github.io/pharos/reference/peekFile.md)
- [`urlExists()`](https://andrisignorell.github.io/pharos/reference/urlExists.md),
  [`pdfManual()`](https://andrisignorell.github.io/pharos/reference/pdfManual.md)
- [`parseSasDatalines()`](https://andrisignorell.github.io/pharos/reference/parseSASDatalines.md)
  — parse SAS DATALINES blocks into a data.frame

### 🔹 Programming & Introspection

- [`callIf()`](https://andrisignorell.github.io/pharos/reference/callIf.md),
  [`mergeArgs()`](https://andrisignorell.github.io/pharos/reference/mergeArgs.md),
  [`extractArgs()`](https://andrisignorell.github.io/pharos/reference/extractArgs.md),
  [`getDotsArg()`](https://andrisignorell.github.io/pharos/reference/getDotsArg.md),
  [`quot()`](https://andrisignorell.github.io/pharos/reference/quot.md)
- [`resolveFormula()`](https://andrisignorell.github.io/pharos/reference/resolveFormula.md),
  [`resolveGroups()`](https://andrisignorell.github.io/pharos/reference/resolveGroups.md),
  [`resolveContingency()`](https://andrisignorell.github.io/pharos/reference/resolveContingency.md)
- [`funArgs()`](https://andrisignorell.github.io/pharos/reference/funArgs.md),
  [`funCalls()`](https://andrisignorell.github.io/pharos/reference/funCalls.md),
  [`funList()`](https://andrisignorell.github.io/pharos/reference/funList.md),
  [`funKeywords()`](https://andrisignorell.github.io/pharos/reference/funKeywords.md)
- [`rdTitle()`](https://andrisignorell.github.io/pharos/reference/rdTitle.md),
  [`rdLabels()`](https://andrisignorell.github.io/pharos/reference/rdLabels.md),
  [`strX()`](https://andrisignorell.github.io/pharos/reference/strX.md)

### 🔹 Datasets

Teaching and example datasets: `Cards`, `Pizza`, `Roulette`, `Tarot`,
plus
[`readCourseData()`](https://andrisignorell.github.io/pharos/reference/readCourseData.md)
for loading course material.

## 🚀 Design Principles

- **Consistent** — lowerCamelCase API and uniform argument conventions
  across the whole DescToolsX suite
- **Fast** — performance-critical routines implemented in Rcpp
- **Generic** — S3 generics with methods for vectors, factors, matrices,
  tables, and data frames
- **Robust** — validated inputs, informative errors, extensive testthat
  coverage

## 🧪 Example

``` r

library(bedrock)

# range operators
x <- 1:10
x %[]% c(3, 6)

# first non-missing value
coalesceX(c(NA, NA, 5, 3))

# round to arbitrary multiples
roundTo(c(1.23, 4.56), 0.25)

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
```

## 🙏 Acknowledgements

Parts of the code and documentation were reviewed with the help of large
language models (OpenAI Codex, Anthropic Claude). Every suggestion was
assessed, edited and verified by the maintainer, who remains solely
responsible for the content of this package.

## 📜 License

GPL (≥ 2)
