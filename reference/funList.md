# List Functions in a Package

List all the functions in a package.

## Usage

``` r
funList(package, exported = TRUE)
```

## Arguments

- package:

  the name of the package.

- exported:

  logical; whether only exported functions are listed. Defaults to
  `TRUE`.

## Value

a sorted character vector with the function names.

## Details

This is just a wrapper for the namespace inspection functions (as I
always forgot how to do the trick). By default only the exported
functions are returned; with `exported = FALSE` all functions defined in
the package namespace are listed, including internal ones.

## References

Becker, R. A., Chambers, J. M. and Wilks, A. R. (1988) *The New S
Language*. Wadsworth & Brooks/Cole.

## See also

[`ls()`](https://rdrr.io/r/base/ls.html),
[`ls.str()`](https://rdrr.io/r/utils/ls_str.html),
[`lsf.str()`](https://rdrr.io/r/utils/ls_str.html),
[`getNamespaceExports()`](https://rdrr.io/r/base/ns-reflect.html)

Other pkg.funinfo:
[`auditNames()`](https://andrisignorell.github.io/pharos/reference/auditNames.md),
[`funArgs()`](https://andrisignorell.github.io/pharos/reference/funArgs.md),
[`funCalls()`](https://andrisignorell.github.io/pharos/reference/funCalls.md),
[`funKeywords()`](https://andrisignorell.github.io/pharos/reference/funKeywords.md),
[`rdLabels()`](https://andrisignorell.github.io/pharos/reference/rdLabels.md),
[`rdTitle()`](https://andrisignorell.github.io/pharos/reference/rdTitle.md)

## Examples

``` r

funList("bedrock")
#>   [1] "%()%"                   "%(]%"                   "%)(%"                  
#>   [4] "%)[%"                   "%:%"                    "%::%"                  
#>   [7] "%[)%"                   "%[]%"                   "%](%"                  
#>  [10] "%][%"                   "%^%"                    "%overlaps%"            
#>  [13] "GCD"                    "LCM"                    "abind"                 
#>  [16] "allDuplicated"          "allIdentical"           "appendEnum"            
#>  [19] "appendRowNames"         "appendX"                "applySides"            
#>  [22] "asBinary"               "asCDateFmt"             "asciiToChar"           
#>  [25] "auditNames"             "baseToBase"             "bin"                   
#>  [28] "binToDec"               "binaryTree"             "buildPath"             
#>  [31] "callIf"                 "caseWhen"               "charToAscii"           
#>  [34] "checkConfLevel"         "checkCount"             "checkFlag"             
#>  [37] "checkString"            "chr"                    "closest"               
#>  [40] "coalesceX"              "collapseTable"          "columnWrap"            
#>  [43] "combLevels"             "combN"                  "combPairs"             
#>  [46] "combSet"                "compareDataFrames"      "completeColumns"       
#>  [49] "conceptAudit"           "conceptMap"             "countCompCases"        
#>  [52] "crossProd"              "crossProdN"             "dataDescription"       
#>  [55] "decToBin"               "decToHex"               "decToOct"              
#>  [58] "digitSum"               "distance"               "divisors"              
#>  [61] "dotProd"                "dummy"                  "extractArgs"           
#>  [64] "factorize"              "fibonacci"              "findDownload"          
#>  [67] "flags"                  "frac"                   "funArgs"               
#>  [70] "funCalls"               "funKeywords"            "funList"               
#>  [73] "getConcepts"            "getDotsArg"             "groupApply"            
#>  [76] "hexToDec"               "int"                    "isDichotomous"         
#>  [79] "isEuclid"               "isFilePath"             "isLowCardinality"      
#>  [82] "isNA"                   "isNone"                 "isNumeric"             
#>  [85] "isOdd"                  "isPrime"                "isUrl"                 
#>  [88] "isWholeLike"            "isZero"                 "keepAttr"              
#>  [91] "label"                  "label<-"                "linScale"              
#>  [94] "locf"                   "logit"                  "logitInv"              
#>  [97] "mGsub"                  "mReplace"               "maxDec"                
#> [100] "mergeArgs"              "midx"                   "moveAvg"               
#> [103] "multMerge"              "nDec"                   "nUnique"               
#> [106] "naIf"                   "naReplace"              "nchr"                  
#> [109] "nf"                     "num"                    "nz"                    
#> [112] "octToDec"               "openDataObject"         "overlapSize"           
#> [115] "overlaps"               "pairApply"              "parseSasDatalines"     
#> [118] "parseTable"             "pdfManual"              "peekFile"              
#> [121] "percentRank"            "permn"                  "prec"                  
#> [124] "primes"                 "printCharMatrix"        "ptInPoly"              
#> [127] "quot"                   "rBetaShape"             "rSum21"                
#> [130] "randGroupSplit"         "rankX"                  "rdLabels"              
#> [133] "rdTitle"                "readCourseData"         "readDownload"          
#> [136] "recodeX"                "recycle"                "removeAttr"            
#> [139] "renameX"                "resolveContingency"     "resolveFormula"        
#> [142] "resolveFormulaFromCall" "resolveGroups"          "revCode"               
#> [145] "revX"                   "romanToInt"             "roundTo"               
#> [148] "sampleX"                "setAttr"                "setLength"             
#> [151] "setNamesX"              "sortX"                  "splitAt"               
#> [154] "splitPath"              "splitX"                 "strSplitToCol"         
#> [157] "strSplitToDummy"        "strX"                   "stringsAsFactors"      
#> [160] "toBaseR"                "toLong"                 "toWide"                
#> [163] "trim"                   "unirootAll"             "untable"               
#> [166] "unwhich"                "urlExists"              "vRot"                  
#> [169] "vShift"                 "winsorize"              "withSeed"              
```
