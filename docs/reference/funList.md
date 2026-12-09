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

Other pkg.funinfo: [`auditNames()`](auditNames.md),
[`funArgs()`](funArgs.md), [`funCalls()`](funCalls.md),
[`funKeywords()`](funKeywords.md), [`rdLabels()`](rdLabels.md),
[`rdTitle()`](rdTitle.md)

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
#>  [82] "isNA"                   "isNumeric"              "isOdd"                 
#>  [85] "isPrime"                "isUrl"                  "isWholeLike"           
#>  [88] "isZero"                 "keepAttr"               "label"                 
#>  [91] "label<-"                "linScale"               "locf"                  
#>  [94] "logit"                  "logitInv"               "mGsub"                 
#>  [97] "mReplace"               "maxDec"                 "mergeArgs"             
#> [100] "midx"                   "moveAvg"                "multMerge"             
#> [103] "nDec"                   "nUnique"                "naIf"                  
#> [106] "naReplace"              "nchr"                   "nf"                    
#> [109] "num"                    "nz"                     "octToDec"              
#> [112] "openDataObject"         "overlapSize"            "overlaps"              
#> [115] "pairApply"              "parseSasDatalines"      "parseTable"            
#> [118] "pdfManual"              "peekFile"               "percentRank"           
#> [121] "permn"                  "prec"                   "primes"                
#> [124] "printCharMatrix"        "ptInPoly"               "quot"                  
#> [127] "rBetaShape"             "rSum21"                 "randGroupSplit"        
#> [130] "rankX"                  "rdLabels"               "rdTitle"               
#> [133] "readCourseData"         "readDownload"           "recodeX"               
#> [136] "recycle"                "removeAttr"             "renameX"               
#> [139] "resolveContingency"     "resolveFormula"         "resolveFormulaFromCall"
#> [142] "resolveGroups"          "revCode"                "revX"                  
#> [145] "romanToInt"             "roundTo"                "sampleX"               
#> [148] "setAttr"                "setLength"              "setNamesX"             
#> [151] "sortX"                  "splitAt"                "splitPath"             
#> [154] "splitX"                 "strSplitToCol"          "strSplitToDummy"       
#> [157] "strX"                   "stringsAsFactors"       "toBaseR"               
#> [160] "toLong"                 "toWide"                 "trim"                  
#> [163] "unirootAll"             "untable"                "unwhich"               
#> [166] "urlExists"              "vRot"                   "vShift"                
#> [169] "winsorize"              "withSeed"              
```
