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
[`auditNames()`](https://andrisignorell.github.io/bedrock/reference/auditNames.md),
[`funArgs()`](https://andrisignorell.github.io/bedrock/reference/funArgs.md),
[`funCalls()`](https://andrisignorell.github.io/bedrock/reference/funCalls.md),
[`funKeywords()`](https://andrisignorell.github.io/bedrock/reference/funKeywords.md),
[`rdLabels()`](https://andrisignorell.github.io/bedrock/reference/rdLabels.md),
[`rdTitle()`](https://andrisignorell.github.io/bedrock/reference/rdTitle.md)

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
#>  [73] "generatePassword"       "getConcepts"            "getDotsArg"            
#>  [76] "groupApply"             "hexToDec"               "int"                   
#>  [79] "isDichotomous"          "isEuclid"               "isFilePath"            
#>  [82] "isLowCardinality"       "isNA"                   "isNone"                
#>  [85] "isNumeric"              "isOdd"                  "isPrime"               
#>  [88] "isUrl"                  "isWholeLike"            "isZero"                
#>  [91] "keepAttr"               "label"                  "label<-"               
#>  [94] "linScale"               "locf"                   "logit"                 
#>  [97] "logitInv"               "mGsub"                  "mReplace"              
#> [100] "maxDec"                 "mergeArgs"              "midx"                  
#> [103] "moveAvg"                "multMerge"              "nDec"                  
#> [106] "nUnique"                "naIf"                   "naReplace"             
#> [109] "nchr"                   "nf"                     "num"                   
#> [112] "nz"                     "octToDec"               "openDataObject"        
#> [115] "overlapSize"            "overlaps"               "pairApply"             
#> [118] "parseSasDatalines"      "parseTable"             "pdfManual"             
#> [121] "peekFile"               "percentRank"            "permn"                 
#> [124] "prec"                   "primes"                 "printCharMatrix"       
#> [127] "ptInPoly"               "quot"                   "rBetaShape"            
#> [130] "rSum21"                 "randGroupSplit"         "rankX"                 
#> [133] "rdLabels"               "rdTitle"                "readCourseData"        
#> [136] "readDownload"           "recodeX"                "recycle"               
#> [139] "removeAttr"             "renameX"                "resolveContingency"    
#> [142] "resolveFormula"         "resolveFormulaFromCall" "resolveGroups"         
#> [145] "revCode"                "revX"                   "romanToInt"            
#> [148] "roundTo"                "sampleX"                "setAttr"               
#> [151] "setLength"              "setNamesX"              "sortX"                 
#> [154] "splitAt"                "splitPath"              "splitX"                
#> [157] "strSplitToCol"          "strSplitToDummy"        "strX"                  
#> [160] "stringsAsFactors"       "toBaseR"                "toLong"                
#> [163] "toWide"                 "trim"                   "unirootAll"            
#> [166] "untable"                "unwhich"                "urlExists"             
#> [169] "vRot"                   "vShift"                 "winsorize"             
#> [172] "withSeed"              
```
