
#' Recode a Variable
#' 
#' Combining or rearranging a factor can be tedious if it has many levels.
#' `recodeX()` supports this step by accepting a direct definition of new
#' levels by enumerating old levelnames as argument and adding an
#' `"elseLevel"` option. If new levels are given as integer values they
#' will be translated in the according levels.
#' 
#' 
#' @param x the factor whose levels are to be altered.  If x is
#' `character` it will be factorized (using `factor` defaults) but
#' returned as `character` again.
#' @param \dots the old levels (combined by `c`() if there are several)
#' named with the new level:\cr `newlevel_a = c("old_a", "old_b"),
#' `\cr`newlevel_b = c("old_c", "old_d")`\cr See examples.
#' @param keep vector of levels that should be left untouched.
#' @param elseLevel the value for levels, which are not matched by newlevel
#' list.  If this is set to `NULL`, the elseLevels will be left unchanged.
#' If set to `NA` (default) non matched levels will be set to `NA`.
#' @param ref the reference level, typically a string.
#' @param useEmpty logical. Defines how a new level, which can't be found in
#' x, should be handled.  Should it be left in the level's list or be dropped?
#' The default is `FALSE`, which drops empty levels.
#' @param num logical. If set to `TRUE` the result will be numeric. This
#' is useful if you want to recode strings to specific numeric values.
#' 
#' @return the factor having the new levels applied.\cr if `x` was a
#' `character` vector, the result will also be `character`.
#' 
#' @examples
#' 
#' set.seed(1984)
#' x <- factor(sample(1:15, 20, replace=TRUE))
#' levels(x) <- paste("old", levels(x), sep="_")
#' 
#' y <- recodeX(x,
#'             "new_1"   = c("old_1","old_4","old_5"),
#'             "new_2"   = c("old_6","old_10","old_11"),
#'             "new_3"   = c("old_12","old_13"),
#'             elseLevel = "other")
#' data.frame(x=x, y=y)
#' 
#' # Coding NAs, NA is recoded to new_1
#' x[5:6] <- NA
#' x <- x[1:7] 
#' 
#' data.frame(
#'   x, 
#'   RecodeNA = recodeX(x,
#'                     "new_1"   = c("old_4","old_8", NA),
#'                     elseLevel = "other"),
#'        
#'   # NAs remain unaffected, unless specified to be processed      
#'   NoRecodeNA = recodeX(x,
#'                       "new_1"   = c("old_4","old_8"),
#'                       elseLevel = "other")
#' )         
#' 
#' # keep some levels, collapse others and reset the reference level
#' ff <- factor(c("apple","pear","banana","kiwi",
#'                "mango","peach","grape","plum"))
#' recodeX(ff, 
#'        stone=c("peach", "plum"), 
#'        keep=c("apple","banana"),
#'        elseLevel = "other", ref="stone")
#' 
#' 
#' x <- factor(letters[1:6])
#' 
#' z1 <- recodeX(x, AB=c("a","b"), CD=c("c","d"), elseLevel="none of these")
#' z2 <- recodeX(x, AB=c("a","b"), CD=c("c","d"), elseLevel=NA)
#' z3 <- recodeX(x, AB=c("a","b"), CD=c("c","d"), elseLevel=NULL)
#' z4 <- recodeX(x, AB=c("a","b"), GH=c("g","h"), elseLevel=NA, useEmpty=TRUE)
#' z5 <- recodeX(x, AB=c("a","b"), GH=c("g","h"), elseLevel=NA, useEmpty=FALSE)
#' 
#' data.frame(z1, z2, z3, z4, z5)
#' 
#' lapply(data.frame(z1, z2, z3, z4, z5), levels)
#' 
#' # empty level GH exists in z4...
#' table(z4, useNA="ifany")
#' # and is dropped in z5
#' table(z5, useNA="ifany")
#' 
#' # use integers to define the groups to collapse
#' set.seed(1972)
#' (likert <- factor(sample(1:10, size=15, replace=TRUE),
#'                   levels=1:10, labels=gettextf("(%s)", 1:10)))
#' recodeX(likert, det=1:6, pas=7:8, pro=9:10)
#' 
#' # or directly turned to numeric
#' recodeX(likert, "1"=1:6, "2"=7:8, "5"=9:10, num=TRUE)
#' 
#' @seealso [factor()], [levels()], [relevel()],
#' [reorder()]\cr There's another solution for this problem in the
#' package **car**.
#' 
#' @family data.recode
#' @concept recoding
#' @concept categorization
#' @export
recodeX <- function(x, ..., keep=NULL, elseLevel=NA, ref= NULL, 
                   useEmpty=FALSE, num=FALSE){
  
  # if x is character, turn it to factor and reconvert it when finished
  if(xchar <- is.character(x)){
    x <- factor(x)
  }

  # the original missing values: only these are subject to an explicit NA
  # rule. After the recoding, NA also stands for the unmatched levels when
  # elseLevel = NA, and the two must not be confused.
  wasNA <- is.na(x)
  
  # newlevels <- list(...)
  newlevels <- c(setNamesX(keep, names=keep), list(...))
  
  if( sum(duplicated(unlist(newlevels))) > 0) stop ("newlevels contain non unique values!")
  
  # convert numeric values to according levels if all arguments are passed as numerics
  if(all(is.numeric(unlist(newlevels))))
    newlevels <- lapply(newlevels, function(i) levels(x)[i])
  
  if(is.null(elseLevel)) { # leave elseLevels as they are
    elseLevels <- setdiff(levels(x), unlist(newlevels))
    names(elseLevels) <- elseLevels
    newlevels <- c(newlevels, elseLevels)
    
  } else {
    if(!is.na(elseLevel)){
      newlevels[[length(newlevels)+1]] <- setdiff(levels(x), unlist(newlevels))
      names(newlevels)[[length(newlevels)]] <- elseLevel
    }
  }
  # the new level receiving the original NAs, if any; NA itself is not a
  # level of x and is taken out of the mapping
  naLevel   <- names(newlevels)[vapply(newlevels, anyNA, logical(1L))]
  newlevels <- lapply(newlevels, function(v) v[!is.na(v)])

  levels(x) <- newlevels

  if(length(naLevel)) {
    # levels<- drops a level whose mapping is empty, i.e. one that was
    # meant for the NAs alone; put it back in its place
    if(!naLevel %in% levels(x))
      x <- factor(x, levels=unique(names(newlevels)))
    x[wasNA] <- naLevel
  }

  # drop empty levels only now: a level used for the NAs alone would
  # otherwise be gone before they are assigned to it
  if(!useEmpty) x <- factor(x)

  if(!is.null(ref))
    x <- relevel(x, ref=ref)
  
  # x was character, convert to original then
  if(xchar)
    x <- as.character(x)
  
  if(num)
    x <- as.numeric(as.character(x))
  
  return(x)
  
}


