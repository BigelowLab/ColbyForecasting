factor_class = function(x,
                        levels = c("presence", "background")){
  #' Given a character vector of 
  #' 
  #' @param x charcater vector
  #' @param levels chr, the factor (grouping) levels
  #' @return factor
  
  u = unique(x)
  if (!any(u %in% levels)) stop("input `x` must have values found in `levels`")
  factor(x, levels = levels)
}

factor_month = function(x,
                        levels = month.abb){
  #' Given a character vector of 
  #' 
  #' @param x charcater vector
  #' @param levels chr, the factor (grouping) levels
  #' @return factor
  
  u = unique(x)
  if (!any(u %in% levels)) stop("input `x` must have values found in `levels`")
  factor(x, levels = levels)
}


is_nullna = function(x){
  #' Tests if input is NULL or NA
  #'
  #' @param x object to be tested, if a vector then each is tested
  #' @return logical vector 
  
  # if the input has no length then of course is is NULL or empty (the
  # same for our purposes)
  if (length(x) == 0) return(TRUE)
  
  sapply(x, 
         function(x){
           r = is.null(x)
           if (!r) r = any(is.na(x))
           r
         })
}