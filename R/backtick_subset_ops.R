# @param x 
backtick_subset_ops <- function(x) {
  if (is.name(x)) {
    return(x)
  } else {
    if (is.call(x)) {
      if(as.character(x[[1]]) %in% c("$", "[", "[[", "@")) {
        return(as.symbol(deparse(x)))
      } else {
        # return(unlist(lapply(as.list(x), extract_terms)))
        return(as.call(lapply(as.list(x), backtick_subset_ops)))
        # extract_terms()
      }
    }
    return(x)
  }
}
