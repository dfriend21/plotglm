.merge_lists <- function(l1, l2) {
  c(l1, l2[setdiff(names(l2), names(l1))])
}

#' @export
merge_lists <- function(...) {
  Reduce(.merge_lists, list(...))
}

#' @export
do_call2 <- function(what, ...) {
  do.call(what, merge_lists(...))
}
