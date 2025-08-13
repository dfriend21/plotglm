
#' @examples
#' # this works
#' mod <- glm(cyl ~ disp, data = mtcars)
#' predict(mod, data.frame(disp = 300:310))
#'
#' # but this doesn't
#' mod <- glm(mtcars$cyl ~ mtcars$disp)
#' predict(mod, data.frame(disp = 300:310))
#' predict(mod, data.frame(`mtcars$disp` = 300:310, check.names = FALSE))
#'
#' # predict2 can handle this situation - you just have to make sure the name
#' # of the column matches the full name used in the formula
#' predict2(mod, data.frame(`mtcars$disp` = 300:310, check.names = FALSE))
#' @noRd
predict2 <- function(mod, ...) {
  attr(mod$terms, "predvars") <- backtick_subset_ops(attr(mod$terms, "predvars"))
  predict(mod, ...)
}
