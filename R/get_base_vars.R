# given a glm, retrieves the "base" variables - that is, the raw variables
# before any operations were applied. For example, if we have a model created
# with the formula 'y ~ a + I(a^2) + I(b^2)' it would return a data frame with the
# variables 'a' and 'b'.
get_base_vars <- function(mod, data = NULL) {
  if (is.null(data)) data <- mod$data
  predvars <- attr(terms(mod), "predvars")
  x <- backtick_subset_ops(predvars)
  base_vars_str <- all.vars(x)
  base_vars <- lapply(base_vars_str, str2lang)
  base_vars_call <- as.call(c(quote(data.frame), base_vars))
  lst <- eval(base_vars_call, data) |>
    setNames(base_vars_str)
  return(lst)
}
