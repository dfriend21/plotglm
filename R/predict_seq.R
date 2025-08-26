#' @title Predict a model for evenly sampled values
#' @description for a glm with a single covariate, get predictions for
#'   evenly sampled values of the covariate
#' @param mod object of class `glm`
#' @param lims named list; optional; each element should be a two-element numeric vector giving 
#'   the max and min values for a covariate, and the name of the element should match the name
#'   of a covariate in the model. If not provided, the max and min values in the original data
#'   are used.
#' @param n integer; the approximate number of predicted values.
#' @param type character; one of "link", "response", or "terms". See 
#'   `?predict.glm` for more
#' @export
predict_seq <- function(mod, lims = list(), n = 1000, type = "link", data = NULL) {
  if (!inherits(mod, "glm")) {
    if (inherits(mod, "lm")) {
      if (is.null(data)) {
        stop("when 'mod' was created by 'lm', 'data' must be provided.")
      }
      # stop("This function only works when using the 'glm()' function, not when ",
      #      "using the 'lm()' function - try using 'glm()' to fit your model ",
      #      "instead")
    } else {
      stop("This function only works objects created via the 'glm()' function")
    }
  }
  mod_data <- get_base_vars(mod, data)
  covars <- mod_data[, -1, drop = FALSE]
  n_samp <- round(n ^ (1 / ncol(covars)))
  covars_samp <- lapply(names(covars), function(name_i) {
    if (is.numeric(covars[[name_i]])) {
      if (!is.null(lims[[name_i]])) {
        lim_i <- lims[[name_i]]
      } else {
        lim_i <- range(covars[[name_i]], na.rm = TRUE)
      }
      return(seq(lim_i[1], lim_i[2], length.out = n_samp))
    } else {
      return(unique(covars[[name_i]]))
    }
  }) |>
    setNames(names(covars))
  covars_grid <- expand.grid(covars_samp)
  pred <- predict2(mod, newdata = covars_grid, type = type)
  df <- data.frame(covars_grid, pred, check.names = FALSE)
  names(df)[ncol(df)] <- colnames(mod_data)[1]
  return(df)
}
