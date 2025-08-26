
# #' @title Plot the predicted values of a single-covariate GLM
# #' @inheritParams predict_seq
# #' @param ... arguments to pass to `plot()` or `lines()` (depending on the 
# #'   the value of `add`)
# #' @param add logical; if `TRUE`, plot is added to the existing plot. If 
# #'   `FALSE` a new plot is created
# #' @seealso [plot_glm_2d()]
# #' @export
# plot_glm_2d_line <- function(mod, type = "response", add = FALSE,
#                              lims = NULL, n = 1000L, ...) {
#   # lims <- NULL
#   # vars <- all.vars(mod$formula)
#   mod_data <- get_base_vars(mod)
#   vars <- names(mod_data)
#   # if (!is.null(xlim)) {
#   #   lims <- setNames(list(xlim), vars[2])
#   # }
#   if (!is.null(lims) && !is.list(lims)) {
#     lims <- setNames(list(lims), vars[2L])
#   }

#   pred <- predict_seq(mod, lims = lims, n = n, type = type)
#   plot_args <- merge_lists(list(...),
#                            list(x = pred[, vars[2L]], y = pred[, vars[1L]],
#                                 col = "red", lwd = 1L))
#   if (add) {
#     do.call(lines, plot_args)
#   } else {
#     do.call(
#       plot,
#       merge_lists(plot_args, list(type = "l", xlab = vars[2L], ylab = vars[1L]))
#     )
#   }
# }

# #' @title Visualize a one-covariate GLM
# #' @description Given a one-covariate GLM, plots the data points
# #'   and the fitted line.
# #' @param pt_args named list; parameters to be used for the points
# #' @param ln_args named list; parameters to be used for the line
# #' @inheritParams plot_glm_2d_line
# #' @seealso See [plot_glm_2d_gg()] for creating the same plot using `ggplot2`
# #' @examples
# #' library(plotglm)
# #' mod <- glm(vs ~ mpg, data = mtcars, family = binomial)
# #' plot_glm_2d(mod)
# #' plot_glm_2d(mod, ln_args = list(col = "blue"),
# #'             pt_args = list(col = "red"))
# #' 
# #' mod2 <- glm(mpg ~ disp, data = mtcars, family = gaussian(link = "log"))
# #' plot_glm_2d(mod2, type = "link")
# #' plot_glm_2d(mod2, type = "response")
# #' @export
# plot_glm_2d <- function(mod, pt_args = list(), ln_args = list(),
#                         lims = NULL, type = "response") {
#   # vars <- all.vars(mod$formula)
  
#   # mod_data <- as.data.frame(mod$data)[, vars[2:1]]
#   mod_data <- get_base_vars(mod)
#   vars <- names(mod_data)
#   stopifnot(length(vars) == 2)
#   ylab <- vars[1]
#   if (type == "link") {
#     mod_data[, 1] <- mod$family$linkfun(mod_data[, 1])
#     ylab <- paste0(mod$family$link, "(", vars[1], ")")
#   }
#   do_call2(
#     plot,
#     pt_args,
#     list(x = mod_data[, 2], y = mod_data[, 1],
#          xlab = vars[2], ylab = ylab, 
#          main = paste0(capture.output(mod$formula), " | ", mod$family$family))
#   )   
#   do_call2(
#     plot_glm_2d_line,
#     ln_args,
#     list(mod = mod, type = type, lims = lims, add = TRUE)
#   )
# }

#' @title Visualize a one-covariate GLM
#' @description Given a one-covariate GLM, plots the data points
#'   and the fitted line.
#' @inheritParams predict_seq
#' @param pt_args list of aesthetic mappings to use for the points
#' @param ln_args list of aesthetic mappings to use for the line

#' @examples
#' library(plotglm)
#' library(plotglm)
#' mod <- glm(vs ~ mpg, data = mtcars, family = binomial)
#' plot_glm_2d(mod)
#' plot_glm_2d(mod, ln_args = list(color = "blue"),
#'                pt_args = list(color = "red"))
#' 
#' mod2 <- glm(mpg ~ disp, data = mtcars, family = gaussian(link = "log"))
#' plot_glm_2d(mod2, type = "link")
#' plot_glm_2d(mod2, type = "response")
#' @export
plot_glm_2d <- function(mod, lims = NULL, n = 1000, pt_args = list(),
                           ln_args = list(), type = "response", data = NULL) {
  mod_data <- get_base_vars(mod, data)
  vars <- names(mod_data)
  # stopifnot(length(vars) == 2)
  ylab <- vars[1]
  if (type == "link") {
    mod_data[, 1] <- mod$family$linkfun(mod_data[, 1])
    ylab <- paste0(mod$family$link, "(", vars[1], ")")
  }
  if (!is.null(lims) && !is.list(lims)) {
    lims <- setNames(list(lims), vars[2L])
  }
  pred <- predict_seq(mod, lims = lims, n = n, type = type, data = data)
  ln_args <- merge_lists(ln_args, list(color = "red"))

  if (length(vars) > 2) {
    y_var <- vars[1]
    pred_vars <- vars[-1]
    is_num <- sapply(mod_data[, pred_vars], is.numeric)
    if (sum(is_num) > 1) {
      stop("plot_glm() doesn't work with more than one numeric explanatory variable.")
    } else {
      x_var <- pred_vars[is_num]
      color_var <- pred_vars[!is_num]
      ln_args$color <- NULL
      aes <- ggplot2::aes(x = !!as.name(x_var),
                          y = !!as.name(y_var),
                          color = !!as.name(color_var))
    }
  } else {
    x_var <- vars[2]
    y_var <- vars[1]
    aes <- ggplot2::aes(x = !!as.name(x_var), y = !!as.name(y_var))
  }

  fm <- mod$terms
  attributes(fm) <- NULL
  ggplot2::ggplot(mod_data, mapping = aes) +
    rlang::inject(ggplot2::geom_point(!!!pt_args)) +
    rlang::inject(ggplot2::geom_line(data = pred, mapping = aes, !!!ln_args)) +
    ggplot2::labs(title = paste0(capture.output(fm), " | ", mod$family$family),
                  y= ylab)

  # ggplot2::ggplot(mod_data) +
  #   rlang::inject(ggplot2::geom_point(ggplot2::aes(x = !!as.name(vars[2]),
  #                                                  y = !!as.name(vars[1])),
  #                       !!!pt_args)) +
  #   rlang::inject(ggplot2::geom_line(data = pred, 
  #                             mapping = ggplot2::aes(x = !!as.name(vars[2]),
  #                                                    y = !!as.name(vars[1])),
  #                             !!!ln_args)) +
  #   ggplot2::labs(title = paste0(capture.output(mod$formula), " | ", mod$family$family),
  #                 y= ylab)
}

# ranks a vector using "friendly" ties. For example, given the 
# following vector: c(4,7,7,7,9) the ranks would be:
# c(1,2,2,2,3)
rank_friendly <- function(x, decreasing = FALSE) {
  unq <- sort(unique(x), decreasing = decreasing)
  return(match(x, unq))
}

#' @title Visualize a two-covariate GLM
#' @description Visualize a two-covariate GLM. Uses the `plotly` package 
#'   to create the plot.
#' @param pt_col character; color of the points
#' @param pt_size numeric; size of the points
#' @param surface_col character vector; color(s) to use for the surface. If
#'   more than one color is provided, they will be used to create a gradient.
#'   Colors can be specified as named R colors or hex colors.
#' @param surface_opcity numeric between 0 and 1. Opacity of the prediction
#'   surface
#' @inheritParams predict_seq
#' @examples
#' library(plotglm)
#' mod <- glm(vs ~ mpg + disp, data = mtcars, family = binomial)
#' plot_glm(mod)
#' @export
plot_glm_3d <- function(mod, type = "response", data = NULL, lims = list(), n = 1000,
                        pt_col = "#fcb10f", pt_size = 5, 
                        surface_col = viridisLite::viridis(100),
                        surface_opacity = .5) {
  mod_data <- get_base_vars(mod, data = data)
  # vars <- all.vars(mod$formula)
  pred <- predict_seq(mod, lims = lims, type = type, n = n, data = data)
  inds <- vapply(pred[, 1:2], rank_friendly, integer(nrow(pred)), decreasing = FALSE)
  # x <- pred[which(!duplicated(inds[, 1])), 1]
  # y <- pred[which(!duplicated(inds[, 2])), 2]
  # head(cbind(inds, pred))
  dim <- apply(inds, 2, \(x) length(unique(x)))
  mat <- array(dim = dim)
  mat[inds] <- pred[, 3]

  # mod_data <- model.frame(mod)
  # mod_data <- mod$data[, vars]
  # zlab <- vars[1]
  zlab <- names(mod_data)[1]
  if (type == "link") {
    mod_data[, 1] <- mod$family$linkfun(mod_data[, 1])
    zlab <- paste0(mod$family$link, "(", names(mod_data)[1], ")")
  }

  if (length(surface_col) == 1) surface_col <- rep(surface_col, 2)
  
  surface_col_list <- list(
    seq(0, 1, length.out = length(surface_col)), 
    surface_col
  )
  
  fm <- mod$terms
  attributes(fm) <- NULL
  plotly::plot_ly() |>
    plotly::add_surface(z = t(mat), x = sort(unique(pred[, 1])), y = sort(unique(pred[, 2])),
    # plotly::add_surface(z = t(mat), x = x, y = y,
                colorscale = surface_col_list,
                showscale = FALSE,
                opacity = surface_opacity, showlegend = FALSE) |>
    plotly::add_markers(x = mod_data[, 2], y = mod_data[, 3], z = mod_data[, 1],
                marker = list(color = pt_col, size = pt_size)) |>
    plotly::layout(
      # title = paste0(capture.output(mod$formula), " | ", mod$family$family),
      title = paste0(capture.output(fm), " | ", mod$family$family),
      scene = list(
        xaxis = list(title = names(mod_data)[2]),
        yaxis = list(title = names(mod_data)[3]),
        zaxis = list(title = zlab)
      )
    )
}

#' @title Plot a 1- or 2- covariate GLM
#' @description Plots a 1- or 2- covariate GLM. This is a wrapper function that
#' runs [plot_glm_2d()] for a 1-covariate GLM and [plot_glm_3d()] for a 
#' 2-covariate GLM.
#' @param mod a `glm` object created by the `glm()` function
#' @param ... arguments passed to [plot_mod_2d_gg()] (for a 1-covariate GLM) or
#'  [plot_mod_3d()] (for a 2-covariate GLM)
#' @examples
#' library(plotglm)
#' mod <- glm(vs ~ mpg, data = mtcars, family = binomial)
#' plot_glm(mod)
#' 
#' mod2 <- glm(vs ~ mpg + disp, data = mtcars, family = binomial)
#' plot_glm(mod2)
#' @export
plot_glm <- function(mod, ...) {
  # n_vars <- length(all.vars(mod$formula))
  # n_vars <- ncol(get_mod_data(mod))
  n_vars <- ncol(get_base_vars(mod))
  if (n_vars == 2) {
    plot_glm_2d(mod, ...)
  } else if (n_vars == 3) {
    plot_glm_3d(mod, ...)
  } else {
    stop("'plot_glm()' only works with models that have one or two covariates")
  }
}
