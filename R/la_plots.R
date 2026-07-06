# Plotting functions for leafareaR
#
# This file provides exploratory plots for leaf parameters,
# observed vs predicted leaf area, and residual diagnostics.

#' Scatter plot between two selected variables
#'
#' Creates a scatter plot for two selected variables in a leaf area dataset.
#'
#' @param data A data.frame containing the selected variables.
#' @param x Character. Name of the x-axis variable.
#' @param y Character. Name of the y-axis variable. Default is `"LA"`.
#' @param color_var Optional character. Grouping variable used for point color.
#' @param add_smooth Logical. If `TRUE`, adds a linear trend line.
#' @param point_size Numeric. Point size.
#' @param alpha Numeric. Point transparency.
#'
#' @return A `ggplot` object.
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   data(leafarea_sample)
#'   p <- la_plot_scatter(leafarea_sample, x = "L", y = "LA")
#'   print(p)
#' }
la_plot_scatter <- function(data,
                            x,
                            y = "LA",
                            color_var = NULL,
                            add_smooth = TRUE,
                            point_size = 2.2,
                            alpha = 0.75) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' must be installed to use plotting functions.", call. = FALSE)
  }

  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame.", call. = FALSE)
  }

  required_vars <- c(x, y)
  missing_vars <- setdiff(required_vars, names(data))
  if (length(missing_vars) > 0) {
    stop(
      paste0(
        "The following variables are not present in 'data': ",
        paste(missing_vars, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  if (!is.null(color_var) && !color_var %in% names(data)) {
    stop("'color_var' is not present in 'data'.", call. = FALSE)
  }

  plot_data <- data[, unique(stats::na.omit(c(x, y, color_var))), drop = FALSE]
  plot_data <- plot_data[stats::complete.cases(plot_data), , drop = FALSE]

  if (nrow(plot_data) == 0) {
    stop("No complete cases available for plotting.", call. = FALSE)
  }

  p <- ggplot2::ggplot(plot_data, ggplot2::aes(x = .data[[x]], y = .data[[y]]))

  if (!is.null(color_var)) {
    p <- p + ggplot2::geom_point(
      ggplot2::aes(color = .data[[color_var]]),
      size = point_size,
      alpha = alpha
    )
  } else {
    p <- p + ggplot2::geom_point(size = point_size, alpha = alpha)
  }

  if (isTRUE(add_smooth)) {
    p <- p + ggplot2::geom_smooth(method = "lm", se = TRUE)
  }

  p +
    ggplot2::labs(
      x = x,
      y = y,
      title = paste("Scatter plot:", y, "vs", x),
      color = color_var
    ) +
    ggplot2::theme_minimal()
}

#' Scatter plots for multiple selected predictors against leaf area
#'
#' Creates a list of scatter plots using the selected predictors against the
#' response variable.
#'
#' @param data A data.frame containing the selected variables.
#' @param predictors Character vector of predictor names.
#' @param response Character. Name of the response variable.
#' @param add_smooth Logical. If `TRUE`, adds a linear trend line.
#' @param point_size Numeric. Point size.
#' @param alpha Numeric. Point transparency.
#'
#' @return A named list of `ggplot` objects.
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   data(leafarea_sample)
#'   dat <- la_create_derived(leafarea_sample, variables = c("LW"))
#'   plots <- la_plot_scatter_set(dat, predictors = c("L", "W", "LW"))
#'   print(plots[[1]])
#' }
la_plot_scatter_set <- function(data,
                                predictors = c("L", "W", "LW"),
                                response = "LA",
                                add_smooth = TRUE,
                                point_size = 2.2,
                                alpha = 0.75) {
  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame.", call. = FALSE)
  }

  missing_vars <- setdiff(c(predictors, response), names(data))
  if (length(missing_vars) > 0) {
    stop(
      paste0(
        "The following variables are not present in 'data': ",
        paste(missing_vars, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  plots <- lapply(predictors, function(var) {
    la_plot_scatter(
      data = data,
      x = var,
      y = response,
      add_smooth = add_smooth,
      point_size = point_size,
      alpha = alpha
    )
  })

  names(plots) <- predictors
  plots
}

#' Observed versus predicted leaf area plot
#'
#' Creates a plot comparing observed and predicted leaf area values.
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#' @param model_name Character. Label used in the plot title.
#' @param point_size Numeric. Point size.
#' @param alpha Numeric. Point transparency.
#'
#' @return A `ggplot` object.
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   data(leafarea_sample)
#'   fit <- la_fit_linear_models(leafarea_sample)
#'   vals <- la_linear_fitted_values(fit, model_id = "lm_LW")
#'   p <- la_plot_observed_predicted(vals$observed, vals$fitted, model_name = "lm_LW")
#'   print(p)
#' }
la_plot_observed_predicted <- function(observed,
                                       predicted,
                                       model_name = "Selected model",
                                       point_size = 2.2,
                                       alpha = 0.75) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' must be installed to use plotting functions.", call. = FALSE)
  }

  if (length(observed) != length(predicted)) {
    stop("'observed' and 'predicted' must have the same length.", call. = FALSE)
  }

  plot_data <- data.frame(
    observed = observed,
    predicted = predicted
  )
  plot_data <- plot_data[stats::complete.cases(plot_data), , drop = FALSE]

  if (nrow(plot_data) == 0) {
    stop("No complete cases available for plotting.", call. = FALSE)
  }

  lims <- range(c(plot_data$observed, plot_data$predicted), na.rm = TRUE)

  ggplot2::ggplot(plot_data, ggplot2::aes(x = .data$observed, y = .data$predicted)) +
    ggplot2::geom_point(size = point_size, alpha = alpha) +
    ggplot2::geom_abline(intercept = 0, slope = 1, linetype = 2) +
    ggplot2::coord_equal(xlim = lims, ylim = lims) +
    ggplot2::labs(
      x = "Observed LA",
      y = "Predicted LA",
      title = paste("Observed vs Predicted Leaf Area -", model_name)
    ) +
    ggplot2::theme_minimal()
}

#' Residuals versus fitted values plot
#'
#' Creates a residual diagnostic plot from observed and predicted values.
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#' @param model_name Character. Label used in the plot title.
#' @param point_size Numeric. Point size.
#' @param alpha Numeric. Point transparency.
#'
#' @return A `ggplot` object.
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   data(leafarea_sample)
#'   fit <- la_fit_linear_models(leafarea_sample)
#'   vals <- la_linear_fitted_values(fit, model_id = "lm_LW")
#'   p <- la_plot_residuals(vals$observed, vals$fitted, model_name = "lm_LW")
#'   print(p)
#' }
la_plot_residuals <- function(observed,
                              predicted,
                              model_name = "Selected model",
                              point_size = 2.2,
                              alpha = 0.75) {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' must be installed to use plotting functions.", call. = FALSE)
  }

  if (length(observed) != length(predicted)) {
    stop("'observed' and 'predicted' must have the same length.", call. = FALSE)
  }

  plot_data <- data.frame(
    fitted = predicted,
    residual = observed - predicted
  )
  plot_data <- plot_data[stats::complete.cases(plot_data), , drop = FALSE]

  if (nrow(plot_data) == 0) {
    stop("No complete cases available for plotting.", call. = FALSE)
  }

  ggplot2::ggplot(plot_data, ggplot2::aes(x = .data$fitted, y = .data$residual)) +
    ggplot2::geom_point(size = point_size, alpha = alpha) +
    ggplot2::geom_hline(yintercept = 0, linetype = 2) +
    ggplot2::labs(
      x = "Fitted values",
      y = "Residuals",
      title = paste("Residuals vs Fitted -", model_name)
    ) +
    ggplot2::theme_minimal()
}

#' Histogram of residuals
#'
#' Creates a histogram of residuals from observed and predicted values.
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#' @param bins Number of histogram bins.
#' @param model_name Character. Label used in the plot title.
#'
#' @return A `ggplot` object.
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   data(leafarea_sample)
#'   fit <- la_fit_linear_models(leafarea_sample)
#'   vals <- la_linear_fitted_values(fit, model_id = "lm_LW")
#'   p <- la_plot_residual_histogram(vals$observed, vals$fitted, model_name = "lm_LW")
#'   print(p)
#' }
la_plot_residual_histogram <- function(observed,
                                       predicted,
                                       bins = 30,
                                       model_name = "Selected model") {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' must be installed to use plotting functions.", call. = FALSE)
  }

  if (length(observed) != length(predicted)) {
    stop("'observed' and 'predicted' must have the same length.", call. = FALSE)
  }

  plot_data <- data.frame(residual = observed - predicted)
  plot_data <- plot_data[stats::complete.cases(plot_data), , drop = FALSE]

  if (nrow(plot_data) == 0) {
    stop("No complete cases available for plotting.", call. = FALSE)
  }

  ggplot2::ggplot(plot_data, ggplot2::aes(x = .data$residual)) +
    ggplot2::geom_histogram(bins = bins) +
    ggplot2::labs(
      x = "Residuals",
      y = "Frequency",
      title = paste("Residual histogram -", model_name)
    ) +
    ggplot2::theme_minimal()
}

#' QQ plot of residuals
#'
#' Creates a QQ plot of residuals from observed and predicted values.
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#' @param model_name Character. Label used in the plot title.
#'
#' @return A `ggplot` object.
#' @export
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   data(leafarea_sample)
#'   fit <- la_fit_linear_models(leafarea_sample)
#'   vals <- la_linear_fitted_values(fit, model_id = "lm_LW")
#'   p <- la_plot_residual_qq(vals$observed, vals$fitted, model_name = "lm_LW")
#'   print(p)
#' }
la_plot_residual_qq <- function(observed,
                                predicted,
                                model_name = "Selected model") {
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package 'ggplot2' must be installed to use plotting functions.", call. = FALSE)
  }

  if (length(observed) != length(predicted)) {
    stop("'observed' and 'predicted' must have the same length.", call. = FALSE)
  }

  plot_data <- data.frame(residual = observed - predicted)
  plot_data <- plot_data[stats::complete.cases(plot_data), , drop = FALSE]

  if (nrow(plot_data) == 0) {
    stop("No complete cases available for plotting.", call. = FALSE)
  }

  ggplot2::ggplot(plot_data, ggplot2::aes(sample = .data$residual)) +
    ggplot2::stat_qq() +
    ggplot2::stat_qq_line() +
    ggplot2::labs(
      title = paste("Residual QQ plot -", model_name),
      x = "Theoretical quantiles",
      y = "Sample quantiles"
    ) +
    ggplot2::theme_minimal()
}
