# Matrix plot functions for leafareaR
#
# This file provides matrix plot utilities for selected leaf parameters.

#' Create a matrix plot for selected variables
#'
#' Generates a scatterplot matrix for selected numeric variables.
#'
#' @param data A data.frame containing numeric variables.
#' @param variables Character vector with variable names to include.
#'   If NULL, uses available default variables among L, W, LA.
#' @param hist Logical; if TRUE, draws histograms on the diagonal.
#' @param pch Plotting character for points.
#' @param cex Point size.
#' @param col Point color.
#' @param main Optional main title.
#'
#' @return Invisibly returns the selected data used in the matrix plot.
#' @examples
#' data(leafarea_sample)
#'
#' if(interactive()){
#'   la_matrixplot(leafarea_sample, variables = c("L", "W", "LA"))
#' }
#' @export
la_matrixplot <- function(data,
                          variables = NULL,
                          hist = TRUE,
                          pch = 19,
                          cex = 0.6,
                          col = "darkgreen",
                          main = NULL) {
  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame.", call. = FALSE)
  }

  if (is.null(variables)) {
    variables <- intersect(c("L", "W", "LA"), names(data))
  }

  if (length(variables) < 2) {
    stop("At least two variables are required to build a matrix plot.", call. = FALSE)
  }

  missing_vars <- setdiff(variables, names(data))
  if (length(missing_vars) > 0) {
    stop(
      paste0(
        "The following variables are not present in 'data': ",
        paste(missing_vars, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  selected_data <- data[, variables, drop = FALSE]

  numeric_check <- vapply(selected_data, is.numeric, logical(1))
  if (!all(numeric_check)) {
    non_numeric <- names(selected_data)[!numeric_check]
    stop(
      paste0(
        "All selected variables must be numeric. Non-numeric variables: ",
        paste(non_numeric, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  selected_data <- stats::na.omit(selected_data)

  if (nrow(selected_data) == 0) {
    stop("No complete cases are available for the selected variables.", call. = FALSE)
  }

  if (isTRUE(hist)) {
    panel_hist <- function(x, ...) {
      usr <- graphics::par("usr")
      on.exit(graphics::par(usr = usr), add = TRUE)
      graphics::par(usr = c(usr[1:2], 0, 1.5))
      h <- graphics::hist(x, plot = FALSE)
      breaks <- h$breaks
      nB <- length(breaks)
      y <- h$counts
      y <- y / max(y)
      graphics::rect(
        breaks[-nB], 0, breaks[-1], y,
        col = "lightgray", border = "white"
      )
    }

    graphics::pairs(
      selected_data,
      main = main,
      pch = pch,
      cex = cex,
      col = col,
      diag.panel = panel_hist
    )
  } else {
    graphics::pairs(
      selected_data,
      main = main,
      pch = pch,
      cex = cex,
      col = col
    )
  }

  invisible(selected_data)
}

#' Create a default matrix plot for leaf variables
#'
#' Generates a matrix plot using available default variables among L, W, and LA.
#'
#' @param data A data.frame containing leaf measurements.
#' @param hist Logical; if TRUE, draws histograms on the diagonal.
#' @param pch Plotting character for points.
#' @param cex Point size.
#' @param col Point color.
#' @param main Optional main title.
#'
#' @return Invisibly returns the selected data used in the matrix plot.
#' @examples
#' data(leafarea_sample)
#'
#' if(interactive()){
#'   la_matrixplot_default(leafarea_sample)
#' }
#' @export
la_matrixplot_default <- function(data,
                                  hist = TRUE,
                                  pch = 19,
                                  cex = 0.6,
                                  col = "darkgreen",
                                  main = "Matrix plot of leaf variables") {
  default_vars <- intersect(c("L", "W", "LA"), names(data))

  if (length(default_vars) < 2) {
    stop("At least two of the default variables ('L', 'W', 'LA') must be present.", call. = FALSE)
  }

  la_matrixplot(
    data = data,
    variables = default_vars,
    hist = hist,
    pch = pch,
    cex = cex,
    col = col,
    main = main
  )
}