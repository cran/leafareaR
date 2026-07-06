# Descriptive statistics for leafareaR
#
# This file provides descriptive statistics for selected numeric variables.

# Internal helper: sample skewness
#' @keywords internal
#' @noRd
la_skewness <- function(x, na.rm = TRUE) {
  if (na.rm) x <- x[stats::complete.cases(x)]
  n <- length(x)

  if (n < 3) {
    return(NA_real_)
  }

  s <- stats::sd(x)
  if (is.na(s) || s == 0) {
    return(0)
  }

  m <- mean(x)
  sum(((x - m) / s)^3) * n / ((n - 1) * (n - 2))
}

# Internal helper: excess kurtosis
#' @keywords internal
#' @noRd
la_kurtosis <- function(x, na.rm = TRUE) {
  if (na.rm) x <- x[stats::complete.cases(x)]
  n <- length(x)

  if (n < 4) {
    return(NA_real_)
  }

  s <- stats::sd(x)
  if (is.na(s) || s == 0) {
    return(0)
  }

  m <- mean(x)

  term1 <- (n * (n + 1)) / ((n - 1) * (n - 2) * (n - 3)) * sum(((x - m) / s)^4)
  term2 <- (3 * (n - 1)^2) / ((n - 2) * (n - 3))

  term1 - term2
}

# Internal helper: descriptive statistics for a single numeric vector
#' @keywords internal
#' @noRd
la_descriptive_vector <- function(x, na.rm = TRUE, digits = 4) {
  if (!is.numeric(x)) {
    stop("All selected variables must be numeric.", call. = FALSE)
  }

  n_total <- length(x)
  n_missing <- sum(is.na(x))

  x_clean <- if (na.rm) x[!is.na(x)] else x
  n_valid <- length(x_clean)

  if (n_valid == 0) {
    return(data.frame(
      n = n_total,
      missing = n_missing,
      valid_n = 0,
      mean = NA_real_,
      median = NA_real_,
      min = NA_real_,
      max = NA_real_,
      range = NA_real_,
      variance = NA_real_,
      sd = NA_real_,
      se = NA_real_,
      cv_percent = NA_real_,
      q1 = NA_real_,
      q3 = NA_real_,
      iqr = NA_real_,
      skewness = NA_real_,
      kurtosis = NA_real_,
      stringsAsFactors = FALSE
    ))
  }

  mean_x <- mean(x_clean)
  median_x <- stats::median(x_clean)
  min_x <- min(x_clean)
  max_x <- max(x_clean)
  range_x <- max_x - min_x
  var_x <- if (n_valid > 1) stats::var(x_clean) else NA_real_
  sd_x <- if (n_valid > 1) stats::sd(x_clean) else NA_real_
  se_x <- if (!is.na(sd_x)) sd_x / sqrt(n_valid) else NA_real_
  cv_x <- if (!is.na(sd_x) && !isTRUE(all.equal(mean_x, 0))) (sd_x / mean_x) * 100 else NA_real_
  q1_x <- as.numeric(stats::quantile(x_clean, probs = 0.25, names = FALSE, type = 7))
  q3_x <- as.numeric(stats::quantile(x_clean, probs = 0.75, names = FALSE, type = 7))
  iqr_x <- stats::IQR(x_clean)
  skew_x <- la_skewness(x_clean, na.rm = FALSE)
  kurt_x <- la_kurtosis(x_clean, na.rm = FALSE)

  out <- data.frame(
    n = n_total,
    missing = n_missing,
    valid_n = n_valid,
    mean = mean_x,
    median = median_x,
    min = min_x,
    max = max_x,
    range = range_x,
    variance = var_x,
    sd = sd_x,
    se = se_x,
    cv_percent = cv_x,
    q1 = q1_x,
    q3 = q3_x,
    iqr = iqr_x,
    skewness = skew_x,
    kurtosis = kurt_x,
    stringsAsFactors = FALSE
  )

  numeric_cols <- vapply(out, is.numeric, logical(1))
  out[numeric_cols] <- lapply(out[numeric_cols], round, digits = digits)

  out
}

# Main function: descriptive statistics for selected variables
#' Calculate descriptive statistics for selected variables
#'
#' Computes a descriptive summary for selected numeric variables in a leaf area
#' dataset. The output is intended to support data exploration before model
#' fitting and can be applied to the original measurements as well as derived
#' predictors.
#'
#' @param data A data.frame containing numeric variables.
#' @param variables Character vector with variable names to summarize. If `NULL`,
#'   all numeric variables in `data` are used.
#' @param na.rm Logical. If `TRUE`, missing values are removed before computing
#'   statistics.
#' @param digits Number of decimal places used to round the output.
#'
#' @return A data.frame with descriptive statistics for each selected variable.
#'
#' @examples
#' data(leafarea_sample)
#' la_descriptive_stats(leafarea_sample, variables = c("L", "W", "LA"))
#' @export
la_descriptive_stats <- function(data,
                                 variables = NULL,
                                 na.rm = TRUE,
                                 digits = 4) {
  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame.", call. = FALSE)
  }

  if (is.null(variables)) {
    numeric_vars <- names(data)[vapply(data, is.numeric, logical(1))]
    if (length(numeric_vars) == 0) {
      stop("No numeric variables were found in 'data'.", call. = FALSE)
    }
    variables <- numeric_vars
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

  descriptive_list <- lapply(variables, function(var) {
    stats_df <- la_descriptive_vector(
      x = data[[var]],
      na.rm = na.rm,
      digits = digits
    )
    cbind(variable = var, stats_df, stringsAsFactors = FALSE)
  })

  out <- do.call(rbind, descriptive_list)
  rownames(out) <- NULL
  out
}

# Quick overview for the package default variables
#' Summarize the default leaf area variables
#'
#' Returns descriptive statistics for the default variables available in a
#' `leafareaR` dataset, using any combination of `L`, `W`, and `LA` found in
#' the supplied data.frame.
#'
#' @param data A data.frame containing at least one of `L`, `W`, or `LA`.
#' @param na.rm Logical. If `TRUE`, missing values are removed.
#' @param digits Number of decimal places used to round the output.
#'
#' @return A data.frame with descriptive statistics for the available default
#'   variables.
#'
#' @examples
#' data(leafarea_sample)
#' la_descriptive_default(leafarea_sample)
#' @export
la_descriptive_default <- function(data, na.rm = TRUE, digits = 4) {
  default_vars <- intersect(c("L", "W", "LA"), names(data))

  if (length(default_vars) == 0) {
    stop("No default variables ('L', 'W', 'LA') were found in 'data'.", call. = FALSE)
  }

  la_descriptive_stats(
    data = data,
    variables = default_vars,
    na.rm = na.rm,
    digits = digits
  )
}