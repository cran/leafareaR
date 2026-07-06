# Performance metrics for leafareaR

#' @keywords internal
#' @noRd
la_check_metric_vectors <- function(observed, predicted) {
  if (missing(observed) || missing(predicted)) {
    stop("Both 'observed' and 'predicted' must be provided.", call. = FALSE)
  }

  if (!is.numeric(observed) || !is.numeric(predicted)) {
    stop("'observed' and 'predicted' must be numeric vectors.", call. = FALSE)
  }

  if (length(observed) != length(predicted)) {
    stop("'observed' and 'predicted' must have the same length.", call. = FALSE)
  }

  keep <- stats::complete.cases(observed, predicted)
  observed <- observed[keep]
  predicted <- predicted[keep]

  if (length(observed) == 0) {
    stop("No complete observed/predicted pairs are available.", call. = FALSE)
  }

  list(observed = observed, predicted = predicted)
}

#' Calculate mean squared error
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#'
#' @return A numeric value.
#'
#' @examples
#' obs <- c(10, 12, 15, 18)
#' pred <- c(9.8, 12.1, 14.7, 18.4)
#' la_mse(obs, pred)
#' @export
la_mse <- function(observed, predicted) {
  vals <- la_check_metric_vectors(observed, predicted)
  mean((vals$observed - vals$predicted)^2)
}

#' Calculate root mean squared error
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#'
#' @return A numeric value.
#'
#' @examples
#' obs <- c(10, 12, 15, 18)
#' pred <- c(9.8, 12.1, 14.7, 18.4)
#' la_rmse(obs, pred)
#' @export
la_rmse <- function(observed, predicted) {
  sqrt(la_mse(observed, predicted))
}

#' Calculate mean absolute error
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#'
#' @return A numeric value.
#'
#' @examples
#' obs <- c(10, 12, 15, 18)
#' pred <- c(9.8, 12.1, 14.7, 18.4)
#' la_mae(obs, pred)
#' @export
la_mae <- function(observed, predicted) {
  vals <- la_check_metric_vectors(observed, predicted)
  mean(abs(vals$observed - vals$predicted))
}

#' Calculate mean absolute percentage error
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#'
#' @return A numeric value in percentage.
#'
#' @examples
#' obs <- c(10, 12, 15, 18)
#' pred <- c(9.8, 12.1, 14.7, 18.4)
#' la_mape(obs, pred)
#' @export
la_mape <- function(observed, predicted) {
  vals <- la_check_metric_vectors(observed, predicted)
  non_zero <- vals$observed != 0

  if (!any(non_zero)) {
    return(NA_real_)
  }

  mean(abs((vals$observed[non_zero] - vals$predicted[non_zero]) / vals$observed[non_zero])) * 100
}

#' Calculate prediction bias
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#'
#' @return A numeric value.
#'
#' @examples
#' obs <- c(10, 12, 15, 18)
#' pred <- c(9.8, 12.1, 14.7, 18.4)
#' la_bias(obs, pred)
#' @export
la_bias <- function(observed, predicted) {
  vals <- la_check_metric_vectors(observed, predicted)
  mean(vals$predicted - vals$observed)
}

#' Calculate absolute bias
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#'
#' @return A numeric value.
#'
#' @examples
#' obs <- c(10, 12, 15, 18)
#' pred <- c(9.8, 12.1, 14.7, 18.4)
#' la_abs_bias_metric(obs, pred)
#' @export
la_abs_bias_metric <- function(observed, predicted) {
  abs(la_bias(observed, predicted))
}

#' Calculate Pearson correlation coefficient
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#'
#' @return A numeric value.
#'
#' @examples
#' obs <- c(10, 12, 15, 18)
#' pred <- c(9.8, 12.1, 14.7, 18.4)
#' la_r(obs, pred)
#' @export
la_r <- function(observed, predicted) {
  vals <- la_check_metric_vectors(observed, predicted)

  if (length(vals$observed) < 2) {
    return(NA_real_)
  }

  stats::cor(vals$observed, vals$predicted, method = "pearson")
}

#' Calculate coefficient of determination
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#'
#' @return A numeric value.
#'
#' @examples
#' obs <- c(10, 12, 15, 18)
#' pred <- c(9.8, 12.1, 14.7, 18.4)
#' la_r_squared(obs, pred)
#' @export
la_r_squared <- function(observed, predicted) {
  r_val <- la_r(observed, predicted)
  if (is.na(r_val)) return(NA_real_)
  r_val^2
}

#' Calculate Willmott's index of agreement
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#'
#' @return A numeric value.
#'
#' @examples
#' obs <- c(10, 12, 15, 18)
#' pred <- c(9.8, 12.1, 14.7, 18.4)
#' la_d(obs, pred)
#' @export
la_d <- function(observed, predicted) {
  vals <- la_check_metric_vectors(observed, predicted)
  obs <- vals$observed
  pred <- vals$predicted
  obs_mean <- mean(obs)

  numerator <- sum((pred - obs)^2)
  denominator <- sum((abs(pred - obs_mean) + abs(obs - obs_mean))^2)

  if (isTRUE(all.equal(denominator, 0))) {
    return(NA_real_)
  }

  1 - (numerator / denominator)
}

#' Calculate Lin's concordance correlation coefficient
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#'
#' @return A numeric value.
#'
#' @examples
#' obs <- c(10, 12, 15, 18)
#' pred <- c(9.8, 12.1, 14.7, 18.4)
#' la_ccc(obs, pred)
#' @export
la_ccc <- function(observed, predicted) {
  vals <- la_check_metric_vectors(observed, predicted)
  x <- vals$observed
  y <- vals$predicted

  if (length(x) < 2) {
    return(NA_real_)
  }

  mx <- mean(x)
  my <- mean(y)
  vx <- stats::var(x)
  vy <- stats::var(y)
  cov_xy <- stats::cov(x, y)

  denom <- vx + vy + (mx - my)^2
  if (isTRUE(all.equal(denom, 0))) {
    return(NA_real_)
  }

  (2 * cov_xy) / denom
}

#' Calculate Nash-Sutcliffe efficiency
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#'
#' @return A numeric value.
#'
#' @examples
#' obs <- c(10, 12, 15, 18)
#' pred <- c(9.8, 12.1, 14.7, 18.4)
#' la_nse(obs, pred)
#' @export
la_nse <- function(observed, predicted) {
  vals <- la_check_metric_vectors(observed, predicted)
  obs <- vals$observed
  pred <- vals$predicted

  denom <- sum((obs - mean(obs))^2)
  if (isTRUE(all.equal(denom, 0))) {
    return(NA_real_)
  }

  1 - sum((obs - pred)^2) / denom
}

#' Calculate a standard metric table from observed and predicted values
#'
#' @param observed Numeric vector of observed values.
#' @param predicted Numeric vector of predicted values.
#' @param n_parameters Optional number of estimated parameters.
#' @param model_object Optional fitted model object used to extract AIC and BIC.
#' @param digits Number of decimal places for rounding.
#'
#' @return A one-row data.frame.
#'
#' @examples
#' obs <- c(10, 12, 15, 18)
#' pred <- c(9.8, 12.1, 14.7, 18.4)
#' la_metric_table(obs, pred)
#' @export
la_metric_table <- function(observed,
                            predicted,
                            n_parameters = NA_integer_,
                            model_object = NULL,
                            digits = 4) {
  vals <- la_check_metric_vectors(observed, predicted)

  has_p <- !is.na(n_parameters)
  has_model <- !is.null(model_object)

  out <- data.frame(
    n = length(vals$observed),
    p = if (has_p) n_parameters else NA_integer_,
    MSE = la_mse(vals$observed, vals$predicted),
    RMSE = la_rmse(vals$observed, vals$predicted),
    MAE = la_mae(vals$observed, vals$predicted),
    MAPE = la_mape(vals$observed, vals$predicted),
    BIAS = la_bias(vals$observed, vals$predicted),
    ABS_BIAS = la_abs_bias_metric(vals$observed, vals$predicted),
    d = la_d(vals$observed, vals$predicted),
    r = la_r(vals$observed, vals$predicted),
    CCC = la_ccc(vals$observed, vals$predicted),
    R2 = la_r_squared(vals$observed, vals$predicted),
    NSE = la_nse(vals$observed, vals$predicted),
    AIC = if (has_model) tryCatch(stats::AIC(model_object), error = function(e) NA_real_) else NA_real_,
    BIC = if (has_model) tryCatch(stats::BIC(model_object), error = function(e) NA_real_) else NA_real_,
    stringsAsFactors = FALSE
  )

  if (!has_p) {
    out$p <- NULL
  }

  if (!has_model) {
    out$AIC <- NULL
    out$BIC <- NULL
  }

  numeric_cols <- vapply(out, is.numeric, logical(1))
  out[numeric_cols] <- lapply(out[numeric_cols], round, digits = digits)
  out
}

#' @keywords internal
#' @noRd
la_model_n_parameters <- function(model) {
  if (inherits(model, "lm")) return(length(stats::coef(model)))
  if (inherits(model, "nls")) return(length(stats::coef(model)))
  if (inherits(model, "merMod")) return(length(lme4::fixef(model)))
  NA_integer_
}

#' @keywords internal
#' @noRd
la_extract_model_values <- function(model, data = NULL, response = "LA") {
  if (inherits(model, "lm")) {
    return(list(
      observed = stats::model.response(stats::model.frame(model)),
      fitted = stats::fitted(model)
    ))
  }

  if (inherits(model, "nls")) {
    if (is.null(data) || !response %in% names(data)) {
      stop("For 'nls' models, 'data' must be provided and contain the response variable.", call. = FALSE)
    }
    return(list(observed = data[[response]], fitted = stats::fitted(model)))
  }

  if (inherits(model, "merMod")) {
    if (is.null(data) || !response %in% names(data)) {
      stop("For mixed models, 'data' must be provided and contain the response variable.", call. = FALSE)
    }
    return(list(observed = data[[response]], fitted = stats::fitted(model)))
  }

  stop("Unsupported model class for metric extraction.", call. = FALSE)
}

#' Evaluate a single fitted model
#'
#' @param model A fitted model object (`lm`, `nls`, or `merMod`).
#' @param data Optional data.frame used to fit the model. Required for `nls`
#'   and mixed models.
#' @param response Character string with the response variable name.
#' @param model_id Optional model identifier.
#' @param model_type Optional model type label.
#' @param digits Number of decimal places for rounding.
#'
#' @return A one-row data.frame.
#'
#' @examples
#' data(leafarea_sample)
#' dat <- la_create_derived(leafarea_sample, variables = "LW")
#' m <- lm(LA ~ LW, data = dat)
#' la_evaluate_model(m, model_id = "lm_LW", model_type = "linear")
#' @export
la_evaluate_model <- function(model,
                              data = NULL,
                              response = "LA",
                              model_id = NA_character_,
                              model_type = NA_character_,
                              digits = 4) {
  vals <- la_extract_model_values(model = model, data = data, response = response)

  out <- la_metric_table(
    observed = vals$observed,
    predicted = vals$fitted,
    n_parameters = la_model_n_parameters(model),
    model_object = model,
    digits = digits
  )

  out$model_id <- model_id
  out$model_type <- model_type
  out <- out[, c("model_id", "model_type", setdiff(names(out), c("model_id", "model_type"))), drop = FALSE]
  out
}

#' Evaluate all linear models from a `la_fit_linear_models()` object
#'
#' @param fit_object Object returned by `la_fit_linear_models()`.
#' @param digits Number of decimal places for rounding.
#'
#' @return A data.frame with metrics for all candidate linear models.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_linear_models(leafarea_sample)
#' met <- la_evaluate_linear_models(fit)
#' met[, c("model_id", "RMSE", "R2")]
#' @export
la_evaluate_linear_models <- function(fit_object, digits = 4) {
  if (!is.list(fit_object) || is.null(fit_object$models) || is.null(fit_object$data)) {
    stop("'fit_object' must be a valid object returned by 'la_fit_linear_models()'.", call. = FALSE)
  }

  evaluated <- lapply(names(fit_object$models), function(id) {
    model <- fit_object$models[[id]]

    if (inherits(model, "error")) {
      return(data.frame(
        model_id = id, model_type = "linear",
        n = NA_integer_, p = NA_integer_,
        MSE = NA_real_, RMSE = NA_real_, MAE = NA_real_, MAPE = NA_real_,
        BIAS = NA_real_, ABS_BIAS = NA_real_, d = NA_real_, r = NA_real_,
        CCC = NA_real_, R2 = NA_real_, NSE = NA_real_,
        AIC = NA_real_, BIC = NA_real_,
        stringsAsFactors = FALSE
      ))
    }

    la_evaluate_model(model, data = fit_object$data, response = "LA",
                      model_id = id, model_type = "linear", digits = digits)
  })

  out <- do.call(rbind, evaluated)
  rownames(out) <- NULL
  out
}

#' Evaluate all nonlinear models from a `la_fit_nonlinear_models()` object
#'
#' @param fit_object Object returned by `la_fit_nonlinear_models()`.
#' @param digits Number of decimal places for rounding.
#'
#' @return A data.frame with metrics for all candidate nonlinear models.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_nonlinear_models(leafarea_sample, 
#'                                models = c("power_LW", "exponential_LW"))
#' la_evaluate_nonlinear_models(fit)[, c("model_id", "RMSE", "R2")]
#' @export
la_evaluate_nonlinear_models <- function(fit_object, digits = 4) {
  if (!inherits(fit_object, "la_nonlinear_fit")) {
    stop("'fit_object' must be the result of 'la_fit_nonlinear_models()'.", call. = FALSE)
  }

  model_ids <- names(fit_object$models)
  if (length(model_ids) == 0 &&
      is.data.frame(fit_object$summary) &&
      "model_id" %in% names(fit_object$summary)) {
    model_ids <- as.character(fit_object$summary$model_id)
  }

  evaluated <- lapply(model_ids, function(id) {
    model <- fit_object$models[[id]]

    if (is.null(model)) {
      return(data.frame(
        model_id = id, model_type = "nonlinear",
        n = NA_integer_, p = NA_integer_,
        MSE = NA_real_, RMSE = NA_real_, MAE = NA_real_, MAPE = NA_real_,
        BIAS = NA_real_, ABS_BIAS = NA_real_, d = NA_real_, r = NA_real_,
        CCC = NA_real_, R2 = NA_real_, NSE = NA_real_,
        AIC = NA_real_, BIC = NA_real_,
        stringsAsFactors = FALSE
      ))
    }

    la_evaluate_model(model, data = fit_object$data, response = "LA",
                      model_id = id, model_type = "nonlinear", digits = digits)
  })

  out <- do.call(rbind, evaluated)
  rownames(out) <- NULL
  out
}

#' Evaluate all mixed models from a `la_fit_mixed_models()` object
#'
#' @param fit_object Object returned by `la_fit_mixed_models()`.
#' @param digits Number of decimal places for rounding.
#'
#' @return A data.frame with metrics for all candidate mixed models.
#'
#' @examples
#' \donttest{
#' data(leafarea_sample)
#' fit <- la_fit_mixed_models(leafarea_sample, group_var = "species")
#' la_evaluate_mixed_models(fit)[, c("model_id", "RMSE", "R2")]
#' }
#' @export
la_evaluate_mixed_models <- function(fit_object, digits = 4) {
  if (!inherits(fit_object, "la_mixed_fit")) {
    stop("'fit_object' must be the result of 'la_fit_mixed_models()'.", call. = FALSE)
  }

  evaluated <- lapply(names(fit_object$models), function(id) {
    model <- fit_object$models[[id]]

    if (inherits(model, "error")) {
      return(data.frame(
        model_id = id, model_type = "mixed",
        n = NA_integer_, p = NA_integer_,
        MSE = NA_real_, RMSE = NA_real_, MAE = NA_real_, MAPE = NA_real_,
        BIAS = NA_real_, ABS_BIAS = NA_real_, d = NA_real_, r = NA_real_,
        CCC = NA_real_, R2 = NA_real_, NSE = NA_real_,
        AIC = NA_real_, BIC = NA_real_,
        stringsAsFactors = FALSE
      ))
    }

    la_evaluate_model(model, data = fit_object$data, response = "LA",
                      model_id = id, model_type = "mixed", digits = digits)
  })

  out <- do.call(rbind, evaluated)
  rownames(out) <- NULL
  out
}