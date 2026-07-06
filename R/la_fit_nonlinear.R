# Nonlinear model fitting for leafareaR
#
# This file defines nonlinear candidate formulas and fitting helpers
# for leaf area estimation using L, W, LA and selected derived variables.

#' Default nonlinear model specifications
#'
#' Returns the default built-in nonlinear candidate specifications.
#'
#' @return A named list of nonlinear model specifications.
#'
#' @examples
#' names(la_nonlinear_specs())
#' @export
la_nonlinear_specs <- function() {
  list(
    power_L = list(
      model_name = "power_L",
      equation = "LA = a * L^b",
      formula = LA ~ a * L^b,
      start = function(data) list(a = max(mean(data$LA, na.rm = TRUE), 0.1), b = 1)
    ),
    power_W = list(
      model_name = "power_W",
      equation = "LA = a * W^b",
      formula = LA ~ a * W^b,
      start = function(data) list(a = max(mean(data$LA, na.rm = TRUE), 0.1), b = 1)
    ),
    power_LW = list(
      model_name = "power_LW",
      equation = "LA = a * LW^b",
      formula = LA ~ a * LW^b,
      start = function(data) list(a = max(mean(data$LA, na.rm = TRUE), 0.1), b = 1)
    ),
    exponential_L = list(
      model_name = "exponential_L",
      equation = "LA = a * b^L",
      formula = LA ~ a * b^L,
      start = function(data) list(a = max(min(data$LA, na.rm = TRUE), 0.1), b = 1.01)
    ),
    exponential_W = list(
      model_name = "exponential_W",
      equation = "LA = a * b^W",
      formula = LA ~ a * b^W,
      start = function(data) list(a = max(min(data$LA, na.rm = TRUE), 0.1), b = 1.01)
    ),
    exponential_LW = list(
      model_name = "exponential_LW",
      equation = "LA = a * b^LW",
      formula = LA ~ a * b^LW,
      start = function(data) list(a = max(min(data$LA, na.rm = TRUE), 0.1), b = 1.001)
    ),
    allometric_LW = list(
      model_name = "allometric_LW",
      equation = "LA = a * L^b * W^c",
      formula = LA ~ a * L^b * W^c,
      start = function(data) list(a = 1, b = 1, c = 1)
    )
  )
}

#' @keywords internal
#' @noRd
la_prepare_nonlinear_data <- function(data, specs = NULL) {
  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame.", call. = FALSE)
  }

  required_vars <- c("L", "W", "LA")
  missing_vars <- setdiff(required_vars, names(data))

  if (length(missing_vars) > 0) {
    stop(
      paste0("The following required variables are missing: ",
             paste(missing_vars, collapse = ", ")),
      call. = FALSE
    )
  }

  if (!"LW" %in% names(data)) {
    data$LW <- data$L * data$W
  }

  # Create any additional derived predictors required by the nonlinear specs
  if (!is.null(specs) && length(specs) > 0) {
    vars_needed <- unique(unlist(lapply(specs, function(sp) {
      all.vars(sp$formula)
    }), use.names = FALSE))

    vars_needed <- setdiff(vars_needed, c("LA", "a", "b", "c", "d", "e"))
    derivable <- intersect(vars_needed, la_list_derived())

    if (length(derivable) > 0) {
      data <- la_create_derived(data, variables = derivable, keep_original = TRUE)
    }
  }

  data
}

#' @keywords internal
#' @noRd
la_fit_single_nonlinear <- function(data,
                                    spec,
                                    control = stats::nls.control(maxiter = 200, warnOnly = TRUE)) {
  start_vals <- spec$start(data)

  fit <- tryCatch(
    stats::nls(
      formula = spec$formula,
      data = data,
      start = start_vals,
      control = control
    ),
    error = function(e) e,
    warning = function(w) w
  )

  if (inherits(fit, "error") || inherits(fit, "warning")) {
    return(list(
      success = FALSE,
      model = NULL,
      error_message = conditionMessage(fit)
    ))
  }

  list(
    success = TRUE,
    model = fit,
    error_message = NA_character_
  )
}

#' Fit multiple nonlinear models
#'
#' Fits built-in or user-supplied nonlinear model specifications.
#'
#' @param data A data.frame containing at least `L`, `W`, and `LA`.
#' @param models Optional character vector of model IDs. Used only when `specs`
#'   is `NULL`.
#' @param specs Optional named list of nonlinear model specifications.
#' @param control Control list passed to `stats::nls()`.
#'
#' @return A list containing fitted models, specifications, data, and summary.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_nonlinear_models(leafarea_sample, models = c("power_LW", "exponential_LW"))
#' names(fit$models)
#' fit$summary[, c("model_id", "converged")]
#' @export
la_fit_nonlinear_models <- function(data,
                                    models = NULL,
                                    specs = NULL,
                                    control = stats::nls.control(maxiter = 200, warnOnly = TRUE)) {
  if (is.null(specs)) {
    specs <- la_nonlinear_specs()

    if (is.null(models)) {
      models <- names(specs)
    }

    invalid_models <- setdiff(models, names(specs))
    if (length(invalid_models) > 0) {
      stop(
        paste0("Unknown nonlinear model(s): ", paste(invalid_models, collapse = ", ")),
        call. = FALSE
      )
    }

    specs <- specs[models]
  } else {
    if (!is.list(specs) || length(specs) == 0) {
      stop("'specs' must be a non-empty named list.", call. = FALSE)
    }
    if (is.null(names(specs)) || any(names(specs) == "")) {
      stop("'specs' must be a named list of nonlinear specifications.", call. = FALSE)
    }
    models <- names(specs)
  }

  data <- la_prepare_nonlinear_data(data, specs = specs)

  fitted_models <- stats::setNames(vector("list", length(models)), models)
  summary_list <- vector("list", length(models))

  for (i in seq_along(models)) {
    model_id <- models[i]
    spec <- specs[[model_id]]
    fit_obj <- la_fit_single_nonlinear(data = data, spec = spec, control = control)

    if (isTRUE(fit_obj$success)) {
      fitted_models[[model_id]] <- fit_obj$model

      coefs <- stats::coef(fit_obj$model)
      summary_list[[i]] <- data.frame(
        model_id = model_id,
        model_name = spec$model_name,
        equation = spec$equation,
        model_type = "nonlinear",
        converged = TRUE,
        n_parameters = length(coefs),
        residual_se = summary(fit_obj$model)$sigma,
        aic = tryCatch(stats::AIC(fit_obj$model), error = function(e) NA_real_),
        bic = tryCatch(stats::BIC(fit_obj$model), error = function(e) NA_real_),
        error_message = NA_character_,
        stringsAsFactors = FALSE
      )
    } else {
      # Keep the failed model id in the list to preserve alignment with summary.
      fitted_models[model_id] <- list(NULL)

      summary_list[[i]] <- data.frame(
        model_id = model_id,
        model_name = spec$model_name,
        equation = spec$equation,
        model_type = "nonlinear",
        converged = FALSE,
        n_parameters = NA_integer_,
        residual_se = NA_real_,
        aic = NA_real_,
        bic = NA_real_,
        error_message = fit_obj$error_message,
        stringsAsFactors = FALSE
      )
    }
  }

  summary_table <- do.call(rbind, summary_list)
  rownames(summary_table) <- NULL

  out <- list(
    data = data,
    specs = specs,
    models = fitted_models,
    summary = summary_table
  )

  class(out) <- c("la_nonlinear_fit", class(out))
  out
}

#' Extract observed, fitted values and residuals for a selected nonlinear model
#'
#' @param fit_object Object returned by `la_fit_nonlinear_models()`.
#' @param model_id Character string with the model identifier.
#'
#' @return A data.frame with observed, fitted, and residual values.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_nonlinear_models(leafarea_sample, models = c("power_LW"))
#' head(la_nonlinear_fitted_values(fit, "power_LW"))
#' @export
la_nonlinear_fitted_values <- function(fit_object, model_id) {
  if (!inherits(fit_object, "la_nonlinear_fit")) {
    stop("'fit_object' must be the result of 'la_fit_nonlinear_models()'.", call. = FALSE)
  }

  if (!model_id %in% names(fit_object$models)) {
    stop("'model_id' was not found in the fitted model list.", call. = FALSE)
  }

  model <- fit_object$models[[model_id]]

  if (is.null(model)) {
    stop("The selected nonlinear model was not successfully fitted.", call. = FALSE)
  }

  fitted_vals <- stats::fitted(model)
  residual_vals <- stats::residuals(model)
  observed_vals <- fit_object$data$LA

  data.frame(
    observed = observed_vals,
    fitted = fitted_vals,
    residual = residual_vals,
    stringsAsFactors = FALSE
  )
}

#' Return coefficients from a selected nonlinear model
#'
#' @param fit_object Object returned by `la_fit_nonlinear_models()`.
#' @param model_id Character string with the model identifier.
#'
#' @return A data.frame with parameter estimates.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_nonlinear_models(leafarea_sample, models = c("power_LW"))
#' la_nonlinear_coefficients(fit, "power_LW")
#' @export
la_nonlinear_coefficients <- function(fit_object, model_id) {
  if (!inherits(fit_object, "la_nonlinear_fit")) {
    stop("'fit_object' must be the result of 'la_fit_nonlinear_models()'.", call. = FALSE)
  }

  if (!model_id %in% names(fit_object$models)) {
    stop("'model_id' was not found in the fitted model list.", call. = FALSE)
  }

  model <- fit_object$models[[model_id]]

  if (is.null(model)) {
    stop("The selected nonlinear model was not successfully fitted.", call. = FALSE)
  }

  coef_vec <- stats::coef(model)

  data.frame(
    parameter = names(coef_vec),
    estimate = as.numeric(coef_vec),
    stringsAsFactors = FALSE
  )
}
