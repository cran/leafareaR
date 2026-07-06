# Linear model fitting for leafareaR

#' List default linear model formulas
#'
#' Returns the default set of candidate linear formulas used by
#' `la_fit_linear_models()`.
#'
#' @param include_no_intercept Logical. If `TRUE`, includes the no-intercept
#'   model `LA ~ 0 + LW`.
#' @param include_multiple Logical. If `TRUE`, includes multiple linear models.
#' @param include_polynomial Logical. If `TRUE`, includes quadratic and cubic
#'   linear models based on derived variables.
#'
#' @return A named list of formulas.
#'
#' @examples
#' names(la_linear_formulas())
#' @export
la_linear_formulas <- function(include_no_intercept = TRUE,
                               include_multiple = TRUE,
                               include_polynomial = TRUE) {

  formulas <- list(
    lm_L = stats::as.formula("LA ~ L"),
    lm_W = stats::as.formula("LA ~ W"),
    lm_LW = stats::as.formula("LA ~ LW")
  )

  if (isTRUE(include_no_intercept)) {
    formulas$lm_LW_no_intercept <- stats::as.formula("LA ~ 0 + LW")
  }

  if (isTRUE(include_multiple)) {
    formulas$lm_L_plus_W <- stats::as.formula("LA ~ L + W")
    formulas$lm_L_plus_W_plus_LW <- stats::as.formula("LA ~ L + W + LW")
  }

  if (isTRUE(include_polynomial)) {
    formulas$lm_L2 <- stats::as.formula("LA ~ L2")
    formulas$lm_W2 <- stats::as.formula("LA ~ W2")
    formulas$lm_quad = stats::as.formula("LA ~ L + W + L2 + W2")
    formulas$lm_full_poly2 <- stats::as.formula("LA ~ L + W + LW + L2 + W2")
    formulas$lm_L3 <- stats::as.formula("LA ~ L3")
    formulas$lm_W3 <- stats::as.formula("LA ~ W3")
    formulas$lm_cubic <- stats::as.formula("LA ~ L + W + L2 + W2 + L3 + W3")
    formulas$lm_full_poly3 <- stats::as.formula("LA ~ L + W + LW + L2 + W2 + L3 + W3")
  }

  formulas
}

#' @keywords internal
#' @noRd
la_formula_variables <- function(formula) {
  all.vars(formula)
}

#' @keywords internal
#' @noRd
la_prepare_linear_data <- function(data, formulas) {
  data <- la_validate_input(data)

  formula_vars <- unique(unlist(lapply(formulas, la_formula_variables), use.names = FALSE))
  needed_predictors <- setdiff(formula_vars, "LA")

  derived_available <- la_list_derived()
  to_create <- intersect(needed_predictors, derived_available)

  if (length(to_create) > 0) {
    data <- la_create_derived(data = data, variables = to_create, keep_original = TRUE)
  }

  missing_after_creation <- setdiff(needed_predictors, names(data))
  if (length(missing_after_creation) > 0) {
    stop(
      paste0(
        "The following variables required by the formulas are missing: ",
        paste(missing_after_creation, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  data
}

#' @keywords internal
#' @noRd
la_fit_one_lm <- function(formula, data) {
  tryCatch(
    stats::lm(formula = formula, data = data),
    error = function(e) e
  )
}

#' @keywords internal
#' @noRd
la_summarize_lm <- function(model, model_id, formula_chr) {
  if (inherits(model, "error")) {
    return(data.frame(
      model_id = model_id,
      formula = formula_chr,
      model_type = "linear",
      status = "failed",
      message = conditionMessage(model),
      n = NA_integer_,
      p = NA_integer_,
      r_squared = NA_real_,
      adj_r_squared = NA_real_,
      sigma = NA_real_,
      aic = NA_real_,
      bic = NA_real_,
      stringsAsFactors = FALSE
    ))
  }

  sm <- summary(model)
  n_obs <- stats::nobs(model)
  p_par <- length(stats::coef(model))

  data.frame(
    model_id = model_id,
    formula = formula_chr,
    model_type = "linear",
    status = "ok",
    message = NA_character_,
    n = n_obs,
    p = p_par,
    r_squared = unname(sm$r.squared),
    adj_r_squared = unname(sm$adj.r.squared),
    sigma = unname(sm$sigma),
    aic = stats::AIC(model),
    bic = stats::BIC(model),
    stringsAsFactors = FALSE
  )
}

#' Fit candidate linear models for leaf area estimation
#'
#' Fits a default or user-supplied set of linear models using `L`, `W`, `LA`,
#' and derived variables created automatically when needed.
#'
#' @param data A data.frame containing at least `L`, `W`, and `LA`.
#' @param formulas Optional named list of formulas. If `NULL`, the default
#'   formulas from `la_linear_formulas()` are used.
#' @param include_no_intercept Logical. Only used when `formulas = NULL`.
#' @param include_multiple Logical. Only used when `formulas = NULL`.
#' @param include_polynomial Logical. Only used when `formulas = NULL`.
#'
#' @return A list with fitted models, formulas, modeling data, and a summary
#'   table enriched with equation information.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_linear_models(leafarea_sample)
#' names(fit$models)
#' @export
la_fit_linear_models <- function(data,
                                 formulas = NULL,
                                 include_no_intercept = TRUE,
                                 include_multiple = TRUE,
                                 include_polynomial = TRUE) {

  if (is.null(formulas)) {
    formulas <- la_linear_formulas(
      include_no_intercept = include_no_intercept,
      include_multiple = include_multiple,
      include_polynomial = include_polynomial
    )
  }

  if (!is.list(formulas) || length(formulas) == 0) {
    stop("'formulas' must be a non-empty list of model formulas.", call. = FALSE)
  }

  are_formulas <- vapply(formulas, inherits, logical(1), what = "formula")
  if (!all(are_formulas)) {
    stop("All elements in 'formulas' must be formula objects.", call. = FALSE)
  }

  if (is.null(names(formulas)) || any(names(formulas) == "")) {
    names(formulas) <- paste0("lm_", seq_along(formulas))
  }

  model_data <- la_prepare_linear_data(data = data, formulas = formulas)

  models <- lapply(formulas, la_fit_one_lm, data = model_data)

  results <- do.call(
    rbind,
    Map(
      f = function(model_obj, model_id, formula_obj) {
        la_summarize_lm(
          model = model_obj,
          model_id = model_id,
          formula_chr = paste(deparse(formula_obj), collapse = " ")
        )
      },
      model_obj = models,
      model_id = names(formulas),
      formula_obj = formulas
    )
  )

  rownames(results) <- NULL

  out <- list(
    data = model_data,
    formulas = formulas,
    models = models,
    results = results
  )

  out$results <- la_add_equation_to_results(out)
  out
}

#' Extract fitted values from linear model results
#'
#' Extracts observed and fitted values for one selected linear model from the
#' object returned by `la_fit_linear_models()`.
#'
#' @param fit_object Object returned by `la_fit_linear_models()`.
#' @param model_id Character string with the model identifier.
#'
#' @return A data.frame with observed, fitted, and residual values.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_linear_models(leafarea_sample)
#' head(la_linear_fitted_values(fit, "lm_LW"))
#' @export
la_linear_fitted_values <- function(fit_object, model_id) {
  if (!is.list(fit_object) || is.null(fit_object$models) || is.null(fit_object$data)) {
    stop("'fit_object' must be a valid object returned by 'la_fit_linear_models()'.",
         call. = FALSE)
  }

  if (missing(model_id) || length(model_id) != 1) {
    stop("'model_id' must be a single model identifier.", call. = FALSE)
  }

  if (!model_id %in% names(fit_object$models)) {
    stop(
      paste0(
        "Model '", model_id, "' was not found. Available models: ",
        paste(names(fit_object$models), collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  model <- fit_object$models[[model_id]]
  if (inherits(model, "error")) {
    stop(sprintf("Model '%s' failed and has no fitted values.", model_id), call. = FALSE)
  }

  data.frame(
    observed = fit_object$data$LA,
    fitted = stats::fitted(model),
    residual = stats::residuals(model),
    stringsAsFactors = FALSE
  )
}
