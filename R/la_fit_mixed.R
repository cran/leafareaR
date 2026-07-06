# Mixed-effects model fitting for leafareaR

#' List default mixed-model formulas
#'
#' Returns the default set of candidate mixed-model formulas used by
#' `la_fit_mixed_models()`.
#'
#' @param group_var Character string with the grouping variable name.
#' @param random_slope Logical. If `TRUE`, includes selected random-slope
#'   formulations.
#' @param include_multiple Logical. If `TRUE`, includes multiple fixed-effect
#'   mixed models.
#' @param include_polynomial Logical. If `TRUE`, includes quadratic and cubic
#'   mixed models based on derived variables.
#'
#' @return A named list of formulas.
#'
#' @examples
#' names(la_mixed_formulas("species"))
#' @export
la_mixed_formulas <- function(group_var,
                              random_slope = FALSE,
                              include_multiple = TRUE,
                              include_polynomial = TRUE) {

  if (!is.character(group_var) || length(group_var) != 1 || is.na(group_var) || group_var == "") {
    stop("'group_var' must be a single non-empty character string.", call. = FALSE)
  }

  formulas <- list(
    lmm_L = stats::as.formula(paste0("LA ~ L + (1 | ", group_var, ")")),
    lmm_W = stats::as.formula(paste0("LA ~ W + (1 | ", group_var, ")")),
    lmm_LW = stats::as.formula(paste0("LA ~ LW + (1 | ", group_var, ")"))
  )

  if (isTRUE(include_multiple)) {
    formulas$lmm_L_plus_W <- stats::as.formula(paste0("LA ~ L + W + (1 | ", group_var, ")"))
    formulas$lmm_L_plus_W_plus_LW <- stats::as.formula(paste0("LA ~ L + W + LW + (1 | ", group_var, ")"))
  }

  if (isTRUE(include_polynomial)) {
    formulas$lmm_L2 <- stats::as.formula(paste0("LA ~ L2 + (1 | ", group_var, ")"))
    formulas$lmm_W2 <- stats::as.formula(paste0("LA ~ W2 + (1 | ", group_var, ")"))
    formulas$lmm_poly2 <- stats::as.formula(paste0("LA ~ L + W + L2 + W2 + (1 | ", group_var, ")"))
    formulas$lmm_full_poly2 <- stats::as.formula(paste0("LA ~ L + W + LW + L2 + W2 + (1 | ", group_var, ")"))
    formulas$lmm_L3 <- stats::as.formula(paste0("LA ~ L3 + (1 | ", group_var, ")"))
    formulas$lmm_W3 <- stats::as.formula(paste0("LA ~ W3 + (1 | ", group_var, ")"))
    formulas$lmm_poly3 <- stats::as.formula(paste0("LA ~ L + W + L2 + W2 + L3 + W3 + (1 | ", group_var, ")"))
    formulas$lmm_full_poly3 <- stats::as.formula(paste0("LA ~ L + W + LW + L2 + W2 + L3 + W3 + (1 | ", group_var, ")"))
  }

  if (isTRUE(random_slope)) {
    formulas$lmm_LW_random_slope <- stats::as.formula(paste0("LA ~ LW + (1 + LW | ", group_var, ")"))
    formulas$lmm_L_plus_W_random_slope <- stats::as.formula(paste0("LA ~ L + W + (1 + L | ", group_var, ")"))
  }

  formulas
}

#' @keywords internal
#' @noRd
la_prepare_mixed_data <- function(data, formulas, group_var) {
  if (!group_var %in% names(data)) {
    stop(paste0("The grouping variable '", group_var, "' is not present in 'data'."), call. = FALSE)
  }

  data <- la_validate_input(
    data,
    l_col = "L",
    w_col = "W",
    la_col = "LA",
    keep_all_columns = TRUE
  )

  if (all(is.na(data[[group_var]]))) {
    stop(paste0("The grouping variable '", group_var, "' contains only missing values."), call. = FALSE)
  }

  data <- data[stats::complete.cases(data[, c("L", "W", "LA", group_var)]), , drop = FALSE]

  if (nrow(data) == 0) {
    stop("No complete cases are available after filtering the grouping variable.", call. = FALSE)
  }

  data[[group_var]] <- as.factor(data[[group_var]])

  if (length(unique(data[[group_var]])) < 2) {
    stop("Mixed models require at least two levels in the grouping variable.", call. = FALSE)
  }

  formula_vars <- unique(unlist(lapply(formulas, all.vars), use.names = FALSE))
  needed_predictors <- setdiff(formula_vars, c("LA", group_var))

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
la_fit_one_lmm <- function(formula, data, REML = FALSE, control = NULL) {
  if (is.null(control)) {
    control <- lme4::lmerControl(
      optimizer = "bobyqa",
      calc.derivs = FALSE,
      check.conv.singular = "ignore"
    )
  }

  tryCatch(
    lmerTest::lmer(
      formula = formula,
      data = data,
      REML = REML,
      control = control
    ),
    error = function(e) e
  )
}

#' @keywords internal
#' @noRd
la_summarize_lmm <- function(model, model_id, formula_chr) {
  if (inherits(model, "error")) {
    return(data.frame(
      model_id = model_id,
      formula = formula_chr,
      model_type = "mixed",
      status = "failed",
      message = conditionMessage(model),
      n = NA_integer_,
      groups = NA_integer_,
      p = NA_integer_,
      aic = NA_real_,
      bic = NA_real_,
      logLik = NA_real_,
      sigma = NA_real_,
      marginal_r2 = NA_real_,
      conditional_r2 = NA_real_,
      singular = NA,
      stringsAsFactors = FALSE
    ))
  }

  n_obs <- stats::nobs(model)
  p_par <- length(lme4::fixef(model))
  n_groups <- tryCatch(length(unique(lme4::getME(model, "flist")[[1]])), error = function(e) NA_integer_)
  sigma_val <- tryCatch(stats::sigma(model), error = function(e) NA_real_)
  singular_val <- tryCatch(lme4::isSingular(model, tol = 1e-04), error = function(e) NA)
  r2_vals <- tryCatch(MuMIn::r.squaredGLMM(model), error = function(e) NULL)

  marginal_r2 <- if (!is.null(r2_vals)) as.numeric(r2_vals[1]) else NA_real_
  conditional_r2 <- if (!is.null(r2_vals)) as.numeric(r2_vals[2]) else NA_real_

  data.frame(
    model_id = model_id,
    formula = formula_chr,
    model_type = "mixed",
    status = "ok",
    message = NA_character_,
    n = n_obs,
    groups = n_groups,
    p = p_par,
    aic = tryCatch(stats::AIC(model), error = function(e) NA_real_),
    bic = tryCatch(stats::BIC(model), error = function(e) NA_real_),
    logLik = tryCatch(as.numeric(stats::logLik(model)), error = function(e) NA_real_),
    sigma = sigma_val,
    marginal_r2 = marginal_r2,
    conditional_r2 = conditional_r2,
    singular = singular_val,
    stringsAsFactors = FALSE
  )
}

#' Fit candidate linear mixed-effects models for leaf area estimation
#'
#' Fits a default or user-supplied set of linear mixed-effects models using
#' `L`, `W`, `LA`, derived variables created automatically when needed, and a
#' user-supplied grouping variable.
#'
#' @param data A data.frame containing at least `L`, `W`, `LA`, and the
#'   grouping variable.
#' @param group_var Character string with the grouping variable name.
#' @param formulas Optional named list of formulas. If `NULL`, default formulas
#'   from `la_mixed_formulas()` are used.
#' @param random_slope Logical. Only used when `formulas = NULL`.
#' @param include_multiple Logical. Only used when `formulas = NULL`.
#' @param include_polynomial Logical. Only used when `formulas = NULL`.
#' @param REML Logical passed to `lmer()`.
#' @param control Optional control object passed to `lmer()`.
#'
#' @return A list with fitted models, formulas, modeling data, and a summary
#'   table enriched with equation information.
#'
#' @examples
#' \donttest{
#' data(leafarea_sample)
#' fit <- la_fit_mixed_models(leafarea_sample, group_var = "species")
#' names(fit$models)
#' }
#' @export
la_fit_mixed_models <- function(data,
                                group_var,
                                formulas = NULL,
                                random_slope = FALSE,
                                include_multiple = TRUE,
                                include_polynomial = TRUE,
                                REML = FALSE,
                                control = NULL) {

  if (is.null(formulas)) {
    formulas <- la_mixed_formulas(
      group_var = group_var,
      random_slope = random_slope,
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
    names(formulas) <- paste0("lmm_", seq_along(formulas))
  }

  model_data <- la_prepare_mixed_data(
    data = data,
    formulas = formulas,
    group_var = group_var
  )

  models <- lapply(
    formulas,
    la_fit_one_lmm,
    data = model_data,
    REML = REML,
    control = control
  )

  results <- do.call(
    rbind,
    Map(
      f = function(model_obj, model_id, formula_obj) {
        la_summarize_lmm(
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
    group_var = group_var,
    formulas = formulas,
    models = models,
    results = results
  )

  class(out) <- c("la_mixed_fit", class(out))
  out$results <- la_add_equation_to_results(out)
  out
}

#' Extract fitted values from mixed-model results
#'
#' @param fit_object Object returned by `la_fit_mixed_models()`.
#' @param model_id Character string with the model identifier.
#'
#' @return A data.frame with observed, fitted, residual, and group values.
#'
#' @examples
#' \donttest{
#' data(leafarea_sample)
#' fit <- la_fit_mixed_models(leafarea_sample, group_var = "species")
#' head(la_mixed_fitted_values(fit, names(fit$models)[1]))
#' }
#' @export
la_mixed_fitted_values <- function(fit_object, model_id) {
  if (!inherits(fit_object, "la_mixed_fit")) {
    stop("'fit_object' must be the result of 'la_fit_mixed_models()'.", call. = FALSE)
  }

  if (!model_id %in% names(fit_object$models)) {
    stop("'model_id' was not found in the fitted mixed model list.", call. = FALSE)
  }

  model <- fit_object$models[[model_id]]

  if (inherits(model, "error")) {
    stop("The selected mixed model was not successfully fitted.", call. = FALSE)
  }

  data.frame(
    observed = fit_object$data$LA,
    fitted = stats::fitted(model),
    residual = stats::residuals(model),
    group = fit_object$data[[fit_object$group_var]],
    stringsAsFactors = FALSE
  )
}

#' Extract coefficients from a mixed model
#'
#' @param fit_object Object returned by `la_fit_mixed_models()`.
#' @param model_id Character string with the model identifier.
#'
#' @return A data.frame with fixed-effect coefficients.
#'
#' @examples
#' \donttest{
#' data(leafarea_sample)
#' fit <- la_fit_mixed_models(leafarea_sample, group_var = "species")
#' la_mixed_coefficients(fit, names(fit$models)[1])
#' }
#' @export
la_mixed_coefficients <- function(fit_object, model_id) {
  if (!inherits(fit_object, "la_mixed_fit")) {
    stop("'fit_object' must be the result of 'la_fit_mixed_models()'.", call. = FALSE)
  }

  if (!model_id %in% names(fit_object$models)) {
    stop("'model_id' was not found in the fitted mixed model list.", call. = FALSE)
  }

  model <- fit_object$models[[model_id]]

  if (inherits(model, "error")) {
    stop("The selected mixed model was not successfully fitted.", call. = FALSE)
  }

  coef_vec <- lme4::fixef(model)

  data.frame(
    parameter = names(coef_vec),
    estimate = as.numeric(coef_vec),
    stringsAsFactors = FALSE
  )
}
