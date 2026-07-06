# Prediction utilities for leafareaR

#' @keywords internal
#' @noRd
.la_check_prediction_columns <- function(data, required_cols) {
  missing_cols <- setdiff(required_cols, names(data))

  if (length(missing_cols) > 0) {
    stop(
      paste0(
        "The following required columns are missing in 'data': ",
        paste(missing_cols, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}

#' Prepare prediction data
#'
#' Internal helper that adds the derived predictors required by fitted models.
#'
#' @param data A data.frame containing at least `L` and `W`.
#'
#' @return A data.frame enriched with derived predictors.
#' @keywords internal
#' @noRd
la_prepare_prediction_data <- function(data) {
  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame.", call. = FALSE)
  }

  .la_check_prediction_columns(data, c("L", "W"))

  if (!is.numeric(data$L) || !is.numeric(data$W)) {
    stop("'L' and 'W' must be numeric.", call. = FALSE)
  }

  out <- data

  # Add every derived predictor currently supported by the package.
  if (exists("la_create_derived", mode = "function") &&
      exists("la_list_derived", mode = "function")) {
    derived_vars <- tryCatch(la_list_derived(), error = function(e) character(0))
    if (length(derived_vars) > 0) {
      out <- la_create_derived(out, variables = derived_vars, keep_original = TRUE)
    }
  } else {
    # Fallback in case the helper functions are unavailable during development.
    out$LW <- out$L * out$W
    out$L2 <- out$L^2
    out$W2 <- out$W^2
    out$L3 <- out$L^3
    out$W3 <- out$W^3
    out$L_plus_W <- out$L + out$W
    out$L2_plus_W2 <- out$L^2 + out$W^2
    out$sqrt_L <- ifelse(out$L >= 0, sqrt(out$L), NA_real_)
    out$sqrt_W <- ifelse(out$W >= 0, sqrt(out$W), NA_real_)
    out$log_L <- ifelse(out$L > 0, log(out$L), NA_real_)
    out$log_W <- ifelse(out$W > 0, log(out$W), NA_real_)
    out$inv_L <- ifelse(out$L != 0, 1 / out$L, NA_real_)
    out$inv_W <- ifelse(out$W != 0, 1 / out$W, NA_real_)
    out$L_div_W <- ifelse(out$W != 0, out$L / out$W, NA_real_)
    out$W_div_L <- ifelse(out$L != 0, out$W / out$L, NA_real_)
  }

  out
}

#' Predict from a fitted model
#'
#' Generic dispatcher for prediction from linear, nonlinear, or mixed models.
#'
#' @param model A fitted model object.
#' @param newdata A data.frame for prediction.
#' @param model_type One of `"auto"`, `"linear"`, `"nonlinear"`, or `"mixed"`.
#' @param allow_new_levels Logical used for mixed models.
#' @param re_form Optional random-effects structure used for mixed models.
#'
#' @return A data.frame containing the prediction columns.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_linear_models(leafarea_sample)
#' newdata_ex <- leafarea_sample[1:5, c("L", "W", "LA")]
#' la_predict_model(fit$models[["lm_LW"]], newdata_ex)
#' @export
la_predict_model <- function(model,
                             newdata,
                             model_type = c("auto", "linear", "nonlinear", "mixed"),
                             allow_new_levels = TRUE,
                             re_form = NULL) {
  model_type <- match.arg(model_type)

  if (!is.data.frame(newdata)) {
    stop("'newdata' must be a data.frame.", call. = FALSE)
  }

  pred_data <- la_prepare_prediction_data(newdata)

  if (model_type == "auto") {
    if (inherits(model, "lmerMod")) {
      model_type <- "mixed"
    } else if (inherits(model, "nls")) {
      model_type <- "nonlinear"
    } else if (inherits(model, "lm")) {
      model_type <- "linear"
    } else {
      stop(
        "Could not infer 'model_type'. Please set model_type explicitly.",
        call. = FALSE
      )
    }
  }

  pred <- switch(
    model_type,
    linear = stats::predict(model, newdata = pred_data),
    nonlinear = stats::predict(model, newdata = pred_data),
    mixed = stats::predict(
      model,
      newdata = pred_data,
      allow.new.levels = allow_new_levels,
      re.form = re_form
    )
  )

  out <- pred_data
  out$LA_pred <- as.numeric(pred)

  if ("LA" %in% names(out)) {
    out$residual <- out$LA - out$LA_pred
  }

  out
}

#' Predict from a linear model
#'
#' @param model An object of class `lm`.
#' @param newdata A data.frame for prediction.
#'
#' @return A data.frame.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_linear_models(leafarea_sample)
#' newdata_ex <- leafarea_sample[1:5, c("L", "W", "LA")]
#' la_predict_linear_model(fit$models[["lm_LW"]], newdata_ex)
#' @export
la_predict_linear_model <- function(model, newdata) {
  if (!inherits(model, "lm")) {
    stop("'model' must be an object of class 'lm'.", call. = FALSE)
  }

  la_predict_model(model = model, newdata = newdata, model_type = "linear")
}

#' Predict from a nonlinear model
#'
#' @param model An object of class `nls`.
#' @param newdata A data.frame for prediction.
#'
#' @return A data.frame.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_nonlinear_models(leafarea_sample, models = c("power_LW"))
#' newdata_ex <- leafarea_sample[1:5, c("L", "W", "LA")]
#' la_predict_nonlinear_model(fit$models[["power_LW"]], newdata_ex)
#' @export
la_predict_nonlinear_model <- function(model, newdata) {
  if (!inherits(model, "nls")) {
    stop("'model' must be an object of class 'nls'.", call. = FALSE)
  }

  la_predict_model(model = model, newdata = newdata, model_type = "nonlinear")
}

#' Predict from a mixed model
#'
#' @param model An object of class `lmerMod`.
#' @param newdata A data.frame for prediction.
#' @param allow_new_levels Logical used for mixed models.
#' @param re_form Optional random-effects structure used for mixed models.
#'
#' @return A data.frame.
#'
#' @examples
#' \donttest{
#' data(leafarea_sample)
#' fit <- la_fit_mixed_models(leafarea_sample, group_var = "species")
#' newdata_ex <- leafarea_sample[1:5, c("L", "W", "LA", "species")]
#' la_predict_mixed_model(fit$models[[names(fit$models)[1]]], newdata_ex)
#' }
#' @export
la_predict_mixed_model <- function(model,
                                   newdata,
                                   allow_new_levels = TRUE,
                                   re_form = NULL) {
  if (!inherits(model, "lmerMod")) {
    stop("'model' must be an object of class 'lmerMod'.", call. = FALSE)
  }

  la_predict_model(
    model = model,
    newdata = newdata,
    model_type = "mixed",
    allow_new_levels = allow_new_levels,
    re_form = re_form
  )
}

#' @keywords internal
#' @noRd
.la_resolve_model <- function(fit_object, model_id) {
  if (!is.list(fit_object) || is.null(fit_object$models)) {
    stop(
      "'fit_object' must be a fitted model result list containing a 'models' element.",
      call. = FALSE
    )
  }

  if (is.numeric(model_id)) {
    if (length(model_id) != 1 || is.na(model_id) || model_id < 1) {
      stop("'model_id' must be a positive integer or a valid model name.", call. = FALSE)
    }

    if (model_id > length(fit_object$models)) {
      stop("'model_id' is out of range for the fitted models list.", call. = FALSE)
    }

    model <- fit_object$models[[model_id]]
    model_name <- names(fit_object$models)[model_id]
    return(list(model = model, model_name = model_name))
  }

  if (is.character(model_id)) {
    if (length(model_id) != 1 || is.na(model_id) || model_id == "") {
      stop("'model_id' must be a positive integer or a valid model name.", call. = FALSE)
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
    return(list(model = model, model_name = model_id))
  }

  stop("'model_id' must be a positive integer or a valid model name.", call. = FALSE)
}

#' Predict using one selected model from a fit object
#'
#' @param fit_object A fitted-model result object containing `models`.
#' @param model_id Model position or model name.
#' @param newdata A data.frame for prediction.
#' @param allow_new_levels Logical used for mixed models.
#' @param re_form Optional random-effects structure used for mixed models.
#'
#' @return A data.frame.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_linear_models(leafarea_sample)
#' newdata_ex <- leafarea_sample[1:5, c("L", "W", "LA")]
#' la_predict_from_results(fit, model_id = "lm_LW", newdata = newdata_ex)
#' @export
la_predict_from_results <- function(fit_object,
                                    model_id = 1,
                                    newdata,
                                    allow_new_levels = TRUE,
                                    re_form = NULL) {
  resolved <- .la_resolve_model(fit_object, model_id)

  la_predict_model(
    model = resolved$model,
    newdata = newdata,
    model_type = "auto",
    allow_new_levels = allow_new_levels,
    re_form = re_form
  )
}

#' Predict from the top-ranked model
#'
#' @param ranked_table A ranked data.frame containing `model_id`.
#' @param fit_object A fitted-model result object containing `models`.
#' @param rank_position Row position within `ranked_table`.
#' @param newdata A data.frame for prediction.
#' @param allow_new_levels Logical used for mixed models.
#' @param re_form Optional random-effects structure used for mixed models.
#'
#' @return A data.frame.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_linear_models(leafarea_sample)
#' met <- la_evaluate_linear_models(fit)
#' ranked <- la_rank_models(met)
#' newdata_ex <- leafarea_sample[1:5, c("L", "W", "LA")]
#' la_predict_top_ranked(
#'   ranked,
#'   fit,
#'   rank_position = 1,
#'   newdata = newdata_ex
#' )
#' @export
la_predict_top_ranked <- function(ranked_table,
                                  fit_object,
                                  rank_position = 1,
                                  newdata,
                                  allow_new_levels = TRUE,
                                  re_form = NULL) {
  if (!is.data.frame(ranked_table)) {
    stop("'ranked_table' must be a data.frame.", call. = FALSE)
  }

  if (!("model_id" %in% names(ranked_table))) {
    stop("'ranked_table' must contain a 'model_id' column.", call. = FALSE)
  }

  if (!is.numeric(rank_position) || length(rank_position) != 1 || rank_position < 1) {
    stop("'rank_position' must be a positive integer.", call. = FALSE)
  }

  if (rank_position > nrow(ranked_table)) {
    stop("'rank_position' is out of range for 'ranked_table'.", call. = FALSE)
  }

  selected_model_id <- ranked_table$model_id[rank_position]

  la_predict_from_results(
    fit_object = fit_object,
    model_id = selected_model_id,
    newdata = newdata,
    allow_new_levels = allow_new_levels,
    re_form = re_form
  )
}
