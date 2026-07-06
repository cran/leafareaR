# Equation and coefficient helpers for leafareaR

#' Extract model coefficients
#'
#' Returns a coefficient table from a fitted linear, nonlinear, or mixed model.
#'
#' @param model A fitted model object.
#'
#' @return A data.frame with coefficient names and estimates.
#' @export
la_extract_coefficients <- function(model) {
  if (inherits(model, "lm")) {
    coef_vec <- stats::coef(model)
  } else if (inherits(model, "nls")) {
    coef_vec <- stats::coef(model)
  } else if (inherits(model, "merMod")) {
    coef_vec <- lme4::fixef(model)
  } else {
    stop("Unsupported model class for coefficient extraction.", call. = FALSE)
  }

  data.frame(
    parameter = names(coef_vec),
    estimate = as.numeric(coef_vec),
    stringsAsFactors = FALSE
  )
}

#' Build a readable equation from a fitted model
#'
#' Returns a readable equation starting with `LA =`.
#'
#' @param model A fitted model object.
#' @param digits Number of decimal places used in the displayed equation.
#'
#' @return A character string.
#' @export
la_build_equation <- function(model, digits = 4) {
  if (inherits(model, "lm")) {
    return(.la_build_linear_equation(model, digits = digits))
  }

  if (inherits(model, "nls")) {
    return(.la_build_nonlinear_equation(model, digits = digits))
  }

  if (inherits(model, "merMod")) {
    return(.la_build_mixed_equation(model, digits = digits))
  }

  stop("Unsupported model class for equation building.", call. = FALSE)
}

#' Add equation information to a results table
#'
#' Adds `equation`, `coefficients_text`, and `random_effect` columns to the
#' results or summary table returned by a model-fitting function.
#'
#' @param fit_object A fit object containing `models` and either `results` or
#'   `summary`.
#' @param digits Number of decimal places used in displayed equations.
#'
#' @return A data.frame.
#' @export
la_add_equation_to_results <- function(fit_object, digits = 4) {
  if (!is.list(fit_object) || is.null(fit_object$models)) {
    stop("'fit_object' must contain a 'models' element.", call. = FALSE)
  }

  tbl_name <- if ("results" %in% names(fit_object) && is.data.frame(fit_object$results)) {
    "results"
  } else if ("summary" %in% names(fit_object) && is.data.frame(fit_object$summary)) {
    "summary"
  } else {
    stop("'fit_object' must contain a data.frame named 'results' or 'summary'.", call. = FALSE)
  }

  out <- fit_object[[tbl_name]]

  if (!"model_id" %in% names(out)) {
    out$model_id <- names(fit_object$models)
  }

  equations <- vapply(out$model_id, function(id) {
    model <- fit_object$models[[id]]
    if (is.null(model) || inherits(model, "error")) {
      return(NA_character_)
    }
    la_build_equation(model, digits = digits)
  }, character(1))

  coefficients_text <- vapply(out$model_id, function(id) {
    model <- fit_object$models[[id]]
    if (is.null(model) || inherits(model, "error")) {
      return(NA_character_)
    }
    coef_df <- la_extract_coefficients(model)
    coef_df$estimate <- round(as.numeric(coef_df$estimate), digits)
    paste(paste0(coef_df$parameter, " = ", coef_df$estimate), collapse = "; ")
  }, character(1))

  random_effect <- vapply(out$model_id, function(id) {
    model <- fit_object$models[[id]]
    if (is.null(model) || inherits(model, "error") || !inherits(model, "merMod")) {
      return(NA_character_)
    }

    bars <- tryCatch(reformulas::findbars(stats::formula(model)), error = function(e) NULL)
    if (is.null(bars) || length(bars) == 0) {
      return(NA_character_)
    }

    paste(vapply(bars, function(x) paste(deparse(x), collapse = " "), character(1)), collapse = " + ")
  }, character(1))

  out$equation <- equations
  out$coefficients_text <- coefficients_text
  out$random_effect <- random_effect
  out
}

#' @keywords internal
#' @noRd
.la_round_num <- function(x, digits = 4) {
  format(round(as.numeric(x), digits), nsmall = digits, trim = TRUE, scientific = FALSE)
}

#' @keywords internal
#' @noRd
.la_display_name <- function(term) {
  if (is.na(term) || term == "") {
    return(term)
  }

  labels <- NULL
  if (exists("la_feature_display_names", mode = "function")) {
    labels <- tryCatch(la_feature_display_names(named = TRUE), error = function(e) NULL)
  }

  if (!is.null(labels) && term %in% names(labels)) {
    return(unname(labels[term]))
  }

  term <- gsub("L2_plus_W2", "L^2 + W^2", term, fixed = TRUE)
  term <- gsub("L_plus_W", "L + W", term, fixed = TRUE)
  term <- gsub("L_div_W", "L / W", term, fixed = TRUE)
  term <- gsub("W_div_L", "W / L", term, fixed = TRUE)
  term <- gsub("sqrt_L", "sqrt(L)", term, fixed = TRUE)
  term <- gsub("sqrt_W", "sqrt(W)", term, fixed = TRUE)
  term <- gsub("log_L", "log(L)", term, fixed = TRUE)
  term <- gsub("log_W", "log(W)", term, fixed = TRUE)
  term <- gsub("inv_L", "1/L", term, fixed = TRUE)
  term <- gsub("inv_W", "1/W", term, fixed = TRUE)
  term <- gsub("LW", "L * W", term, fixed = TRUE)
  term <- gsub("L2", "L^2", term, fixed = TRUE)
  term <- gsub("W2", "W^2", term, fixed = TRUE)
  term <- gsub("L3", "L^3", term, fixed = TRUE)
  term <- gsub("W3", "W^3", term, fixed = TRUE)
  term
}

#' @keywords internal
#' @noRd
.la_build_linear_equation <- function(model, digits = 4) {
  coef_vec <- stats::coef(model)
  coef_vec <- coef_vec[!is.na(coef_vec)]

  if (length(coef_vec) == 0) {
    return(NA_character_)
  }

  parts <- character(0)

  if ("(Intercept)" %in% names(coef_vec)) {
    parts <- c(parts, .la_round_num(coef_vec["(Intercept)"], digits))
    coef_vec <- coef_vec[setdiff(names(coef_vec), "(Intercept)")]
  }

  if (length(coef_vec) > 0) {
    for (nm in names(coef_vec)) {
      est <- as.numeric(coef_vec[[nm]])
      sign_txt <- if (length(parts) == 0) {
        if (est < 0) "- " else ""
      } else {
        if (est < 0) " - " else " + "
      }

      body_txt <- paste0(.la_round_num(abs(est), digits), " * ", .la_display_name(nm))
      parts <- c(parts, paste0(sign_txt, body_txt))
    }
  }

  eq <- paste(parts, collapse = "")
  eq <- sub("^\\+\\s*", "", eq)
  paste0("LA = ", eq)
}

#' @keywords internal
#' @noRd
.la_build_nonlinear_equation <- function(model, digits = 4) {
  rhs <- paste(deparse(stats::formula(model)[[3L]]), collapse = " ")
  coef_vec <- stats::coef(model)

  for (nm in names(coef_vec)[order(nchar(names(coef_vec)), decreasing = TRUE)]) {
    rhs <- gsub(
      pattern = paste0("\\b", nm, "\\b"),
      replacement = .la_round_num(coef_vec[[nm]], digits),
      x = rhs,
      perl = TRUE
    )
  }

  rhs <- .la_display_name(rhs)
  rhs <- gsub("\\*", " * ", rhs)
  rhs <- gsub("\\s+", " ", rhs)

  paste0("LA = ", rhs)
}

#' @keywords internal
#' @noRd
.la_build_mixed_equation <- function(model, digits = 4) {
  coef_vec <- lme4::fixef(model)
  coef_vec <- coef_vec[!is.na(coef_vec)]

  if (length(coef_vec) == 0) {
    return(NA_character_)
  }

  parts <- character(0)

  if ("(Intercept)" %in% names(coef_vec)) {
    parts <- c(parts, .la_round_num(coef_vec["(Intercept)"], digits))
    coef_vec <- coef_vec[setdiff(names(coef_vec), "(Intercept)")]
  }

  if (length(coef_vec) > 0) {
    for (nm in names(coef_vec)) {
      est <- as.numeric(coef_vec[[nm]])
      sign_txt <- if (length(parts) == 0) {
        if (est < 0) "- " else ""
      } else {
        if (est < 0) " - " else " + "
      }

      body_txt <- paste0(.la_round_num(abs(est), digits), " * ", .la_display_name(nm))
      parts <- c(parts, paste0(sign_txt, body_txt))
    }
  }

  eq <- paste(parts, collapse = "")
  eq <- sub("^\\+\\s*", "", eq)
  paste0("LA = ", eq)
}
