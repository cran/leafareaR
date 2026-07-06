# Internal candidate-model generators for leafareaR

#' @keywords internal
#' @noRd
.la_predictor_labels <- function() {
  out <- c(L = "L", W = "W")
  if (exists("la_feature_display_names", mode = "function")) {
    tmp <- tryCatch(la_feature_display_names(named = TRUE), error = function(e) NULL)
    if (!is.null(tmp)) {
      out[names(tmp)] <- unname(tmp)
    }
  }
  out
}

#' @keywords internal
#' @noRd
.la_predictor_label <- function(x) {
  lbl <- .la_predictor_labels()
  if (x %in% names(lbl)) lbl[[x]] else x
}

#' @keywords internal
#' @noRd
.la_make_combo_id <- function(prefix, subtype, predictors) {
  paste(c(prefix, subtype, predictors), collapse = "__")
}

#' @keywords internal
#' @noRd
.la_combo_label <- function(prefix, subtype, predictors) {
  fam <- switch(
    prefix,
    lm = "Linear",
    lmm = "Mixed",
    nl = "Nonlinear",
    prefix
  )

  sublbl <- switch(
    subtype,
    simple = "Simple",
    no_intercept = "No intercept",
    multiple = "Multiple",
    quadratic = "Quadratic",
    cubic = "Cubic",
    random_slope = "Random slope",
    power = "Power",
    exponential = "Exponential",
    allometric = "Allometric",
    subtype
  )

  pred_lbl <- vapply(predictors, .la_predictor_label, character(1))
  paste0(fam, " - ", sublbl, ": ", paste(pred_lbl, collapse = " + "))
}

#' @keywords internal
#' @noRd
.la_generate_multiple_combinations <- function(predictors, max_size = 3, max_models = 20) {
  predictors <- unique(as.character(predictors))
  out <- list()
  count <- 0L

  if (length(predictors) < 2) {
    return(out)
  }

  for (k in 2:min(max_size, length(predictors))) {
    cmbs <- utils::combn(predictors, k, simplify = FALSE)
    for (cmb in cmbs) {
      count <- count + 1L
      if (count > max_models) {
        return(out)
      }
      out[[length(out) + 1L]] <- cmb
    }
  }

  out
}

#' @keywords internal
#' @noRd
la_generate_linear_candidates <- function(predictors,
                                          subtypes = c("simple", "multiple", "quadratic"),
                                          max_multiple_size = 3,
                                          max_multiple_models = 20) {
  predictors <- unique(as.character(predictors))
  if (length(predictors) == 0) {
    return(list(formulas = list(), metadata = data.frame()))
  }

  formulas <- list()
  meta <- list()

  add_candidate <- function(id, form, label, subtype) {
    formulas[[id]] <<- form
    meta[[length(meta) + 1L]] <<- data.frame(
      model_id = id,
      model_label = label,
      model_form = subtype,
      model_type = "linear",
      stringsAsFactors = FALSE
    )
  }

  if ("simple" %in% subtypes) {
    for (pred in predictors) {
      id <- .la_make_combo_id("lm", "simple", pred)
      fm <- stats::as.formula(paste0("LA ~ ", pred))
      add_candidate(id, fm, .la_combo_label("lm", "simple", pred), "simple")
    }
  }

  if ("no_intercept" %in% subtypes) {
    for (pred in predictors) {
      id <- .la_make_combo_id("lm", "no_intercept", pred)
      fm <- stats::as.formula(paste0("LA ~ 0 + ", pred))
      add_candidate(id, fm, .la_combo_label("lm", "no_intercept", pred), "no_intercept")
    }
  }

  if ("multiple" %in% subtypes) {
    cmbs <- .la_generate_multiple_combinations(
      predictors = predictors,
      max_size = max_multiple_size,
      max_models = max_multiple_models
    )
    for (cmb in cmbs) {
      id <- .la_make_combo_id("lm", "multiple", cmb)
      rhs <- paste(cmb, collapse = " + ")
      fm <- stats::as.formula(paste0("LA ~ ", rhs))
      add_candidate(id, fm, .la_combo_label("lm", "multiple", cmb), "multiple")
    }
  }

  if ("quadratic" %in% subtypes) {
    for (pred in predictors) {
      id <- .la_make_combo_id("lm", "quadratic", pred)
      fm <- stats::as.formula(paste0("LA ~ ", pred, " + I(", pred, "^2)"))
      add_candidate(id, fm, .la_combo_label("lm", "quadratic", pred), "quadratic")
    }
  }

  if ("cubic" %in% subtypes) {
    for (pred in predictors) {
      id <- .la_make_combo_id("lm", "cubic", pred)
      fm <- stats::as.formula(
        paste0("LA ~ ", pred, " + I(", pred, "^2) + I(", pred, "^3)")
      )
      add_candidate(id, fm, .la_combo_label("lm", "cubic", pred), "cubic")
    }
  }

  meta_df <- if (length(meta) > 0) do.call(rbind, meta) else data.frame()
  list(formulas = formulas, metadata = meta_df)
}

#' @keywords internal
#' @noRd
la_generate_mixed_candidates <- function(predictors,
                                         group_var,
                                         subtypes = c("simple", "multiple", "quadratic"),
                                         max_multiple_size = 3,
                                         max_multiple_models = 20) {
  predictors <- unique(as.character(predictors))
  if (length(predictors) == 0) {
    return(list(formulas = list(), metadata = data.frame()))
  }

  formulas <- list()
  meta <- list()

  add_candidate <- function(id, form, label, subtype) {
    formulas[[id]] <<- form
    meta[[length(meta) + 1L]] <<- data.frame(
      model_id = id,
      model_label = label,
      model_form = subtype,
      model_type = "mixed",
      stringsAsFactors = FALSE
    )
  }

  if ("simple" %in% subtypes) {
    for (pred in predictors) {
      id <- .la_make_combo_id("lmm", "simple", pred)
      fm <- stats::as.formula(paste0("LA ~ ", pred, " + (1 | ", group_var, ")"))
      add_candidate(id, fm, .la_combo_label("lmm", "simple", pred), "simple")
    }
  }

  if ("multiple" %in% subtypes) {
    cmbs <- .la_generate_multiple_combinations(
      predictors = predictors,
      max_size = max_multiple_size,
      max_models = max_multiple_models
    )
    for (cmb in cmbs) {
      id <- .la_make_combo_id("lmm", "multiple", cmb)
      rhs <- paste(cmb, collapse = " + ")
      fm <- stats::as.formula(paste0("LA ~ ", rhs, " + (1 | ", group_var, ")"))
      add_candidate(id, fm, .la_combo_label("lmm", "multiple", cmb), "multiple")
    }
  }

  if ("quadratic" %in% subtypes) {
    for (pred in predictors) {
      id <- .la_make_combo_id("lmm", "quadratic", pred)
      fm <- stats::as.formula(
        paste0("LA ~ ", pred, " + I(", pred, "^2) + (1 | ", group_var, ")")
      )
      add_candidate(id, fm, .la_combo_label("lmm", "quadratic", pred), "quadratic")
    }
  }

  if ("cubic" %in% subtypes) {
    for (pred in predictors) {
      id <- .la_make_combo_id("lmm", "cubic", pred)
      fm <- stats::as.formula(
        paste0("LA ~ ", pred, " + I(", pred, "^2) + I(", pred, "^3) + (1 | ", group_var, ")")
      )
      add_candidate(id, fm, .la_combo_label("lmm", "cubic", pred), "cubic")
    }
  }

  if ("random_slope" %in% subtypes) {
    for (pred in predictors) {
      id <- .la_make_combo_id("lmm", "random_slope", pred)
      fm <- stats::as.formula(
        paste0("LA ~ ", pred, " + (1 + ", pred, " | ", group_var, ")")
      )
      add_candidate(id, fm, .la_combo_label("lmm", "random_slope", pred), "random_slope")
    }
  }

  meta_df <- if (length(meta) > 0) do.call(rbind, meta) else data.frame()
  list(formulas = formulas, metadata = meta_df)
}

#' @keywords internal
#' @noRd
la_generate_nonlinear_candidates <- function(predictors,
                                             subtypes = c("power", "exponential", "allometric"),
                                             max_allometric_models = 10) {
  predictors <- unique(as.character(predictors))
  if (length(predictors) == 0) {
    return(list(specs = list(), metadata = data.frame()))
  }

  specs <- list()
  meta <- list()

  add_spec <- function(id, spec, label, subtype) {
    specs[[id]] <<- spec
    meta[[length(meta) + 1L]] <<- data.frame(
      model_id = id,
      model_label = label,
      model_form = subtype,
      model_type = "nonlinear",
      stringsAsFactors = FALSE
    )
  }

  if ("power" %in% subtypes) {
    for (pred in predictors) {
      id <- .la_make_combo_id("nl", "power", pred)
      spec <- list(
        formula = stats::as.formula(paste0("LA ~ a * ", pred, "^b")),
        start = list(a = 1, b = 1)
      )
      add_spec(id, spec, .la_combo_label("nl", "power", pred), "power")
    }
  }

  if ("exponential" %in% subtypes) {
    for (pred in predictors) {
      id <- .la_make_combo_id("nl", "exponential", pred)
      spec <- list(
        formula = stats::as.formula(paste0("LA ~ a * exp(b * ", pred, ")")),
        start = list(a = 1, b = 0.01)
      )
      add_spec(id, spec, .la_combo_label("nl", "exponential", pred), "exponential")
    }
  }

  if ("allometric" %in% subtypes) {
    cmbs <- .la_generate_multiple_combinations(
      predictors = predictors,
      max_size = 2,
      max_models = max_allometric_models
    )
    for (cmb in cmbs) {
      if (length(cmb) == 2) {
        id <- .la_make_combo_id("nl", "allometric", cmb)
        spec <- list(
          formula = stats::as.formula(paste0("LA ~ a * ", cmb[1], "^b * ", cmb[2], "^c")),
          start = list(a = 1, b = 1, c = 1)
        )
        add_spec(id, spec, .la_combo_label("nl", "allometric", cmb), "allometric")
      }
    }
  }

  meta_df <- if (length(meta) > 0) do.call(rbind, meta) else data.frame()
  list(specs = specs, metadata = meta_df)
}
