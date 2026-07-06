# Ranking functions for leafareaR

#' Calculate absolute bias
#'
#' Internal helper used to derive `ABS_BIAS` from `BIAS`.
#'
#' @param x Numeric vector.
#'
#' @return Numeric vector.
#' @keywords internal
#' @noRd
la_abs_bias <- function(x) {
  ifelse(is.na(x), NA_real_, abs(x))
}

#' Infer model type from model identifier
#'
#' Internal helper used to infer the model family from the `model_id`.
#'
#' @param model_id Character string with model identifier.
#'
#' @return Character string.
#' @keywords internal
#' @noRd
la_infer_model_type <- function(model_id) {
  if (length(model_id) == 0 || is.na(model_id) || model_id == "") {
    return(NA_character_)
  }

  if (grepl("^lmm_", model_id)) return("mixed")
  if (grepl("^(power_|exponential_|allometric_)", model_id)) return("nonlinear")
  if (grepl("^lm_", model_id)) return("linear")

  NA_character_
}

#' Scale a metric for weighted ranking
#'
#' Internal helper used in weighted ranking.
#'
#' @param x Numeric vector.
#' @param decreasing Logical. If `TRUE`, larger values are better.
#'
#' @return Numeric vector in the range 0-1.
#' @keywords internal
#' @noRd
la_scale_metric <- function(x, decreasing = FALSE) {
  x_num <- as.numeric(x)

  if (all(is.na(x_num))) {
    return(rep(NA_real_, length(x_num)))
  }

  rng <- range(x_num, na.rm = TRUE)

  if (isTRUE(all.equal(rng[1], rng[2]))) {
    scaled <- rep(0, length(x_num))
  } else {
    scaled <- (x_num - rng[1]) / (rng[2] - rng[1])
  }

  if (decreasing) {
    scaled <- 1 - scaled
  }

  scaled
}

#' Rank a single metric
#'
#' Internal helper used in rank aggregation.
#'
#' @param x Numeric vector.
#' @param smaller_is_better Logical. If `TRUE`, lower values receive better ranks.
#'
#' @return Numeric vector with ranks.
#' @keywords internal
#' @noRd
la_rank_metric <- function(x, smaller_is_better = TRUE) {
  if (smaller_is_better) {
    rank(x, ties.method = "average", na.last = "keep")
  } else {
    rank(-x, ties.method = "average", na.last = "keep")
  }
}

#' Rank models using a simple metric priority rule
#'
#' Orders models according to a sequence of evaluation criteria.
#'
#' @param metrics_table A data.frame containing model metrics.
#' @param sort_by Character vector with metric names used for ordering.
#' @param ascending Logical vector indicating whether each metric should be
#'   sorted in ascending order.
#'
#' @return A ranked data.frame.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_linear_models(leafarea_sample)
#' met <- la_evaluate_linear_models(fit)
#' la_rank_models(met)
#' @export
la_rank_models <- function(metrics_table,
                           sort_by = c("RMSE", "MAE", "CCC", "R2", "ABS_BIAS"),
                           ascending = c(TRUE, TRUE, FALSE, FALSE, TRUE)) {
  if (!is.data.frame(metrics_table)) {
    stop("'metrics_table' must be a data.frame.", call. = FALSE)
  }

  required_cols <- c("model_id")
  missing_required <- setdiff(required_cols, names(metrics_table))
  if (length(missing_required) > 0) {
    stop(
      paste0(
        "The following required columns are missing from 'metrics_table': ",
        paste(missing_required, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  out <- metrics_table

  if (!"model_type" %in% names(out)) {
    out$model_type <- vapply(out$model_id, la_infer_model_type, character(1))
  } else {
    fill_idx <- is.na(out$model_type) | trimws(as.character(out$model_type)) == ""
    if (any(fill_idx)) {
      out$model_type[fill_idx] <- vapply(out$model_id[fill_idx], la_infer_model_type, character(1))
    }
  }

  if ("BIAS" %in% names(out) && !"ABS_BIAS" %in% names(out)) {
    out$ABS_BIAS <- la_abs_bias(out$BIAS)
  }

  available_sort <- intersect(sort_by, names(out))
  if (length(available_sort) == 0) {
    stop("No ranking metrics from 'sort_by' were found in 'metrics_table'.", call. = FALSE)
  }

  ascending <- ascending[match(available_sort, sort_by)]
  sort_by <- available_sort

  if (length(sort_by) != length(ascending)) {
    stop("'sort_by' and 'ascending' must have the same length.", call. = FALSE)
  }

  ord_args <- Map(function(col, asc) {
    val <- suppressWarnings(as.numeric(out[[col]]))
    if (asc) val else -val
  }, sort_by, ascending)

  ord <- do.call(order, c(ord_args, list(na.last = TRUE)))
  out <- out[ord, , drop = FALSE]
  out$rank_simple <- seq_len(nrow(out))
  rownames(out) <- NULL

  out
}

#' Rank models using a weighted score
#'
#' Computes a weighted score from selected metrics after min-max scaling.
#'
#' @param metrics_table A data.frame containing model metrics.
#' @param weights Named list of metric weights.
#'
#' @return A ranked data.frame.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_linear_models(leafarea_sample)
#' met <- la_evaluate_linear_models(fit)
#' la_rank_models_weighted(met)
#' @export
la_rank_models_weighted <- function(metrics_table,
                                    weights = list(
                                      RMSE = 0.30,
                                      MAE = 0.20,
                                      CCC = 0.20,
                                      R2 = 0.15,
                                      ABS_BIAS = 0.10,
                                      d = 0.05
                                    )) {
  if (!is.data.frame(metrics_table)) {
    stop("'metrics_table' must be a data.frame.", call. = FALSE)
  }

  out <- metrics_table

  if (!"model_type" %in% names(out) && "model_id" %in% names(out)) {
    out$model_type <- vapply(out$model_id, la_infer_model_type, character(1))
  }

  if ("BIAS" %in% names(out) && !"ABS_BIAS" %in% names(out)) {
    out$ABS_BIAS <- la_abs_bias(out$BIAS)
  }

  metric_names <- intersect(names(weights), names(out))
  if (length(metric_names) == 0) {
    stop("No weighted ranking metrics were found in 'metrics_table'.", call. = FALSE)
  }

  score_components <- list()

  for (metric in metric_names) {
    decreasing <- metric %in% c("R2", "r", "d", "CCC", "NSE")
    score_components[[metric]] <- la_scale_metric(out[[metric]], decreasing = decreasing)
  }

  score_df <- as.data.frame(score_components)
  weight_vector <- unlist(weights[metric_names])
  weight_vector <- weight_vector / sum(weight_vector)

  out$score_weighted <- as.numeric(as.matrix(score_df) %*% weight_vector)
  out <- out[order(out$score_weighted, na.last = TRUE), , drop = FALSE]
  out$rank_weighted <- seq_len(nrow(out))
  rownames(out) <- NULL

  out
}

#' Rank models by average metric positions
#'
#' Computes metric-wise ranks and aggregates them using the mean rank.
#'
#' @param metrics_table A data.frame containing model metrics.
#'
#' @return A ranked data.frame.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_linear_models(leafarea_sample)
#' met <- la_evaluate_linear_models(fit)
#' la_rank_models_by_metrics(met)
#' @export
la_rank_models_by_metrics <- function(metrics_table) {
  if (!is.data.frame(metrics_table)) {
    stop("'metrics_table' must be a data.frame.", call. = FALSE)
  }

  out <- metrics_table

  if (!"model_type" %in% names(out) && "model_id" %in% names(out)) {
    out$model_type <- vapply(out$model_id, la_infer_model_type, character(1))
  }

  if ("BIAS" %in% names(out) && !"ABS_BIAS" %in% names(out)) {
    out$ABS_BIAS <- la_abs_bias(out$BIAS)
  }

  metric_rules <- list(
    RMSE = TRUE,
    MAE = TRUE,
    MSE = TRUE,
    MAPE = TRUE,
    ABS_BIAS = TRUE,
    AIC = TRUE,
    BIC = TRUE,
    R2 = FALSE,
    r = FALSE,
    d = FALSE,
    CCC = FALSE,
    NSE = FALSE
  )

  available_metrics <- intersect(names(metric_rules), names(out))
  if (length(available_metrics) == 0) {
    stop("No supported ranking metrics were found in 'metrics_table'.", call. = FALSE)
  }

  for (metric in available_metrics) {
    smaller_is_better <- metric_rules[[metric]]
    out[[paste0("rank_", metric)]] <- la_rank_metric(
      out[[metric]],
      smaller_is_better = smaller_is_better
    )
  }

  rank_cols <- grep("^rank_", names(out), value = TRUE)
  out$mean_rank <- rowMeans(out[, rank_cols, drop = FALSE], na.rm = TRUE)
  out <- out[order(out$mean_rank, na.last = TRUE), , drop = FALSE]
  out$rank_mean <- seq_len(nrow(out))
  rownames(out) <- NULL

  out
}

#' Select the top models from a ranking table
#'
#' Returns the first `n` rows from a ranked table.
#'
#' @param ranking_table A ranked data.frame.
#' @param n Number of rows to return.
#' @param rank_column Column used to order the rows.
#'
#' @return A data.frame.
#'
#' @examples
#' data(leafarea_sample)
#' fit <- la_fit_linear_models(leafarea_sample)
#' met <- la_evaluate_linear_models(fit)
#' ranked <- la_rank_models(met)
#' la_top_models(ranked, n = 3)
#' @export
la_top_models <- function(ranking_table,
                          n = 5,
                          rank_column = c("rank_simple", "rank_weighted", "rank_mean")) {
  if (!is.data.frame(ranking_table)) {
    stop("'ranking_table' must be a data.frame.", call. = FALSE)
  }

  rank_column <- match.arg(rank_column)

  if (!rank_column %in% names(ranking_table)) {
    stop(
      paste0("Column '", rank_column, "' was not found in 'ranking_table'."),
      call. = FALSE
    )
  }

  out <- ranking_table[order(ranking_table[[rank_column]], na.last = TRUE), , drop = FALSE]
  out <- utils::head(out, n)
  rownames(out) <- NULL
  out
}
