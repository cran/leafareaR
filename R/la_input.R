#' Validate and standardize input data for leaf area analysis
#'
#' Checks that the selected leaf length, leaf width, and observed leaf area
#' columns are present and numeric, applies optional cleaning rules, and
#' standardizes their names to `L`, `W`, and `LA` for downstream use in
#' `leafareaR`.
#'
#' @param data A data.frame containing at least the columns `L`, `W`, and `LA`,
#'   or equivalent columns selected through `l_col`, `w_col`, and `la_col`.
#' @param l_col Character. Name of the column containing leaf length.
#' @param w_col Character. Name of the column containing leaf width.
#' @param la_col Character. Name of the column containing observed leaf area.
#' @param remove_na Logical. If `TRUE`, rows with missing values in the selected
#'   columns are removed.
#' @param remove_nonpositive Logical. If `TRUE`, rows with values less than or
#'   equal to zero in the selected columns are removed.
#' @param standardize_names Logical. If `TRUE`, the selected columns are renamed
#'   internally to `L`, `W`, and `LA` in the returned object.
#' @param keep_all_columns Logical. If `TRUE`, keeps all original columns in the
#'   returned data.frame while standardizing the selected measurement columns.
#'
#' @return A validated data.frame ready for descriptive analysis, model fitting,
#'   prediction, and visualization in the `leafareaR` workflow.
#'
#' @examples
#' data(leafarea_sample)
#' validated_data <- la_validate_input(leafarea_sample)
#' head(validated_data)
#'
#' validated_with_groups <- la_validate_input(
#'   data = leafarea_sample,
#'   keep_all_columns = TRUE
#' )
#' head(validated_with_groups)
#' @export
la_validate_input <- function(data,
                              l_col = "L",
                              w_col = "W",
                              la_col = "LA",
                              remove_na = TRUE,
                              remove_nonpositive = TRUE,
                              standardize_names = TRUE,
                              keep_all_columns = FALSE) {
  if (missing(data) || is.null(data)) {
    stop("'data' must be provided.", call. = FALSE)
  }

  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame.", call. = FALSE)
  }

  required_cols <- c(l_col, w_col, la_col)
  missing_cols <- setdiff(required_cols, names(data))

  if (length(missing_cols) > 0) {
    stop(
      paste0(
        "Missing required column(s): ",
        paste(missing_cols, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  selected <- data[, required_cols, drop = FALSE]

  is_num <- vapply(selected, is.numeric, logical(1))
  if (!all(is_num)) {
    bad_cols <- names(selected)[!is_num]
    stop(
      paste0(
        "The following column(s) must be numeric: ",
        paste(bad_cols, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  out <- if (isTRUE(keep_all_columns)) data else selected

  if (remove_na) {
    keep <- stats::complete.cases(selected)
    out <- out[keep, , drop = FALSE]
    selected <- selected[keep, , drop = FALSE]
  }

  if (remove_nonpositive) {
    keep <- selected[[l_col]] > 0 & selected[[w_col]] > 0 & selected[[la_col]] > 0
    out <- out[keep, , drop = FALSE]
    selected <- selected[keep, , drop = FALSE]
  }

  rownames(out) <- NULL

  if (nrow(out) == 0) {
    stop("No valid rows remain after data cleaning.", call. = FALSE)
  }

  if (standardize_names) {
    names(out)[names(out) == l_col] <- "L"
    names(out)[names(out) == w_col] <- "W"
    names(out)[names(out) == la_col] <- "LA"
  }

  out
}

#' Summarize a validated leaf area dataset
#'
#' Produces a concise overview of a validated dataset, including its
#' dimensions, variable names, and summary statistics for `L`, `W`, and `LA`.
#' This function is useful as a quick check before creating derived variables
#' or fitting candidate models.
#'
#' @param data A validated data.frame containing `L`, `W`, and `LA`.
#'
#' @return A list with the number of rows and columns, variable names, and a
#'   summary of the main measurement variables.
#'
#' @examples
#' data(leafarea_sample)
#' validated_data <- la_validate_input(leafarea_sample)
#' overview <- la_input_overview(validated_data)
#' overview$n_rows
#' overview$summary
#' @export
la_input_overview <- function(data) {
  if (missing(data) || is.null(data)) {
    stop("'data' must be provided.", call. = FALSE)
  }

  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame.", call. = FALSE)
  }

  required_cols <- c("L", "W", "LA")
  missing_cols <- setdiff(required_cols, names(data))

  if (length(missing_cols) > 0) {
    stop(
      paste0(
        "'data' must contain the following columns: ",
        paste(required_cols, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  list(
    n_rows = nrow(data),
    n_cols = ncol(data),
    column_names = names(data),
    summary = summary(data[, required_cols, drop = FALSE])
  )
}
