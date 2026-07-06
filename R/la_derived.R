# Derived variables for leaf area modeling
# Package: leafareaR

#' Create derived leaf parameters
#'
#' Generates derived variables from leaf length (`L`) and leaf width (`W`) to
#' support leaf area (`LA`) modeling.
#'
#' @param data A data.frame containing at least `L` and `W`.
#' @param variables Character vector with the derived variables to create.
#'   Use `"all"` to create all available derived variables.
#' @param keep_original Logical. If `TRUE`, keeps original columns in the output.
#'
#' @return A data.frame with derived variables added.
#'
#' @examples
#' data(leafarea_sample)
#' head(la_create_derived(leafarea_sample, variables = c("LW", "L2", "W2")))
#' @export
la_create_derived <- function(data, variables = "all", keep_original = TRUE) {
  if (missing(data) || is.null(data)) {
    stop("'data' must be provided.", call. = FALSE)
  }

  if (!is.data.frame(data)) {
    stop("'data' must be a data.frame.", call. = FALSE)
  }

  required_cols <- c("L", "W")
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

  if (!is.numeric(data$L) || !is.numeric(data$W)) {
    stop("Columns 'L' and 'W' must be numeric.", call. = FALSE)
  }

  available_vars <- la_list_derived()

  if (length(variables) == 1 && identical(variables, "all")) {
    variables <- available_vars
  }

  invalid_vars <- setdiff(variables, available_vars)
  if (length(invalid_vars) > 0) {
    stop(
      paste0(
        "Invalid derived variable(s): ",
        paste(invalid_vars, collapse = ", "),
        ". Available options are: ",
        paste(available_vars, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }

  derived <- data.frame(row.names = seq_len(nrow(data)))

  if ("LW" %in% variables) derived$LW <- data$L * data$W
  if ("L2" %in% variables) derived$L2 <- data$L^2
  if ("W2" %in% variables) derived$W2 <- data$W^2
  if ("L3" %in% variables) derived$L3 <- data$L^3
  if ("W3" %in% variables) derived$W3 <- data$W^3
  if ("L_plus_W" %in% variables) derived$L_plus_W <- data$L + data$W
  if ("L2_plus_W2" %in% variables) derived$L2_plus_W2 <- (data$L^2) + (data$W^2)
  if ("sqrt_L" %in% variables) derived$sqrt_L <- sqrt(data$L)
  if ("sqrt_W" %in% variables) derived$sqrt_W <- sqrt(data$W)
  if ("log_L" %in% variables) derived$log_L <- log(data$L)
  if ("log_W" %in% variables) derived$log_W <- log(data$W)
  if ("inv_L" %in% variables) derived$inv_L <- 1 / data$L
  if ("inv_W" %in% variables) derived$inv_W <- 1 / data$W
  if ("L_div_W" %in% variables) derived$L_div_W <- data$L / data$W
  if ("W_div_L" %in% variables) derived$W_div_L <- data$W / data$L

  if (isTRUE(keep_original)) {
    return(cbind(data, derived))
  }

  derived
}

#' List available derived variables
#'
#' Returns the default derived variables available in `leafareaR`.
#'
#' @return A character vector.
#'
#' @examples
#' la_list_derived()
#' @export
la_list_derived <- function() {
  c(
    "LW",
    "L2",
    "W2",
    "L3",
    "W3",
    "L_plus_W",
    "L2_plus_W2",
    "sqrt_L",
    "sqrt_W",
    "log_L",
    "log_W",
    "inv_L",
    "inv_W",
    "L_div_W",
    "W_div_L"
  )
}