#' Display labels for leaf variables
#'
#' Returns a table of internal variable names and user-friendly labels used
#' throughout the package interface.
#'
#' @return A data.frame with internal names and display labels.
#' @export
la_feature_labels <- function() {
  data.frame(
    variable = c(
      "L", "W", "LA",
      "LW", "L2", "W2", "L3", "W3",
      "L_plus_W", "L2_plus_W2",
      "sqrt_L", "sqrt_W",
      "log_L", "log_W",
      "inv_L", "inv_W",
      "L_div_W", "W_div_L"
    ),
    label = c(
      "L", "W", "LA",
      "L \u00D7 W", "L\u00B2", "W\u00B2", "L\u00B3", "W\u00B3",
      "L + W", "L\u00B2 + W\u00B2",
      "\u221AL", "\u221AW",
      "log(L)", "log(W)",
      "1/L", "1/W",
      "L / W", "W / L"
    ),
    stringsAsFactors = FALSE
  )
}

#' Display labels for leaf variables
#'
#' Returns user-friendly labels as either a named character vector or a plain
#' character vector.
#'
#' @param named Logical. If `TRUE`, returns a named vector where names are the
#'   internal variable names and values are display labels.
#'
#' @return A character vector.
#' @export
la_feature_display_names <- function(named = FALSE) {
  lbl <- la_feature_labels()

  if (isTRUE(named)) {
    out <- lbl$label
    names(out) <- lbl$variable
    return(out)
  }

  lbl$label
}
