#' Example dataset for leaf area modeling
#'
#' A sample dataset included in `leafareaR` for testing data validation,
#' descriptive statistics, derived variables, plotting, linear models,
#' nonlinear models, mixed models, ranking, and prediction.
#'
#' @format A data.frame with 9999 rows and 6 variables:
#' \describe{
#'   \item{L}{Leaf length.}
#'   \item{W}{Leaf width.}
#'   \item{LA}{Observed leaf area.}
#'   \item{species}{Species identifier.}
#'   \item{block}{Block identifier.}
#'   \item{genotype}{Genotype identifier.}
#' }
#'
#' @usage data(leafarea_sample)
#'
#' @examples
#' data(leafarea_sample)
#' head(leafarea_sample)
"leafarea_sample"
