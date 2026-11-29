#' Example data for `forest_grid()`
#'
#' A small long-format data set containing two outcomes and four row groups.
#' The last row in each outcome is a reference group without a confidence
#' interval.
#'
#' @format A data frame with 8 rows and 5 variables:
#' \describe{
#'   \item{rowname}{Row label.}
#'   \item{facet}{Outcome/panel name.}
#'   \item{estimate}{Point estimate.}
#'   \item{lower}{Lower confidence limit.}
#'   \item{upper}{Upper confidence limit.}
#' }
#' @source Synthetic example data supplied with ggforestgrid.
#' @name example_forest_data
#' @docType data
#' @keywords datasets
NULL

#' Default row colours used by the examples
#'
#' @format A named character vector of hexadecimal colours.
#' @name example_forest_colors
#' @docType data
#' @keywords datasets
NULL
