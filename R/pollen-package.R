#' @keywords internal
"_PACKAGE"

## quiets concerns of R CMD check re: the .'s that appear in pipelines
if (getRversion() >= "2.15.1") utils::globalVariables(c("."))

check_pollen_data <- function(value, date) {
  if (!is.numeric(value)) stop("value must be numeric.")
  if (length(value) != length(date)) stop("value and date must have the same length.")
  if (anyNA(date)) stop("date cannot contain missing values.")
}

has_reached <- function(x, threshold) {
  x >= threshold * (1 - 8 * .Machine$double.eps)
}

has_exceeded <- function(x, threshold) {
  x > threshold * (1 + 8 * .Machine$double.eps)
}
