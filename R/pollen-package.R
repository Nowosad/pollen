#' @keywords internal
"_PACKAGE"

## quiets concerns of R CMD check re: the .'s that appear in pipelines
if (getRversion() >= "2.15.1") utils::globalVariables(c("."))

check_pollen_data <- function(value, date) {
  if (!is.numeric(value) && !(is.logical(value) && all(is.na(value)))) {
    stop("value must be numeric.")
  }
  if (any(value < 0, na.rm = TRUE) || any(is.infinite(value))) {
    stop("value must contain only finite non-negative concentrations or missing values.")
  }
  if (length(value) != length(date)) stop("value and date must have the same length.")
  if (!is.Date(date)) stop("date must contain Date values.")
  if (any(!is.finite(date)) || any(as.numeric(date) %% 1 != 0)) {
    stop("date must contain valid, whole calendar days.")
  }
  if (anyDuplicated(date)) stop("Supply only one observation per date.")
}

has_reached <- function(x, threshold) {
  x >= threshold * (1 - 8 * .Machine$double.eps)
}

has_exceeded <- function(x, threshold) {
  x > threshold * (1 + 8 * .Machine$double.eps)
}

# Compare the denominator with the size of its terms before cancellation.
is_near_zero <- function(x, scale) {
  isTRUE(abs(x) <= 8 * .Machine$double.eps * scale)
}
