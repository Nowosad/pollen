#' Base temperature estimation types
#'
#' Each row describes one type accepted by \code{\link{base_temp}()}.
#'
#' @format A data frame with six character columns.
#' \describe{
#'   \item{type}{Value passed to the \code{type} argument of \code{base_temp()}.}
#'   \item{statistic}{Statistic used to estimate the base temperature.}
#'   \item{quantity}{Quantity analysed, either \code{"gdd"} or \code{"equivalent_days"}.}
#'   \item{description}{How the base temperature is selected.}
#'   \item{reference}{Citation key for the formula in the package bibliography.}
#'   \item{reference_case}{Corresponding equation in the cited paper.}
#' }
#'
#' @details
#' All four methods use the linear model \code{(tavg - tbase) * d} for each
#' planting, without the daily temperature adjustments used by \code{\link{gdd}()}.
#'
#' \code{sd_day} converts the standard deviation of accumulated GDD to equivalent
#' days by dividing it by \code{mean(tavg) - tbase}.
#' The formula corrects the denominator in Equation 12 of Yang et al. (1995)
#' to minimize the quantity defined in Equation 10.
#' The historical name \code{cv_day} refers to the coefficient of variation
#' of accumulated GDD.
#'
#' @examples
#' base_temp_types
#' subset(base_temp_types, statistic == "standard_deviation")
#'
#' @export
base_temp_types <- dplyr::tribble(
  ~type, ~statistic, ~quantity, ~description, ~reference, ~reference_case,

  "sd_gdd", "standard_deviation", "gdd",
  "Minimize the standard deviation of accumulated GDD.",
  "yangMathematicalFormulaeCalculating1995", "Eq. 9",

  "sd_day", "standard_deviation", "equivalent_days",
  "Minimize the standard deviation of accumulated GDD expressed in equivalent days.",
  "yangMathematicalFormulaeCalculating1995", "Eq. 12 (corrected)",

  "cv_day", "coefficient_of_variation", "gdd",
  "Minimize the coefficient of variation of accumulated GDD.",
  "yangMathematicalFormulaeCalculating1995", "Eq. 15",

  "y_i", "regression_slope", "gdd",
  "Set the regression slope of accumulated GDD on mean temperature to zero.",
  "yangMathematicalFormulaeCalculating1995", "Eq. 17"
)
