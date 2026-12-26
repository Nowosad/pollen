#' Growing degree day calculation types
#'
#' Each row describes one calculation accepted by \code{\link{gdd}()}.
#'
#' @format A data frame with seven character columns.
#' \describe{
#'   \item{type}{Short code for the calculation.}
#'   \item{alias}{Descriptive name accepted in place of the code.}
#'   \item{method}{How daily temperature is estimated.}
#'   \item{upper_cutoff}{Upper threshold rule. Only \code{"none"} omits the upper threshold.}
#'   \item{description}{How the calculation treats temperature thresholds.}
#'   \item{reference}{Citation key in the package bibliography, or \code{NA} for a package-specific rule.}
#'   \item{reference_case}{Corresponding method in the cited paper.}
#' }
#'
#' @details
#' Each calculation type combines a \code{method} for estimating daily heat
#' accumulation and an \code{upper_cutoff} for handling the upper temperature threshold.
#'
#' The \code{"extrema"} method adjusts the daily minimum and maximum
#' temperatures before averaging them (McMaster and Wilhelm, 1997).
#'
#' The \code{upper_cutoff} determines how the upper threshold is applied.
#' \describe{
#'   \item{\code{"none"}}{No upper threshold is applied.}
#'   \item{\code{"cap"}}{Each temperature above the upper threshold is
#'     set to that threshold before averaging.}
#'   \item{\code{"exclude_day"}}{No heat is accumulated for the entire day
#'     if the daily maximum exceeds the upper threshold.}
#' }
#'
#' @examples
#' gdd_types
#' subset(gdd_types, upper_cutoff == "none")
#'
#' @export
gdd_types <- dplyr::tribble(
  ~type, ~alias, ~method, ~upper_cutoff, ~description, ~reference, ~reference_case,

  "B", "extrema", "extrema", "none",
  "Raise both daily extrema to at least the base temperature before averaging.",
  "mcmasterGrowingDegreedaysOne1997", "Method 2",

  "C", "extrema_capped", "extrema", "cap",
  "Limit both daily extrema to the lower and upper thresholds before averaging.",
  "mcmasterGrowingDegreedaysOne1997", "Method 2 with upper threshold",

  "D", "extrema_exclude_day", "extrema", "exclude_day",
  "Use type B but add no heat on days when the maximum exceeds the upper threshold.",
  NA_character_, NA_character_
)
