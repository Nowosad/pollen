#' Pollen season methods
#'
#' Each row describes one method accepted by \code{\link{pollen_season}()}.
#'
#' @format A data frame with eight columns.
#' \describe{
#'   \item{method}{Method name passed to \code{pollen_season()}.}
#'   \item{basis}{Thresholds are \code{"relative"} to the annual pollen sum
#'     or \code{"absolute"} values independent of that sum.}
#'   \item{start_type, end_type}{Criterion used for each season limit.}
#'   \item{requires_threshold}{Logical indicating whether the user must supply
#'     the \code{threshold} argument.}
#'   \item{start_rule, end_rule}{Rules for selecting the first and last days of the season.}
#'   \item{reference}{Citation key in the package bibliography.}
#' }
#'
#' @details
#' A \code{"daily"} criterion uses a single day's concentration.
#' A \code{"cumulative"} criterion uses the sum from the start of the calendar year.
#' A \code{"combined"} criterion requires several conditions to hold.
#' All percentages refer to the sum of the supplied concentrations within each calendar year.
#' Driessen defines only the start, so both end columns are \code{NA}.
#'
#' @examples
#' pollen_season_methods
#' subset(pollen_season_methods, !requires_threshold)$method
#'
#' @export
pollen_season_methods <- dplyr::tribble(
  ~method, ~basis, ~start_type, ~end_type, ~requires_threshold,
  ~start_rule, ~end_rule, ~reference,

  "90", "relative", "cumulative", "cumulative", FALSE,
  "First day with cumulative share >= 5%.",
  "First day with cumulative share >= 95%.",
  "nilssonTreePollenSpectra1981",

  "95", "relative", "cumulative", "cumulative", FALSE,
  "First day with cumulative share >= 2.5%.",
  "First day with cumulative share >= 97.5%.",
  "goldbergAirbornePollenRecords1988",

  "98", "relative", "cumulative", "cumulative", FALSE,
  "First day with cumulative share >= 1%.",
  "First day with cumulative share >= 99%.",
  "galanComparativeAnalysisDaily1995",

  "Mesa", "absolute", "daily", "daily", FALSE,
  "First day with concentration >= 30 grains/m3.",
  "Last day with concentration >= 30 grains/m3.",
  "sanchezmesaCharacteristicsGrassPollen2003",

  "Jager", "relative", "combined", "cumulative", FALSE,
  "First day with daily share > 1% followed by a positive day within 7 days.",
  "First day with cumulative share >= 95%.",
  "jagerTrendsAirborneTree1996",

  "Lejoly", "relative", "combined", "combined", FALSE,
  "First day with cumulative share >= 5% and daily share >= 1%.",
  "Last day with daily share > 1% and trailing 3-day sum >= 3%.",
  "lejoly-gabrielComparisonAirbornePollen1983",

  "Driessen", "absolute", "cumulative", NA_character_, TRUE,
  "First day with cumulative sum >= the supplied threshold.",
  NA_character_,
  "driessenPredictionStartGrass1990"
)
