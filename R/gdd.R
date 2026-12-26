#' Growing Degree Days Function
#'
#' This function calculates growing degree days (GDD) using the average of the daily maximum
#' and minimum temperatures, a base temperature and a maximum base temperature
#'
#' @param tmax daily maximum temperature
#' @param tmin daily minimum temperature
#' @param tbase base temperature
#' @param tbase_max maximum base temperature
#' @param type A code or alias from \code{\link{gdd_types}}.
#'   Type \code{"B"} raises both temperatures to at least \code{tbase}.
#'   Type \code{"C"} (the default) also caps both at \code{tbase_max}.
#'   Type \code{"D"} uses B but contributes zero on days when the maximum
#'   exceeds \code{tbase_max}.
#'
#' @return a numeric vector with GDD values
#'
#' @references Baskerville, G., & Emin, P. (1969). Rapid Estimation of Heat Accumulation from Maximum and Minimum Temperatures. Ecology, 50(3), 514-517. doi:10.2307/1933912
#' @references McMaster, G. S., & Wilhelm, W. W. (1997). Growing degree-days: one equation, two interpretations. Agricultural and Forest Meteorology, 87, 291-300. doi:10.1016/S0168-1923(97)00027-0
#'
#' @export
#' 
#' @seealso [base_temp()] for determining a base temperature
#'
#' @examples
#' set.seed(25)
#' df <- data.frame(tmax = runif(100, 6, 10), tmin = runif(100, 4, 6))
#'
#' gdd(tmax = df$tmax, tmin = df$tmin, tbase = 5, tbase_max = 30)
#'
#'
gdd <- function(tmax, tmin, tbase, tbase_max, type = "C") {
  
  if (length(type) != 1L || is.na(type)) {
    stop("Supply a single GDD type or alias.", call. = FALSE)
  }
  if (type == "A") type <- "B"
  upper_cutoff <- gdd_types$upper_cutoff[gdd_types$type == type | gdd_types$alias == type]
  if (!length(upper_cutoff)) stop("Unknown GDD type. See gdd_types.", call. = FALSE)
  
  if (length(tmax) != length(tmin)) stop("tmax and tmin must have the same length.")
  valid_lengths <- c(1L, length(tmax))
  if (!length(tbase) %in% valid_lengths) {
    stop("tbase must have length 1 or the same length as tmax.")
  }
  if (upper_cutoff != "none" && !length(tbase_max) %in% valid_lengths) {
    stop("tbase_max must have length 1 or the same length as tmax.")
  }
  if (any(tmax < tmin, na.rm = TRUE)) stop("tmax cannot be lower than tmin.")
  if (upper_cutoff != "none" && any(tbase_max < tbase, na.rm = TRUE)) {
    stop("tbase_max cannot be lower than tbase.")
  }
  
  tmax <- adjust_for_tbase(tmax, tbase)
  tmin <- adjust_for_tbase(tmin, tbase)

  if (upper_cutoff == "cap") {
    tmax <- adjust_for_tbase_max(tmax, tbase_max)
    tmin <- adjust_for_tbase_max(tmin, tbase_max)
  }
  
  if (upper_cutoff == "exclude_day") {
    gdd_temp <- ifelse(tmax > tbase_max, yes = 0, no = (tmax + tmin) / 2 - tbase)
  } else {
    gdd_temp <- (tmax + tmin) / 2 - tbase
  }

  return(cumsum(gdd_temp))
}

adjust_for_tbase <- function(x, tbase) {
  ifelse(test = x < tbase, yes = tbase, no = x)
}

adjust_for_tbase_max <- function(x, tbase_max) {
  ifelse(test = x > tbase_max, yes = tbase_max, no = x)
}
