#' A Outliers Replacer Function
#'
#' This function finds outliers in pollen time-series and replaces them with background values
#' @param value pollen concentration values
#' @param date unique dates of class \code{Date} or character strings in YYYY-MM-DD format
#' @param threshold a number indicating how many times outlying value needs to be larger than the background to be replaced (default is 5)
#' @param sum_percent divisor for the observed annual sum (100 gives a 1\% cutoff)
#' @param na.rm If \code{FALSE} (the default), years with missing concentrations
#'   are left unchanged. If \code{TRUE}, missing concentrations are omitted
#'   from the annual sum. All four neighbouring days must still have observations.
#'
#' @return a new data.frame object with replaced outliers
#' @importFrom lubridate year
#' @importFrom purrr %>% map_df
#' @importFrom dplyr lead lag
#'
#' @references  Kasprzyk, I. and A. Walanus.: 2014. Gamma, Gaussian and Logistic Distribution Models for Airborne Pollen Grains and Fungal Spore Season Dynamics, Aerobiologia 30(4), 369-83.
#'
#' @export
#'
#' @examples
#'
#' data(pollen_count)
#' df <- subset(pollen_count, site=='Shire')
#' new_df <- outliers_replacer(df$birch, df$date)
#' identical(df, new_df)
#' 
#' library('purrr')
#' new_pollen_count <- pollen_count %>% split(., .$site) %>%
#'        map_df(~outliers_replacer(value=.$hazel, date=.$date, threshold=4))
#'

outliers_replacer <- function(value, date, threshold = 5, sum_percent = 100, na.rm = FALSE) {
        days <- if (is.character(date)) as.Date(date, format = "%Y-%m-%d") else date
        check_pollen_data(value, days)
        if (!is.Date(days)) stop("date must contain Date values or YYYY-MM-DD strings.")
        if (anyDuplicated(days)) stop("Supply only one observation per date.")
        if (!is.numeric(threshold) || length(threshold) != 1L ||
            !is.finite(threshold) || threshold < 1) {
                stop("threshold must be a single finite number >= 1.")
        }
        if (!is.numeric(sum_percent) || length(sum_percent) != 1L ||
            !is.finite(sum_percent) || sum_percent <= 0) {
                stop("sum_percent must be a single positive finite number.")
        }
        if (!length(value)) return(data.frame(value = value, date = date))
        df <- data.frame(value = value, date = days) %>%
                split(., year(.[["date"]])) %>%
                map_df(outliers_replacer_single_year, threshold = threshold,
                       sum_percent = sum_percent, na.rm = na.rm)
        data.frame(value = df$value[match(days, df$date)], date = date)
}

outliers_replacer_single_year <- function(x, threshold, sum_percent, na.rm) {
  x <- x[order(x$date), ]
  value <- x$value
  background <- (lag(value, 2) + lead(value, 2)) / 6 +
                (lag(value, 1) + lead(value, 1)) / 3
  indx <- which(has_exceeded(value, sum(value, na.rm = na.rm) / sum_percent) &
                has_exceeded(value, threshold * background))
  indx <- indx[x$date[indx + 2] - x$date[indx - 2] == 4]
  x$value[indx] <- background[indx]
  return(x)
}
