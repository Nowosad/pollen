#' A Pollen Season Function
#'
#' This function calculates the start and the end of pollen season for each year
#' @param value pollen concentration values
#' @param date unique dates of class \code{Date}, one per observation
#' @param method A method from \code{\link{pollen_season_methods}}.
#' @param threshold a threshold value used for the "Driessen" method
#' @param na.rm If \code{TRUE}, omit missing concentrations within each year.
#'   Calendar gaps are preserved and years with no observations retain missing limits.
#'
#' @return a data.frame with year, start and end (only year and start for "Driessen").
#'   Undetermined limits are returned as missing dates with a warning.
#' @importFrom lubridate year is.Date
#' @importFrom purrr %>% map map_df
#' @importFrom dplyr arrange
#'
#' @references Nilsson S. and Persson S.: 1981, Tree pollen spectra in the Stockholm region (Sweden) 1973-1980, Grana 20, 179-182.
#' @references Goldberg C., Buch H., Moseholm L. and Weeke E.R.: 1988, Airborne pollen records in Denmark, 1977-1986, Grana 27, 209-217.
#' @references Andersen T.B.: 1991, A model to predict the beginning of the pollen season, Grana 30, 269-275.
#' @references Galan C., Emberlin J., Dominguez E., Bryant R.H. and Villamandos F.: 1995, A comparative analysis of daily variations in the Gramineae pollen counts at Cordoba, Spain and London, UK, Grana 34, 189-198.
#' @references Sanchez-Mesa J.A., Smith M., Emberlin J., Allitt U., Caulton E. and Galan C.: 2003, Characteristics of grass pollen seasons in areas of southern Spain and the United Kingdom, Aerobiologia 19, 243-250.
#' @references Jager S., Nilsson S., Berggren B., Pessi A.M., Helander M. and Ramfjord H.: 1996, Trends of some airborne tree pollen in the Nordic countries and Austria, 1980-1993. A comparison between Stockholm, Trondheim, Turku and Vienna, Grana 35, 171-178.
#' @references Lejoly-Gabriel and Leuschner: 1983, Comparison of air-borne pollen at Louvain-la-Neuve (Belgium) and Basel (Switzerland) during 1979 and 1980, Grana 22, 59-64.
#' @references Driessen M. N. B. M., Van Herpen R. M. A. and Smithuis, L. O. M. J.: 1990, Prediction of the start of the grass pollen season for the southern part of the Netherlands, Grana, 29(1), 79-86.
#'
#' @export
#'
#' @examples
#'
#' data(pollen_count)
#' df <- subset(pollen_count, site=='Oz')
#' pollen_season(value=df$birch, date=df$date, method="95")
#'
#' df2 <- subset(pollen_count, site=='Atlantis')
#' pollen_season(value=df2$alder, date=df2$date, method="95")
#'
#' library('purrr')
#' pollen_count %>% split(., .$site) %>%
#'                  map_df(~pollen_season(value=.$hazel, date=.$date, method="95"), .id="site")
#'

pollen_season <- function(value, date, method, threshold = NULL, na.rm = FALSE) {
        check_pollen_data(value, date)
        if (!is.Date(date)) stop("date must contain Date values.")
        if (!is.character(method) || length(method) != 1L || !method %in% pollen_season_methods$method) {
                stop("Unknown pollen season method. See pollen_season_methods.", call. = FALSE)
        }
        if (method == "Driessen" && (!is.numeric(threshold) || length(threshold) != 1L ||
                                    !is.finite(threshold) || threshold <= 0)) {
                stop("Driessen requires a positive threshold.")
        }
        if (!length(value)) {
                df <- data.frame(year = numeric(), start = date)
                if (method != "Driessen") df$end <- date
                return(df)
        }
        df <- data.frame(value = value, date = date) %>%
                split(., year(.[["date"]])) %>%
                map(~arrange(., date)) %>%
                map(~pollen_season_single_year(., value = "value", date = "date", method = method,
                                               threshold = threshold, na.rm = na.rm)) %>%
                map_df(rbind)
        if (anyNA(df)) {
                missing_years <- df$year[rowSums(is.na(df)) > 0]
                warning("Could not determine pollen season limits for ",
                        paste(missing_years, collapse = ", "), ".", call. = FALSE)
        }
        return(df)
}

pollen_season_start <- function(method, value, date, threshold=NULL) {
  if (method == "90") {
    indx <- match(TRUE, has_reached(100 * cumsum(value) / sum(value), 5))
  } else if (method == "95") {
    indx <- match(TRUE, has_reached(100 * cumsum(value) / sum(value), 2.5))
  } else if (method == "98") {
    indx <- match(TRUE, has_reached(100 * cumsum(value) / sum(value), 1))
  } else if (method == "Mesa") {
    threshold <- 30
    indx <- match(TRUE, has_reached(value, threshold) | is.na(value))
    if (is.na(value[indx])) indx <- NA_integer_
  } else if (method == "Jager") {
    positive <- which(value > 0)
    gap <- c(diff(as.numeric(date[positive])), Inf)
    indx <- positive[match(TRUE, has_exceeded(value[positive], sum(value) / 100) & gap <= 7)]
  } else if (method == "Lejoly") {
    indx <- match(TRUE, has_reached(100 * cumsum(value) / sum(value), 5) & has_reached(value, sum(value) / 100))
  } else if (method == "Driessen") {
    indx <- match(TRUE, has_reached(cumsum(value), threshold))
  }
  date[indx]
}

pollen_season_end <- function(method, value, date, threshold=NULL) {
  if (method == "90" | method == "Jager") {
    indx <- match(TRUE, has_reached(100 * cumsum(value) / sum(value), 95))
  } else if (method == "95") {
    indx <- match(TRUE, has_reached(100 * cumsum(value) / sum(value), 97.5))
  } else if (method == "98") {
    indx <- match(TRUE, has_reached(100 * cumsum(value) / sum(value), 99))
  } else if (method == "Mesa") {
    threshold <- 30
    above_threshold <- which(has_reached(value, threshold) | is.na(value))
    indx <- rev(above_threshold)[1]
    if (is.na(value[indx])) indx <- NA_integer_
  } else if (method == "Lejoly") {
    trailing <- value + value[match(date - 1, date)] + value[match(date - 2, date)]
    above_threshold <- which(has_exceeded(value, sum(value) / 100) & has_reached(trailing, sum(value) * 3 / 100))
    indx <- rev(above_threshold)[1]
  } else if (method == "Driessen") {
    indx <- NULL
  }
  date[indx]
}

pollen_season_single_year <- function(x, value, date, method, na.rm, ...) {
  year <- unique(year(x[[date]]))
  if (na.rm) x <- x[!is.na(x[[value]]), ]
  start <- pollen_season_start(method = method, x[[value]], x[[date]], ...)
  end <- pollen_season_end(method = method, x[[value]], x[[date]], ...)
  if (length(end) > 0) {
    if (isTRUE(start > end)) start <- end <- as.Date(NA)
    df <- data.frame(year = year, start = start, end = end)
  } else {
    df <- data.frame(year = year, start = start)
  }
  return(df)
}
