#' A Pollen Index Function
#'
#' This function calculates the Pollen Index (PI), which is implemented as
#' the average amount of annual pollen collected based on the input data
#' @param value pollen concentration values
#' @param date unique dates, one per observation
#' @param na.rm If \code{TRUE}, omit missing concentrations and exclude years
#'   with no observed values from the average.
#' 
#' @importFrom lubridate year is.Date
#' 
#' @keywords pollen
#'
#' @export
#' 
#' @examples
#' data(pollen_count)
#' df <- subset(pollen_count, site == 'Oz')
#' pollen_index(value = df$birch, date = df$date)

pollen_index = function(value, date, na.rm = FALSE){
        if (is.character(date) || is.factor(date)) date <- as.Date(date)
        if (inherits(date, "POSIXt")) date <- lubridate::as_date(date)
        check_pollen_data(value, date)
        if (all(is.na(value))) return(NA_real_)
        years <- year(date)
        if (na.rm) years <- years[!is.na(value)]
        sum(value, na.rm = na.rm) / length(unique(years))
}

