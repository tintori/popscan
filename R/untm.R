#' Covert a time object into a yy-mm-dd_HH-MM character
#'
#' This function takes a time format object and converts it to a character with a specific format (yy-mm-dd_HH-MM).
#' @param time.in A time, in a time format.
#' @export
#' @examples
#' untm()

untm <- function(time.in){
    return(format(time.in, format="%y-%m-%d_%H-%M"))
}
