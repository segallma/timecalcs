
#' Convert calendar dates to circular angles
#'
#' Converts calendar dates into a \code{circular} object, where the day of the
#' year is represented as an angle around a circle. The year component of all 
#' input dates are assigned to year 0 (a leap year).
#' 
#' Internally, the number of days representing a complete cycle faults to 366,
#'  allowing a position for the extra day within leap years.
#'
#' @param x A vector of objects coercible to \code{Date}.
#'
#' @return A \code{\link[circular:circular]{circular}} object with values in
#'   degrees.
#'
#' @examples
#' dates <- as.Date(c("2020-01-15", "2021-06-10", "2022-12-20"))
#' angles <- dates_to_angles(dates)
#'
#' @export


dates_to_angles <- function(x){
  
  days_in_a_year <-  366
  
  # Assigns 0 as the year (a leap year)
  
  lubridate::year(x) <- 0
  
  # Day of the year and scaling it to degrees in a circle
  
  doy <- lubridate::yday(x)
  doy_scaled <- doy * (360/days_in_a_year)
  
  # As a 'circular' class object
  
  circ_doy <- circular::circular(
    doy_scaled,
    units = "degrees",
    template = "none",
    rotation  = "clock",
    modulo = "2pi")
  
  
  
  return(circ_doy)
  
  }




#' Check whether an object is a valid day-angle circular object
#'
#' Validates properties required for a circular object to be
#' safely convertible back to day-of-year via angles_to_doy(): 
#' units, modulo (scale), but also zero and rotation
#'
#' @param x Object to check.
#' @return logical(1)
#' @export
is_day_angle <- function(x) {
  
  if (!inherits(x, "circular")) return(FALSE)
  
  cp <- circular::circularp(x)
  if (is.null(cp)) return(FALSE)
  
  isTRUE(cp$units    == "degrees") &&
    isTRUE(cp$modulo   == "2pi")     &&
    isTRUE(cp$rotation == "clock")   &&
    isTRUE(cp$zero     == 0)
}

#' Convert angles to day-of-the-year
#'
#' Converts vector of angles created with the function dates_to_angles back to  
#' day-of-the-year. Internally, the number of days representing a complete cycle defaults to 366,
#' allowing a position for the extra day within leap years.
#'
#' @param x A \code{\link[circular:circular]{circular}} object, typically
#'   produced by \code{\link{dates_to_angles}}.
#'
#' @return A vector of doy as \code{numeric}
#'
#' @examples
#' dates <- as.Date(c("2020-12-30", "2021-01-02"))
#' angles <- dates_to_angles(dates)
#' doy <- angles_to_doy(angles)
#'
#' @export

angles_to_doy <- function(
    x){

  days_in_a_year = 366
  
  
  # Input validity check
  
  if (!is_day_angle(x)) {
    stop("`x` must be a circular object in degrees, clockwise, zero-aligned, ",
         "modulo '2pi', typically one created with dates_to_angles().")}
  
  
  #  angles to  doy
  
  doy <- as.numeric(x) * (days_in_a_year / 360)
  doy <- round(doy) %% days_in_a_year
  
  # Values with angle 0 gets assigned the value of the last day of the year instead
  # Important because a median of 31 December will result in a 0
  
  doy[doy == 0] <- days_in_a_year

  
  return(doy)}
  
  

#' Plot dates on a circular calendar
#'
#' Produces a circular scatter plot of dates represented as angles around the
#' year. Points are stacked when multiple observations occur on the same day,
#' month abbreviations are displayed around the circle, and the circular median
#' can optionally be shown as an arrow.
#'
#' Internally, the number of days representing a complete cycle faults to 366,
#' allowing a position for the extra day within leap years.
#'
#' @param angle_days A \code{\link[circular:circular]{circular}} object,
#'   typically produced by \code{\link{dates_to_angles}}.
#' @param median Logical. If \code{TRUE} (default), displays the circular median
#'   as an line/arrow.
#' @param point_col Color used for plotted points.
#' @param median_col Color used for the median arrow.
#'
#' @return Invisibly returns \code{NULL}. Called for its side effect of
#'   producing a plot.
#'
#' @examples
#' dates <- as.Date(c(
#'   "2020-01-15", "2020-02-20", "2020-02-20",
#'   "2020-08-05", "2020-12-15"
#' ))
#'
#' angles <- dates_to_angles(dates)
#' plot_circ_dates(angles)
#'
#' @export



plot_circ_dates <- function(angle_days,
                                median = TRUE,
                                point_col = "steelblue",
                                median_col = "red"){
  

  
  
  days_in_a_year = 366
  
  
  # Input validity check
  
  if (!is_day_angle(angle_days)) {
    stop("`angle_days` must be a circular object in degrees, clockwise, zero-aligned, ",
         "modulo '2pi', typically one created with dates_to_angles().")}
  
   
  
  # Angles for the first day of each month, on the same year-0 template,
  # used purely as label positions (so labels read "Jan", "Feb", ... not
  # "31 degrees", "60 degrees").
  month_starts <- as.Date(paste0("0000-", sprintf("%02d", 1:12), "-01"))
  month_angles <- lubridate::yday(month_starts) * (360 / days_in_a_year)
  month_angles <- circular::circular(
    month_angles,
    units = "degrees", 
    template = "none",
    rotation = "clock",
    modulo = "2pi")
  
  circular::plot.circular(
    angle_days,
    pch = 16, 
    cex = 1.3,
    stack = TRUE,
    sep = 0.04, 
    shrink = 1.15,
    axes = FALSE,
    col = point_col)
  
  circular::axis.circular(
    at = month_angles, 
    labels = month.abb,
    cex = 0.8, 
    tcl.text = 0.15)
  
  if(median == TRUE){
    median_angle <- circular::median.circular(angle_days)
    circular::arrows.circular(
      median_angle, 
      col = median_col,
      lwd = 2,
      length = 0)}
  
  }



