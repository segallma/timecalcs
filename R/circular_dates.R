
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
  
  
  
  class(circ_doy) <- c(class(circ_doy), "day_angle")
  
  return(circ_doy)
  
  }


#' Calculate the circular median day of the year
#'
#' Computes the circular median of a vector of angles representing days of the
#' year and converts the result back to a day-of-year value.
#'
#' Internally, the number of days representing a complete cycle faults to 366,
#' allowing a position for the extra day within leap years.
#'
#' @param x A \code{\link[circular:circular]{circular}} object, typically
#'   produced by \code{\link{dates_to_angles}}.
#'
#' @return An integer giving the median day of the year.
#'
#' @examples
#' dates <- as.Date(c("2020-12-30", "2021-01-02"))
#' angles <- dates_to_angles(dates)
#' median_circ_days(angles)
#'
#' @export



median_circ_days <- function(
    x){

  days_in_a_year = 366
  
  
  if(!"day_angle" %in% class(x)){stop("input needs to be created with the dates_to_angles function")}
  
   class(x) <- setdiff(class(x), "median_angle")
  
  # Median angle
  
  
  median_angle <- circular::median.circular(x)
  
  
  #  Median back to date (doy)
  
  median_date <- as.numeric(median_angle) * (days_in_a_year / 360)
  median_date <- round(median_date) %% days_in_a_year
  
  # Values with angle 0 gets assigned the value of the last day of the year instead
  # Important because a median of 31 December will result in a 0
  
  median_date[median_date == 0] <- days_in_a_year

  
  return(median_date)}
  
  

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
  
  if(!"day_angle" %in% class(angle_days)){stop("input needs to be created with the dates_to_angles function")}
  
  
  days_in_a_year = 366
   
  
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



