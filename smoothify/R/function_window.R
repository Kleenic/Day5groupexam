#' Threshold analyses
#'
#' @description
#' A function screening the difference of last and first value of a vector for
#' threshold-exceeding values, marking an excess with "change".
#'
#' @param x A list of values to be screened for exceeding values
#' @param y Numeric threshold
#'
#' @return A character vector stating either the difference per value or if
#' the threshold is exceeded "change"
#'
#' @examples
#' exp <- rnorm(1:10)
#' print(exp)
#' threshold_smoo(exp, 0.5)

threshold_smoo <- function(x, y){
  difference <- abs(x[length(x)] - x[1])
  if (difference <= y)
    print(as.character(difference)) #prints actual difference between the first and last window value.
  else print("change")
  }
# I didn't understand how this can be positively and negatively exceeded if I
# I test beginning and end of window, which made most sense to me, why else do
# a window.


#' Binary analyses
#'
#' @description
#' A function screening a vector for positive or negative differences
#' between the first and last value and marking positive change with +1,
#' negative change with -1 and no difference with 0.
#'
#' @param x The vector of which a difference between first and last value will
#' be computed.
#'
#' @return A character vector with +1, -1 or 0 as output.
#'
#' @examples
#' exp <- rnorm(1:10)
#' print(exp)
#' binary_smoo(exp)
#'
binary_smoo <- function(x){
  difference <- x[length(x)] - x[1]
  if (difference > 0){
      print("+1")}
    else if (difference < 0){
      print("-1")}
    else if (difference == 0){
      print("0")}
}


#' Window sliding
#'
#' @description
#' An algorithm that slides a window over one column of a data frame and adds
#' a new column (called "mean" or "binary") to the data frame with the
#' computed output. This will leave wind - 1 rows with NA.
#'
#' @param df A data frame
#' @param column The header of the column in parentheses
#' @param wind A positve integer, amount of cells included per window
#' @param func "threshold_smoo" or "binary_smoo" (or other base function like
#' "mean")
#' @param y Positive integer in case of using threshold_smoo to choose window
#' size
#'
#' @return A new data frame with an added window analysis column "binary" or
#' "mean"

window_smoo <- function(df, column, wind, func, ...){
  column_data <- df[[column]]
  x <- length(column_data)

  result_window <- numeric(x - wind + 1)
  # doesn't capture all complete windows without +1.

  for (i in 1:(x - wind + 1)){

    window <- column_data[i:(i + wind -1)]

    result_window[i] <- func(window, ...)

  }

  fordf <- c(rep("undefined", wind - 1), result_window)

  if (identical(func, binary_smoo)) {
    df$binary <- fordf
  }
    else if (identical(func, threshold_smoo)) {
    df$mean <- fordf
  }


  df

}


