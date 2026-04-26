#The smoothen function works for a data set with a column for the time points
#with the colname "time" and three values per time point.
#For x, y, z insert column names in parentheses.

library(ggplot2)

smo_smoo <- function(file, x, y, z) {
  data <- read.csv(file)
  class(data$time) <- "POSIXct"
  #(POSIXlt did not work for me.)

  val1 <- data[[x]]
  val2 <- data[[y]]
  val3 <- data[[z]]

  euc_norm <- sqrt(val1^2 + val2^2 + val3^2)
  data$acc <- euc_norm
  #I'm not sure yet what I should do with the euc_norm. I made it a new column,
  #to also include the new time that I assigned.

  data
  #Without this there is no output in the environment.

}








