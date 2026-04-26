#' Plotting Smoothify Output
#'
#' @description
#' A function line-plotting the output of the analyses of the Smoothify package.
#'
#' @param df The dataframe, i.e. the result of window_smoo; must have a "time", and "acc" column to plot.
#'
#' @return A plot depicting the analyses of Smoothify.

plotting_smoo <- function(df) {

  library(ggplot2)

  window_numbers <- as.numeric(df[[ncol(df)]]) #to select the last column, i.e. mean or binary
  numbers_win <- result_win
  numbers_win[[ncol(numbers_win)]] <- window_numbers
  # Necessary to change the numbers to actual numeric values.

  time_val <- df$time
  euc_val <- df$acc
  # euc_val_norm <- (euc_val - min(euc_val)) / (max(euc_val) - min(euc_val))

   # I tried to normalize to 0-1 to also include the mean/binary but I just
  # don't understand how to plot that...

  # meanorbinary <- df[[ncol(df)]]
  # meanorbinary_asnumbers <- as.numeric(meanorbinary)
  # meanorbinary_norm <- (meanorbinary_numb - min(meanorbinary_numb)) /
                      # (max(meanorbinary_numb) - min(meanorbinary_numb))


  ggplot(df, aes(x = time_val)) +
    geom_line(aes(y = euc_val), color = "pink") +
    # + geom_line(aes(y = mean | binary), color = "purple")
    # + geom_line(aes(y = euc_val_norm), color = "red")
    # + geom_line(aes(y = meanorbinary_norm), na.rm = TRUE)
    labs(
      title = "Smoothify output",
      x = "Time",
      y = "Acceleration"
    ) +
      theme(
        plot.title = element_text(hjust = 0.5),

        panel.background = element_rect(fill = "#FAFAFA", color = NA),
        plot.background  = element_rect(fill = "#FAFAFA", color = NA),

        panel.grid.major = element_blank(),

        axis.line = element_line(color = "black"),

        axis.text.x = element_blank(),
        axis.ticks = element_blank()
      )
}
