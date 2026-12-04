# =============================================================================
# sma.R - Simple Moving Average (SMA)
# BDA400 Assignment 5 | NagaPraveena Uppari
# Implemented with base R only, following the provided template and pseudocode.
#
# sma(data, period)
#   data   : numeric vector
#   period : number of data points in each window
# Returns a numeric vector of length (length(data) - period + 1), where
# element i is the mean of data[i : (i + period - 1)].
# =============================================================================
sma <- function(data, period) {
  # Check if the length of data is less than the specified period
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }

  # Initialize a vector to store the SMA values
  sma_values <- numeric(length(data) - period + 1)

  # Calculate SMA for each window of 'period' data points
  for (i in 1:(length(data) - period + 1)) {
    current_window <- data[i:(i + period - 1)]
    sma_values[i] <- sum(current_window) / period
  }

  return(sma_values)
}
