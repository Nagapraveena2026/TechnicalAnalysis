# =============================================================================
# rsi.R - Relative Strength Index (RSI)
# BDA400 Assignment 5 | NagaPraveena Uppari
# Implemented with base R only, following the provided template and pseudocode.
#
# rsi(data, period)
# Returns a numeric vector the same length as data. The first 'period'
# values are NA (not enough history). From position period + 1 onwards the
# average gain and loss are updated with Wilder's smoothing:
#   avg = (previous_avg * (period - 1) + current_value) / period
#   RSI = 100 - 100 / (1 + avg_gain / avg_loss)
# If the average loss is 0 (prices only rose), RSI is 100.
# =============================================================================
rsi <- function(data, period) {
  n <- length(data)

  # Initialize the RSI vector with NA values
  rsi_values <- rep(NA_real_, n)

  if (n <= period) {
    warning("Data length must be greater than period to calculate RSI; returning NA values")
    return(rsi_values)
  }

  # Calculate the differences between consecutive data points
  diff_values <- diff(data)

  # Initialize two vectors to store the gains and losses
  gains  <- numeric(length(diff_values))
  losses <- numeric(length(diff_values))

  # Calculate gains and losses
  for (i in seq_along(diff_values)) {
    if (diff_values[i] > 0) {
      gains[i] <- diff_values[i]
    } else {
      losses[i] <- abs(diff_values[i])
    }
  }

  # Calculate the average gains and average losses for the first 'period' data points
  avg_gain <- sum(gains[1:period]) / period
  avg_loss <- sum(losses[1:period]) / period

  # Calculate RSI values using the Wilder's smoothing method
  for (i in (period + 1):n) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period

    if (avg_loss == 0) {
      rsi_values[i] <- 100
    } else {
      rs <- avg_gain / avg_loss
      rsi_values[i] <- 100 - (100 / (1 + rs))
    }
  }

  return(rsi_values)
}
