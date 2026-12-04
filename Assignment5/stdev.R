# =============================================================================
# stdev.R - Standard Deviation
# BDA400 Assignment 5 | NagaPraveena Uppari
# Implemented with base R only, following the provided template and pseudocode.
#
# stdev(data)
# Returns the POPULATION standard deviation: the square root of the mean of
# the squared differences from the mean (divides by n, as in the formula).
# Note: base R's sd() divides by (n - 1), so
#   stdev(x) == sd(x) * sqrt((n - 1) / n)
# =============================================================================
stdev <- function(data) {
  n <- length(data)
  if (n == 0) {
    stop("Data must contain at least one value")
  }

  # Calculate the mean of the data
  mean_value <- sum(data) / n

  # Calculate the differences between the data points and the mean
  diff_values <- numeric(n)
  for (i in 1:n) {
    diff_values[i] <- data[i] - mean_value
  }

  # Calculate the squared differences
  squared_diff <- numeric(n)
  for (i in 1:n) {
    squared_diff[i] <- diff_values[i] * diff_values[i]
  }

  # Calculate the variance (mean of squared differences)
  variance <- sum(squared_diff) / n

  # Calculate the standard deviation (square root of the variance)
  standard_deviation <- sqrt(variance)

  return(standard_deviation)
}
