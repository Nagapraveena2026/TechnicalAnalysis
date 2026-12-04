# =============================================================================
# linreg.R - Linear Regression
# BDA400 Assignment 5 | NagaPraveena Uppari
# Implemented with base R only, following the provided template and pseudocode.
#
# linreg(regressionSource, regressionLength, regressionOffset)
#   regressionSource : numeric vector (e.g. closing prices)
#   regressionLength : how many recent points to fit
#   regressionOffset : how many of the most recent points to skip
# Fits y = intercept + slope * x by least squares, where x = 1, 2, 3, ...
# over the selected window. Returns a list with slope, intercept and the
# predicted (fitted) values.
#
# Note: the start index follows the pseudocode exactly:
#   start_index = max(1, n - regressionLength + regressionOffset)
# With regressionOffset = 0 this selects regressionLength + 1 points.
# (For exactly regressionLength points the start would be
#  n - regressionLength - regressionOffset + 1.)
# =============================================================================
linreg <- function(regressionSource, regressionLength, regressionOffset) {
  # Calculate the total number of elements in the regressionSource
  n <- length(regressionSource)

  # Check if regressionLength is greater than the number of elements in regressionSource
  if (regressionLength > n) {
    stop("regressionLength cannot be greater than the number of elements in regressionSource")
  }

  # Check if regressionOffset is greater than or equal to regressionLength
  if (regressionOffset >= regressionLength) {
    stop("regressionOffset must be less than regressionLength")
  }

  # Calculate the starting index for the regressionSource
  start_index <- max(1, n - regressionLength + regressionOffset)

  # Calculate the ending index for the regressionSource
  end_index <- min(n, n - regressionOffset)

  # Extract the relevant portion of regressionSource
  source_subset <- regressionSource[start_index:end_index]

  # Calculate the index values for the regression points
  index_values <- seq(1, length(source_subset))

  # Calculate the sum of index values and the sum of source_subset
  sum_index  <- sum(index_values)
  sum_source <- sum(source_subset)

  # Calculate the mean of index values and the mean of source_subset
  mean_index  <- sum_index / length(index_values)
  mean_source <- sum_source / length(source_subset)

  # Calculate the numerator and denominator for the linear regression formula
  numerator   <- sum((index_values - mean_index) * (source_subset - mean_source))
  denominator <- sum((index_values - mean_index)^2)
  if (denominator == 0) {
    stop("At least two points are needed to fit a line")
  }

  # Calculate the slope and intercept of the linear regression line
  slope     <- numerator / denominator
  intercept <- mean_source - slope * mean_index

  # Calculate the predicted values for the regressionSource
  predicted_values <- slope * index_values + intercept

  # Return the slope, intercept, and predicted values as a list
  result <- list(slope            = slope,
                 intercept        = intercept,
                 predicted_values = predicted_values)
  return(result)
}
