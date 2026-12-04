# =============================================================================
# crossover.R - Crossover signals
# BDA400 Assignment 5 | NagaPraveena Uppari
# Implemented with base R only, following the provided template and pseudocode.
#
# crossover(arr1, arr2)
# Returns a character vector the same length as the inputs:
#   "Up"   - arr1 crosses ABOVE arr2 at this point
#            (arr1[i] > arr2[i] and arr1[i-1] <= arr2[i-1])
#   "Down" - arr1 crosses BELOW arr2 at this point
#            (arr1[i] < arr2[i] and arr1[i-1] >= arr2[i-1])
#   "None" - no crossover (also used for the first point and when a value
#            is NA, e.g. during a moving average warm-up)
# =============================================================================
crossover <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }

  # Initialize a vector to store the crossover signals
  crossover_signals <- rep("None", length(arr1))
  if (length(arr1) < 2) return(crossover_signals)

  # Check for crossovers at each data point
  for (i in 2:length(arr1)) {
    values <- c(arr1[i], arr2[i], arr1[i - 1], arr2[i - 1])
    if (any(is.na(values))) {
      crossover_signals[i] <- "None"
    } else if (arr1[i] > arr2[i] && arr1[i - 1] <= arr2[i - 1]) {
      crossover_signals[i] <- "Up"
    } else if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
      crossover_signals[i] <- "Down"
    } else {
      crossover_signals[i] <- "None"
    }
  }

  return(crossover_signals)
}
