# =============================================================================
# crossunder.R - Crossunder signals
# BDA400 Assignment 5 | NagaPraveena Uppari
# Implemented with base R only, following the provided template and pseudocode.
#
# crossunder(arr1, arr2)
# Returns a character vector the same length as the inputs, matching the
# pseudocode: the first element is "None", then
#   "True"  - arr1 crosses UNDER arr2 at this point
#             (arr1[i] < arr2[i] and arr1[i-1] >= arr2[i-1])
#   "False" - no crossunder (also used when a value is NA)
# Use crossunder(a, b) == "True" to get a logical vector.
# =============================================================================
crossunder <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }

  # Initialize a vector to store the crossunder signals
  crossunder_signals <- character(length(arr1))
  if (length(arr1) == 0) return(crossunder_signals)
  crossunder_signals[1] <- "None"
  if (length(arr1) < 2) return(crossunder_signals)

  # Check for crossunder signals at each data point
  for (i in 2:length(arr1)) {
    values <- c(arr1[i], arr2[i], arr1[i - 1], arr2[i - 1])
    if (!any(is.na(values)) && arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
      crossunder_signals[i] <- "True"
    } else {
      crossunder_signals[i] <- "False"
    }
  }

  return(crossunder_signals)
}
