# =============================================================================
# stoch_rsi.R - Stochastic RSI (StochRSI)
# BDA400 Assignment 5 | NagaPraveena Uppari
# Implemented with base R only, following the provided template and pseudocode.
# Depends on rsi() from rsi.R and sma() from sma.R (loaded automatically).
#
# stoch_rsi(data, period, k_period, d_period)
#   1. RSI of the data
#   2. Normalise RSI to 0-1: (RSI - lowest RSI) / (highest RSI - lowest RSI)
#   3. %K line = SMA of the normalised values over k_period
#   4. %D line = SMA of %K over d_period
# Returns list(k_line, d_line). Because sma() returns only complete windows,
# k_line is (k_period - 1) shorter than the data and d_line is a further
# (d_period - 1) shorter. Leading NA values come from the RSI warm-up period.
# =============================================================================
if (!exists("rsi", mode = "function")) source("rsi.R")
if (!exists("sma", mode = "function")) source("sma.R")

stoch_rsi <- function(data, period, k_period, d_period) {
  # Calculate the RSI
  rsi_values <- suppressWarnings(rsi(data, period))
  if (all(is.na(rsi_values))) {
    warning("Not enough data: need more than 'period' values to calculate RSI")
    return(list(k_line = NA_real_, d_line = NA_real_))
  }

  # Calculate the StochRSI (normalise RSI between 0 and 1)
  min_rsi <- min(rsi_values, na.rm = TRUE)
  max_rsi <- max(rsi_values, na.rm = TRUE)
  if (max_rsi == min_rsi) {
    k_values <- ifelse(is.na(rsi_values), NA_real_, 0)   # flat RSI: no range to scale
  } else {
    k_values <- (rsi_values - min_rsi) / (max_rsi - min_rsi)
  }

  # Calculate the %K line (StochRSI)
  k_line <- sma(k_values, k_period)

  # Calculate the %D line (3-day simple moving average of %K)
  d_line <- sma(k_line, d_period)

  # Return the %K and %D lines as a list
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
