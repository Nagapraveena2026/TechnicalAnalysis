# =============================================================================
# macd.R - Moving Average Convergence Divergence (MACD)
# BDA400 Assignment 5 | NagaPraveena Uppari
# Implemented with base R only, following the provided template and pseudocode.
# Depends on ema() from ema.R (loaded automatically if missing).
#
# macd(data, short_period, long_period, signal_period)
# Returns a list with three vectors, each the same length as data:
#   macd_line   = EMA(short) - EMA(long)
#   signal_line = EMA of the MACD line over signal_period
#   histogram   = macd_line - signal_line
# =============================================================================
if (!exists("ema", mode = "function")) source("ema.R")

macd <- function(data, short_period, long_period, signal_period) {
  if (short_period >= long_period) {
    warning("short_period is usually smaller than long_period")
  }

  # Calculate the short-term and long-term exponential moving averages (EMA)
  short_ema <- ema(data, short_period)
  long_ema  <- ema(data, long_period)

  # Calculate the MACD line
  macd_line <- short_ema - long_ema

  # Calculate the signal line (EMA of the MACD line)
  signal_line <- ema(macd_line, signal_period)

  # Calculate the histogram (the difference between the MACD line and the signal line)
  histogram <- macd_line - signal_line

  # Return the MACD line, signal line, and histogram as a list
  result <- list(macd_line   = macd_line,
                 signal_line = signal_line,
                 histogram   = histogram)
  return(result)
}
