# =============================================================================
# apply_indicators.R - Apply the indicators to stock data frames, filter the
# data, screen stocks and generate trading signals.
# BDA400 Assignment 5 | NagaPraveena Uppari
#
# Uses only the indicator functions in this folder (no TTR / quantmod here).
# Also used by the Assignment 6 Shiny dashboard.
#
# Input data frames have the columns created in Assignment 2:
#   Date, Open, High, Low, Close, Volume, Adjusted
# =============================================================================
indicator_files <- c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R",
                     "rsi.R", "stoch_rsi.R", "crossover.R", "crossunder.R")
for (f in indicator_files) {
  if (!exists(sub("\\.R$", "", f), mode = "function")) source(f)
}


# -----------------------------------------------------------------------------
# pad_front(): sma() returns fewer values than the data, so add NA at the
# front to line the result up with the dates.
# -----------------------------------------------------------------------------
pad_front <- function(values, n) {
  c(rep(NA_real_, n - length(values)), values)
}

# Rolling population standard deviation using stdev() on each window
rolling_stdev <- function(x, period) {
  out <- rep(NA_real_, length(x))
  if (length(x) < period) return(out)
  for (i in period:length(x)) out[i] <- stdev(x[(i - period + 1):i])
  out
}


# -----------------------------------------------------------------------------
# add_indicators(): adds indicator columns to one stock's data frame.
# -----------------------------------------------------------------------------
add_indicators <- function(df, sma_short = 20, sma_long = 50,
                           macd_fast = 12, macd_slow = 26, macd_signal = 9,
                           rsi_period = 14, stoch_k = 3, stoch_d = 3) {
  close <- df$Close
  n <- length(close)

  df$SMA_Short <- if (n >= sma_short) pad_front(sma(close, sma_short), n) else NA_real_
  df$SMA_Long  <- if (n >= sma_long)  pad_front(sma(close, sma_long),  n) else NA_real_
  df$EMA_Fast  <- ema(close, macd_fast)
  df$EMA_Slow  <- ema(close, macd_slow)

  m <- macd(close, macd_fast, macd_slow, macd_signal)
  df$MACD        <- m$macd_line
  df$MACD_Signal <- m$signal_line
  df$MACD_Hist   <- m$histogram

  df$RSI <- suppressWarnings(rsi(close, rsi_period))
  if (n > rsi_period + stoch_k + stoch_d) {
    st <- stoch_rsi(close, rsi_period, stoch_k, stoch_d)
    df$StochRSI_K <- pad_front(st$k_line, n)
    df$StochRSI_D <- pad_front(st$d_line, n)
  } else {
    df$StochRSI_K <- NA_real_
    df$StochRSI_D <- NA_real_
  }

  df$Volatility <- rolling_stdev(close, sma_short)
  df
}


# -----------------------------------------------------------------------------
# Filters
# -----------------------------------------------------------------------------
# Keep only the rows between two dates (inclusive)
filter_by_period <- function(df, from = min(df$Date), to = max(df$Date)) {
  df[df$Date >= as.Date(from) & df$Date <= as.Date(to), , drop = FALSE]
}

# Convert daily bars to weekly or monthly bars
#   Open = first open, High = highest high, Low = lowest low,
#   Close/Adjusted = last value, Volume = total, Date = last trading day
to_timeframe <- function(df, timeframe = c("Daily", "Weekly", "Monthly")) {
  timeframe <- match.arg(timeframe)
  if (timeframe == "Daily") return(df)
  unit  <- if (timeframe == "Weekly") "week" else "month"
  group <- cut(df$Date, breaks = unit)
  bars  <- lapply(split(df, group, drop = TRUE), function(g) {
    data.frame(Date     = max(g$Date),
               Open     = g$Open[1],
               High     = max(g$High),
               Low      = min(g$Low),
               Close    = g$Close[nrow(g)],
               Volume   = sum(g$Volume),
               Adjusted = g$Adjusted[nrow(g)])
  })
  out <- do.call(rbind, bars)
  rownames(out) <- NULL
  out
}

# Screen a list of stocks (each with indicators added) using the latest row.
# Returns a data frame with one row per stock and TRUE/FALSE per criterion.
screen_stocks <- function(stock_list) {
  rows <- lapply(names(stock_list), function(sym) {
    last <- stock_list[[sym]][nrow(stock_list[[sym]]), ]
    data.frame(
      Symbol        = sym,
      Close         = round(last$Close, 2),
      RSI           = round(last$RSI, 1),
      Uptrend       = isTRUE(last$Close > last$SMA_Long && last$SMA_Short > last$SMA_Long),
      Bullish_MACD  = isTRUE(last$MACD > last$MACD_Signal),
      Oversold      = isTRUE(last$RSI < 30),
      Overbought    = isTRUE(last$RSI > 70)
    )
  })
  do.call(rbind, rows)
}


# -----------------------------------------------------------------------------
# Trading rules
#   Rule 1 (trend): short SMA crosses above long SMA -> Buy,
#                   short SMA crosses below long SMA -> Sell
#   Rule 2 (momentum): RSI crosses back above 30 -> Buy,
#                      RSI crosses back below 70 -> Sell
#   Rule 3 (MACD): MACD crosses above its signal line -> Buy,
#                  crosses below -> Sell
# rules: which rules to use. If rules disagree on the same day, Hold.
# rsi_low / rsi_high: oversold and overbought levels for Rule 2.
# Adds a Signal column with "Buy", "Sell" or "Hold".
# -----------------------------------------------------------------------------
add_trading_signals <- function(df, rules = c("ma_cross", "rsi", "macd"),
                                rsi_low = 30, rsi_high = 70) {
  n <- nrow(df)
  buy  <- rep(FALSE, n)
  sell <- rep(FALSE, n)

  if ("ma_cross" %in% rules) {
    s <- crossover(df$SMA_Short, df$SMA_Long)
    buy  <- buy  | s == "Up"
    sell <- sell | s == "Down"
  }
  if ("rsi" %in% rules) {
    buy  <- buy  | crossover(df$RSI, rep(rsi_low, n)) == "Up"
    sell <- sell | crossunder(df$RSI, rep(rsi_high, n)) == "True"
  }
  if ("macd" %in% rules) {
    s <- crossover(df$MACD, df$MACD_Signal)
    buy  <- buy  | s == "Up"
    sell <- sell | s == "Down"
  }

  df$Signal <- ifelse(buy & !sell, "Buy", ifelse(sell & !buy, "Sell", "Hold"))
  df
}

# Simple back-test: buy on "Buy", sell on "Sell", one position at a time.
# Returns the strategy return and the buy-and-hold return in percent.
backtest_signals <- function(df) {
  holding <- FALSE
  entry <- NA_real_
  growth <- 1
  trades <- 0
  for (i in seq_len(nrow(df))) {
    if (!holding && df$Signal[i] == "Buy") {
      holding <- TRUE; entry <- df$Close[i]; trades <- trades + 1
    } else if (holding && df$Signal[i] == "Sell") {
      holding <- FALSE; growth <- growth * df$Close[i] / entry
    }
  }
  if (holding) growth <- growth * df$Close[nrow(df)] / entry   # close at the end
  data.frame(Trades              = trades,
             Strategy_Return_Pct = round(100 * (growth - 1), 2),
             Buy_Hold_Return_Pct = round(100 * (df$Close[nrow(df)] / df$Close[1] - 1), 2))
}
