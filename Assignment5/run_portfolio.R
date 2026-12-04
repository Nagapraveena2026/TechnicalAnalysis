# =============================================================================
# run_portfolio.R - Apply the Assignment 5 indicators to the portfolio from
# Assignment 2: build data frames, compute indicators, filter, screen and
# generate trading signals.
# BDA400 Assignment 5 | NagaPraveena Uppari
#
# Run: set the working directory to this Assignment5 folder, then
#      source("run_portfolio.R")
# Needs quantmod only to download the data (Assignment 2's load_stock_data).
# =============================================================================
source("apply_indicators.R")
source("../Assignment2/stock_functions.R")

# ---- 1. Data frames for each stock symbol ------------------------------------
stocks <- load_stock_data("../Assignment2/portfolio.txt",
                          from = Sys.Date() - 2 * 365, to = Sys.Date(),
                          assign_to_env = FALSE)

# ---- 2. Indicators -----------------------------------------------------------
stocks <- lapply(stocks, add_indicators)
cat("\nLatest indicator values for", names(stocks)[1], ":\n")
print(tail(stocks[[1]][, c("Date", "Close", "SMA_Short", "SMA_Long",
                           "MACD", "MACD_Signal", "RSI", "StochRSI_K")], 5),
      row.names = FALSE)

# ---- 3. Filters: time period and time frame ----------------------------------
last_6_months <- lapply(stocks, filter_by_period, from = Sys.Date() - 182)
weekly_bars   <- to_timeframe(stocks[[1]][, 1:7], "Weekly")
cat("\nWeekly bars for", names(stocks)[1], "(last 5):\n")
print(tail(weekly_bars, 5), row.names = FALSE)

# Linear regression trend of the last 30 closes for each stock
trend <- sapply(stocks, function(df) linreg(df$Close, 30, 0)$slope)
cat("\n30-day regression slope (price change per day):\n")
print(round(trend, 3))

# ---- 4. Screen stocks with indicator criteria ---------------------------------
cat("\nStock screen (latest day):\n")
screen <- screen_stocks(stocks)
print(screen, row.names = FALSE)
cat("\nStocks in an uptrend with bullish MACD:",
    paste(screen$Symbol[screen$Uptrend & screen$Bullish_MACD], collapse = ", "), "\n")

# ---- 5. Trading rules -----------------------------------------------------------
stocks <- lapply(stocks, add_trading_signals)
for (sym in names(stocks)) {
  signals <- stocks[[sym]][stocks[[sym]]$Signal != "Hold", c("Date", "Close", "Signal")]
  cat("\n", sym, ": last signals\n", sep = "")
  print(tail(signals, 5), row.names = FALSE)
}

cat("\nBack-test (one position at a time, no costs):\n")
bt <- do.call(rbind, lapply(names(stocks), function(sym)
  cbind(Symbol = sym, backtest_signals(stocks[[sym]]))))
print(bt, row.names = FALSE)
