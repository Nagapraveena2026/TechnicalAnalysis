# =============================================================================
# File    : main.R
# Project : TechnicalAnalysis - Assignment 2 (Preliminary Stage)
# Author  : NagaPraveena Uppari
# Purpose : Runs the whole Assignment 2 workflow:
#             1. load packages and helper functions
#             2. read portfolio.txt and download the stock data
#             3. calculate statistics for every stock
#             4. display tables and charts
# Run     : set the working directory to this Assignment2 folder, then
#           source("main.R")
# =============================================================================

# ---- 1. Packages and helper functions ----------------------------------------
# install.packages(c("quantmod", "TTR"))   # run once if not installed
library(quantmod)
library(TTR)

source("stock_functions.R")
source("display_stocks.R")

# ---- 2. Settings ---------------------------------------------------------------
portfolio_file <- "portfolio.txt"
start_date     <- Sys.Date() - 365     # one year of daily data
end_date       <- Sys.Date()
ma_period      <- 20                   # moving-average window in days

# ---- 3. Import the stock data ------------------------------------------------
stocks <- load_stock_data(portfolio_file, from = start_date, to = end_date)
print(names(stocks))                   # symbols that loaded successfully

# ---- 4. Calculate statistics -------------------------------------------------
stats <- calculate_all_statistics(stocks, column = "Close", ma_period = ma_period)

# ---- 5. Display the data -----------------------------------------------------
for (symbol in names(stocks)) {
  display_stock_data(stocks[[symbol]], symbol, n = 5)
  display_quote_summary(stocks[[symbol]], symbol)
}
display_statistics_table(stats$table)

# ---- 6. Charts -----------------------------------------------------------------
for (symbol in names(stocks)) {
  plot_price_with_ma(stats$details[[symbol]], symbol, ma_period)
  plot_volume(stocks[[symbol]], symbol)
  plot_candlestick(stocks[[symbol]], symbol, last_n_days = 90)
}
plot_relative_performance(stocks)
plot_statistics_bars(stats$table)

# ---- 7. Cross-check with TTR (optional) --------------------------------------
# The hand-written moving average should match TTR::SMA() exactly.
check_symbol <- names(stocks)[1]
own_ma <- stats$details[[check_symbol]]$data[[paste0("MA", ma_period)]]
ttr_ma <- as.numeric(TTR::SMA(stocks[[check_symbol]]$Close, n = ma_period))
cat("\nMoving average matches TTR::SMA for", check_symbol, ":",
    isTRUE(all.equal(own_ma, ttr_ma)), "\n")

# ---- 8. Save the statistics table ---------------------------------------------
write.csv(stats$table, "statistics_summary.csv", row.names = FALSE)
cat("Statistics saved to statistics_summary.csv\n")
