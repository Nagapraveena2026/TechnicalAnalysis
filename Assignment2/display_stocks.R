# =============================================================================
# File    : display_stocks.R
# Project : TechnicalAnalysis - Assignment 2 (Preliminary Stage)
# Author  : NagaPraveena Uppari
# Purpose : Functions to display the imported stock data and the calculated
#           statistics, as tables (console) and charts (base R / quantmod).
#           The layout of the quote summary follows the "Summary" panel on
#           Yahoo Finance: previous close, day range, 52-week range, volume.
# Usage   : source("display_stocks.R")  (main.R does this for you)
# =============================================================================


# -----------------------------------------------------------------------------
# display_stock_data()
# Prints the first and last n rows of one stock's data frame.
# -----------------------------------------------------------------------------
display_stock_data <- function(stock_df, symbol, n = 5) {
  cat("\n==============================================================\n")
  cat(" ", symbol, " | ", nrow(stock_df), " trading days | ",
      format(min(stock_df$Date)), " to ", format(max(stock_df$Date)), "\n", sep = "")
  cat("==============================================================\n")
  cat("First", n, "rows:\n")
  print(head(stock_df, n), row.names = FALSE)
  cat("\nLast", n, "rows:\n")
  print(tail(stock_df, n), row.names = FALSE)
  invisible(stock_df)
}


# -----------------------------------------------------------------------------
# display_quote_summary()
# Yahoo-Finance-style quote panel for the most recent trading day.
# -----------------------------------------------------------------------------
display_quote_summary <- function(stock_df, symbol) {
  last <- stock_df[nrow(stock_df), ]
  prev <- stock_df[nrow(stock_df) - 1, ]
  change     <- last$Close - prev$Close
  change_pct <- 100 * change / prev$Close
  last_year  <- stock_df[stock_df$Date > max(stock_df$Date) - 365, ]

  fmt <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

  cat("\n----------------", symbol, "----------------\n")
  cat(sprintf("%-18s %s\n", "Date",           format(last$Date)))
  cat(sprintf("%-18s %s (%s%s, %s%s%%)\n", "Close", fmt(last$Close),
              ifelse(change >= 0, "+", ""), fmt(change),
              ifelse(change >= 0, "+", ""), fmt(change_pct)))
  cat(sprintf("%-18s %s\n", "Previous Close", fmt(prev$Close)))
  cat(sprintf("%-18s %s\n", "Open",           fmt(last$Open)))
  cat(sprintf("%-18s %s - %s\n", "Day's Range", fmt(last$Low), fmt(last$High)))
  cat(sprintf("%-18s %s - %s\n", "52 Week Range",
              fmt(min(last_year$Low)), fmt(max(last_year$High))))
  cat(sprintf("%-18s %s\n", "Volume",
              formatC(last$Volume, format = "d", big.mark = ",")))
  cat(sprintf("%-18s %s\n", "Avg. Volume",
              formatC(round(mean(last_year$Volume)), format = "d", big.mark = ",")))
  invisible(NULL)
}


# -----------------------------------------------------------------------------
# display_statistics_table()
# Prints the statistics table (one row per stock). If knitr is installed and
# markdown = TRUE, prints a Markdown table instead (nice inside R Markdown).
# -----------------------------------------------------------------------------
display_statistics_table <- function(stats_table, markdown = FALSE) {
  if (markdown && requireNamespace("knitr", quietly = TRUE)) {
    print(knitr::kable(stats_table, caption = "Basic statistics of closing prices"))
  } else {
    cat("\nBasic statistics of closing prices\n")
    print(stats_table, row.names = FALSE)
  }
  invisible(stats_table)
}


# -----------------------------------------------------------------------------
# plot_price_with_ma()
# Line chart of the closing price with its moving average and mean line.
# -----------------------------------------------------------------------------
plot_price_with_ma <- function(stats_result, symbol, ma_period = 20) {
  df      <- stats_result$data
  ma_col  <- paste0("MA", ma_period)
  mean_px <- stats_result$summary$Mean

  plot(df$Date, df$Close, type = "l", col = "grey30", lwd = 1.5,
       main = paste(symbol, "- Closing Price with", ma_period, "Day Moving Average"),
       xlab = "Date", ylab = "Price")
  lines(df$Date, df[[ma_col]], col = "steelblue", lwd = 2)
  abline(h = mean_px, col = "darkorange", lty = 2)
  legend("topleft", bty = "n",
         legend = c("Close", paste0(ma_period, "-day MA"), "Mean"),
         col = c("grey30", "steelblue", "darkorange"),
         lty = c(1, 1, 2), lwd = c(1.5, 2, 1))
}


# -----------------------------------------------------------------------------
# plot_volume()
# Bar chart of daily trading volume (in millions).
# -----------------------------------------------------------------------------
plot_volume <- function(stock_df, symbol) {
  up <- stock_df$Close >= stock_df$Open
  barplot(stock_df$Volume / 1e6, col = ifelse(up, "seagreen3", "indianred3"),
          border = NA, space = 0,
          main = paste(symbol, "- Daily Volume (green = up day, red = down day)"),
          ylab = "Volume (millions)", xlab = "Trading day")
}


# -----------------------------------------------------------------------------
# plot_candlestick()
# Candlestick chart with volume and a 20-day SMA, using quantmod::chartSeries.
# -----------------------------------------------------------------------------
plot_candlestick <- function(stock_df, symbol, last_n_days = 90) {
  df <- tail(stock_df, last_n_days)
  x  <- xts::xts(df[, c("Open", "High", "Low", "Close", "Volume")],
                 order.by = df$Date)
  quantmod::chartSeries(x, name = paste(symbol, "- last", last_n_days, "days"),
                        theme = quantmod::chartTheme("white"),
                        TA = "addVo();addSMA(n = 20)")
}


# -----------------------------------------------------------------------------
# plot_relative_performance()
# Compares all stocks on one chart: each price series is rebased to 100 on
# the first day, so the lines show percentage growth.
# -----------------------------------------------------------------------------
plot_relative_performance <- function(stock_list) {
  rebased <- lapply(stock_list, function(df) 100 * df$Close / df$Close[1])
  colours <- seq_along(rebased) + 1
  y_range <- range(unlist(rebased), na.rm = TRUE)

  first <- stock_list[[1]]
  plot(first$Date, rebased[[1]], type = "n", ylim = y_range,
       main = "Relative Performance (start = 100)", xlab = "Date", ylab = "Index")
  for (i in seq_along(rebased)) {
    lines(stock_list[[i]]$Date, rebased[[i]], col = colours[i], lwd = 1.8)
  }
  abline(h = 100, lty = 3, col = "grey50")
  legend("topleft", legend = names(stock_list), col = colours, lwd = 2, bty = "n")
}


# -----------------------------------------------------------------------------
# plot_statistics_bars()
# Bar chart comparing the standard deviation of each stock (volatility).
# -----------------------------------------------------------------------------
plot_statistics_bars <- function(stats_table) {
  ord <- order(stats_table$Std_Dev, decreasing = TRUE)
  barplot(stats_table$Std_Dev[ord], names.arg = stats_table$Symbol[ord],
          col = "steelblue", border = NA,
          main = "Standard Deviation of Closing Price",
          ylab = "Standard deviation (price units)")
}
