# =============================================================================
# File    : stock_functions.R
# Project : TechnicalAnalysis - Assignment 2 (Preliminary Stage)
# Author  : NagaPraveena Uppari
# Purpose : Utility functions to
#             1. read the list of stock symbols from portfolio.txt
#             2. import historical prices for each symbol with quantmod
#             3. compute basic statistics (moving average, mean, mode,
#                median, standard deviation) for each stock
# Usage   : source("stock_functions.R")  (main.R does this for you)
# =============================================================================


# -----------------------------------------------------------------------------
# read_portfolio()
# Reads portfolio.txt (one symbol per line) and returns a clean vector of
# unique, upper-case symbols. Blank lines and lines starting with # are ignored.
# -----------------------------------------------------------------------------
read_portfolio <- function(portfolio_file = "portfolio.txt") {
  if (!file.exists(portfolio_file)) {
    stop("Portfolio file not found: ", portfolio_file)
  }
  symbols <- trimws(readLines(portfolio_file, warn = FALSE))
  symbols <- symbols[symbols != "" & !startsWith(symbols, "#")]
  if (length(symbols) == 0) {
    stop("No stock symbols found in ", portfolio_file)
  }
  unique(toupper(symbols))
}


# -----------------------------------------------------------------------------
# xts_to_dataframe()
# quantmod returns an xts object with columns like "AAPL.Open". This converts
# it to a plain data frame with a Date column and simple column names.
# -----------------------------------------------------------------------------
xts_to_dataframe <- function(xts_data) {
  df <- data.frame(Date = zoo::index(xts_data),
                   zoo::coredata(xts_data),
                   row.names = NULL)
  names(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
  df
}


# -----------------------------------------------------------------------------
# load_stock_data()
# Reads portfolio.txt and downloads daily prices for every symbol from
# Yahoo Finance using quantmod::getSymbols().
#
# Arguments
#   portfolio_file : path to the text file with one symbol per line
#   from, to       : date range to download
#   assign_to_env  : if TRUE, also creates one data frame per symbol in the
#                    global environment (e.g. AAPL, MSFT, RY.TO)
#
# Returns a named list of data frames, one per symbol, with columns
#   Date, Open, High, Low, Close, Volume, Adjusted
# Symbols that fail to download are skipped with a warning.
# -----------------------------------------------------------------------------
load_stock_data <- function(portfolio_file = "portfolio.txt",
                            from = Sys.Date() - 365,
                            to   = Sys.Date(),
                            assign_to_env = TRUE) {
  if (!requireNamespace("quantmod", quietly = TRUE)) {
    stop("Package 'quantmod' is required. Run install.packages('quantmod').")
  }

  symbols    <- read_portfolio(portfolio_file)
  stock_list <- list()

  for (symbol in symbols) {
    message("Downloading ", symbol, " ...")
    raw <- tryCatch(
      quantmod::getSymbols(symbol, src = "yahoo",
                           from = from, to = to,
                           auto.assign = FALSE),
      error = function(e) {
        warning("Could not download ", symbol, ": ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(raw)) next

    df <- xts_to_dataframe(raw)
    df <- df[!is.na(df$Close), ]          # drop days with no closing price
    stock_list[[symbol]] <- df

    if (assign_to_env) {
      assign(make.names(symbol), df, envir = .GlobalEnv)
    }
  }

  if (length(stock_list) == 0) {
    stop("No stock data could be downloaded. Check your internet connection.")
  }
  message("Loaded ", length(stock_list), " of ", length(symbols), " symbols.")
  stock_list
}


# -----------------------------------------------------------------------------
# moving_average()
# Simple moving average of the last 'period' values. The first (period - 1)
# values are NA because there is not enough history yet.
# -----------------------------------------------------------------------------
moving_average <- function(x, period = 20) {
  n <- length(x)
  ma <- rep(NA_real_, n)
  if (n < period) return(ma)
  for (i in period:n) {
    ma[i] <- mean(x[(i - period + 1):i])
  }
  ma
}


# -----------------------------------------------------------------------------
# calculate_mode()
# Base R has no mode function for data. Prices are rounded to 2 decimals and
# the most frequent value is returned. If no value repeats, NA is returned.
# -----------------------------------------------------------------------------
calculate_mode <- function(x) {
  x <- round(x[!is.na(x)], 2)
  if (length(x) == 0) return(NA_real_)
  counts <- table(x)
  if (max(counts) == 1) return(NA_real_)
  as.numeric(names(counts)[which.max(counts)])
}


# -----------------------------------------------------------------------------
# calculate_statistics()
# Computes the required statistics for ONE stock's data frame.
#
# Arguments
#   stock_df  : data frame from load_stock_data()
#   column    : price column to analyse (default "Close")
#   ma_period : number of days for the moving average (default 20)
#
# Returns a list with
#   summary : one-row data frame of statistics
#   data    : the input data frame with an extra MA column
# -----------------------------------------------------------------------------
calculate_statistics <- function(stock_df, column = "Close", ma_period = 20) {
  if (!column %in% names(stock_df)) {
    stop("Column '", column, "' not found in the data frame.")
  }
  prices <- stock_df[[column]]
  ma     <- moving_average(prices, ma_period)

  summary <- data.frame(
    Start_Date     = min(stock_df$Date),
    End_Date       = max(stock_df$Date),
    Trading_Days   = length(prices),
    Mean           = round(mean(prices, na.rm = TRUE), 2),
    Median         = round(median(prices, na.rm = TRUE), 2),
    Mode           = calculate_mode(prices),
    Std_Dev        = round(sd(prices, na.rm = TRUE), 2),
    Min            = round(min(prices, na.rm = TRUE), 2),
    Max            = round(max(prices, na.rm = TRUE), 2),
    Latest_Close   = round(tail(prices, 1), 2),
    Latest_MA      = round(tail(ma, 1), 2)
  )
  names(summary)[names(summary) == "Latest_MA"] <- paste0("Latest_MA", ma_period)

  stock_df[[paste0("MA", ma_period)]] <- ma
  list(summary = summary, data = stock_df)
}


# -----------------------------------------------------------------------------
# calculate_all_statistics()
# Runs calculate_statistics() for every stock in the list.
#
# Returns a list with
#   table   : one data frame, one row per symbol (easy to print or export)
#   details : named list of calculate_statistics() results per symbol
# -----------------------------------------------------------------------------
calculate_all_statistics <- function(stock_list, column = "Close", ma_period = 20) {
  details <- lapply(stock_list, calculate_statistics,
                    column = column, ma_period = ma_period)
  table <- do.call(rbind, lapply(names(details), function(sym) {
    cbind(Symbol = sym, details[[sym]]$summary)
  }))
  rownames(table) <- NULL
  list(table = table, details = details)
}
