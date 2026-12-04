# =============================================================================
# dashboard_functions.R - Data loading and chart functions for the
# Assignment 6 portfolio dashboard (app.R).
# BDA400 Assignment 6 | NagaPraveena Uppari
#
# Data sources : Yahoo Finance (quantmod), an uploaded CSV file, or offline
#                sample data.
# Indicators   : the base R functions written in Assignment 5
#                (../Assignment5), not TTR.
# Charts       : ggplot2 (line, candlestick, area, RSI, MACD, volume).
# =============================================================================
library(ggplot2)

# Assignment 2: read_portfolio(), xts_to_dataframe()
source("../Assignment2/stock_functions.R")
# Assignment 5: sma(), ema(), macd(), rsi(), ... plus add_indicators(),
# to_timeframe(), filter_by_period(), add_trading_signals(), backtest_signals()
source("../Assignment5/apply_indicators.R", chdir = TRUE)


# =============================================================================
# STEP 1 - DATA COLLECTION
# =============================================================================

# Yahoo Finance via quantmod, with a clear error message on failure
fetch_yahoo <- function(symbol, from, to) {
  raw <- tryCatch(
    quantmod::getSymbols(symbol, src = "yahoo", from = from, to = to,
                         auto.assign = FALSE),
    error = function(e) {
      stop("Could not download '", symbol, "' from Yahoo Finance. ",
           "Check the symbol and your internet connection. (",
           conditionMessage(e), ")", call. = FALSE)
    }
  )
  df <- xts_to_dataframe(raw)
  df[!is.na(df$Close), ]
}

# CSV upload. Accepts a Yahoo Finance download (Date, Open, High, Low, Close,
# Adj Close, Volume) or any file with those column names.
read_price_csv <- function(path) {
  df <- read.csv(path, check.names = FALSE, stringsAsFactors = FALSE)
  names(df) <- sub("^Adj[ .]?Close$", "Adjusted", names(df), ignore.case = TRUE)
  names(df) <- tools::toTitleCase(tolower(names(df)))
  needed <- c("Date", "Open", "High", "Low", "Close")
  missing <- setdiff(needed, names(df))
  if (length(missing) > 0) {
    stop("The CSV file is missing these columns: ", paste(missing, collapse = ", "),
         call. = FALSE)
  }
  if (!"Volume" %in% names(df))   df$Volume <- 0
  if (!"Adjusted" %in% names(df)) df$Adjusted <- df$Close
  df$Date <- as.Date(df$Date)
  df <- df[, c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")]
  for (col in names(df)[-1]) df[[col]] <- suppressWarnings(as.numeric(df[[col]]))
  df <- df[!is.na(df$Date) & !is.na(df$Close), ]
  df[order(df$Date), ]
}

# Offline sample data (random walk) so the dashboard can be shown without
# internet access. Weekdays only.
sample_stock_data <- function(from, to, start_price = 150, seed = 2026) {
  set.seed(seed)
  dates <- seq(as.Date(from), as.Date(to), by = "day")
  dates <- dates[!format(dates, "%u") %in% c("6", "7")]
  n <- length(dates)
  close <- start_price * exp(cumsum(rnorm(n, 0.0004, 0.016)))
  open  <- c(start_price, head(close, -1)) * (1 + rnorm(n, 0, 0.004))
  data.frame(Date     = dates,
             Open     = open,
             High     = pmax(open, close) * (1 + abs(rnorm(n, 0, 0.006))),
             Low      = pmin(open, close) * (1 - abs(rnorm(n, 0, 0.006))),
             Close    = close,
             Volume   = round(runif(n, 2e7, 8e7)),
             Adjusted = close)
}

# Days of extra history to download before the selected start date, so the
# long moving average already has values on the first visible day.
warmup_days <- function(long_period, time_frame) {
  days_per_bar <- c(Daily = 1.5, Weekly = 7.5, Monthly = 31)[[time_frame]]
  ceiling(long_period * days_per_bar) + 30
}

# Full pipeline: time frame -> indicators -> trading signals -> date filter
prepare_chart_data <- function(df, time_frame, date_from, date_to,
                               ma_short, ma_long, rsi_period,
                               rules, rsi_low, rsi_high) {
  df <- to_timeframe(df, time_frame)
  df <- add_indicators(df, sma_short = ma_short, sma_long = ma_long,
                       rsi_period = rsi_period)
  df <- add_trading_signals(df, rules = rules, rsi_low = rsi_low, rsi_high = rsi_high)
  filter_by_period(df, date_from, date_to)
}


# =============================================================================
# STEP 2-4 - CHARTS
# =============================================================================
theme_dashboard <- function() {
  theme_minimal(base_size = 13) +
    theme(legend.position = "top",
          legend.title = element_blank(),
          panel.grid.minor = element_blank(),
          plot.title = element_text(face = "bold"))
}

# Price chart with optional moving averages and Buy/Sell annotations
plot_price_chart <- function(df, symbol, chart_type = "Line",
                             show_ma = TRUE, show_signals = TRUE,
                             ma_short = 20, ma_long = 50) {
  bar_width <- 0.35 * as.numeric(median(diff(df$Date)))
  p <- ggplot(df, aes(x = Date))

  # --- chart type ---
  if (chart_type == "Candlestick") {
    df$Direction <- ifelse(df$Close >= df$Open, "Up day", "Down day")
    p <- p +
      geom_segment(data = df, aes(xend = Date, y = Low, yend = High),
                   colour = "grey40", linewidth = 0.3) +
      geom_rect(data = df,
                aes(xmin = Date - bar_width, xmax = Date + bar_width,
                    ymin = pmin(Open, Close), ymax = pmax(Open, Close),
                    fill = Direction), colour = NA) +
      scale_fill_manual(values = c("Up day" = "#2e9d5b", "Down day" = "#d1495b"))
  } else if (chart_type == "Area") {
    floor_value <- min(df$Low, na.rm = TRUE) * 0.98
    p <- p +
      geom_ribbon(aes(ymin = floor_value, ymax = Close),
                  fill = "#4f7cac", alpha = 0.35) +
      geom_line(aes(y = Close), colour = "#2b4c7e", linewidth = 0.7)
  } else {
    p <- p + geom_line(aes(y = Close, colour = "Close"), linewidth = 0.7)
  }

  # --- moving averages overlay (Assignment 5 sma()) ---
  ma_labels <- c(paste0("SMA ", ma_short), paste0("SMA ", ma_long))
  if (show_ma) {
    p <- p +
      geom_line(aes(y = SMA_Short, colour = ma_labels[1]), linewidth = 0.8, na.rm = TRUE) +
      geom_line(aes(y = SMA_Long,  colour = ma_labels[2]), linewidth = 0.8, na.rm = TRUE)
  }
  p <- p + scale_colour_manual(values = setNames(c("#1d232b", "#f08a24", "#7b4fa0"),
                                                 c("Close", ma_labels)))

  # --- trading signal annotations ---
  if (show_signals) {
    signals <- df[df$Signal != "Hold", ]
    if (nrow(signals) > 0) {
      price_span <- diff(range(c(df$Low, df$High), na.rm = TRUE))
      signals$y_mark  <- ifelse(signals$Signal == "Buy",
                                signals$Low - 0.04 * price_span,
                                signals$High + 0.04 * price_span)
      signals$y_label <- ifelse(signals$Signal == "Buy",
                                signals$Low - 0.09 * price_span,
                                signals$High + 0.09 * price_span)
      p <- p +
        geom_point(data = signals[signals$Signal == "Buy", ],
                   aes(y = y_mark), shape = 24, size = 3,
                   fill = "#2e9d5b", colour = "#1d5e37") +
        geom_point(data = signals[signals$Signal == "Sell", ],
                   aes(y = y_mark), shape = 25, size = 3,
                   fill = "#d1495b", colour = "#7a1f2b") +
        geom_text(data = signals, aes(y = y_label, label = Signal),
                  size = 3, fontface = "bold",
                  colour = ifelse(signals$Signal == "Buy", "#1d5e37", "#7a1f2b"))
    }
  }

  p + labs(title = paste(symbol, "-", chart_type, "chart"), x = NULL, y = "Price") +
    theme_dashboard()
}

# RSI panel with overbought / oversold bands
plot_rsi_chart <- function(df, rsi_low = 30, rsi_high = 70) {
  ggplot(df, aes(x = Date, y = RSI)) +
    annotate("rect", xmin = min(df$Date), xmax = max(df$Date),
             ymin = rsi_low, ymax = rsi_high, fill = "#4f7cac", alpha = 0.08) +
    geom_hline(yintercept = c(rsi_low, rsi_high), linetype = "dashed", colour = "grey50") +
    geom_line(colour = "#7b4fa0", linewidth = 0.7, na.rm = TRUE) +
    scale_y_continuous(limits = c(0, 100), breaks = c(0, rsi_low, 50, rsi_high, 100)) +
    labs(title = "RSI", x = NULL, y = NULL) +
    theme_dashboard()
}

# MACD panel: histogram bars plus MACD and signal lines
plot_macd_chart <- function(df) {
  df$Hist_Sign <- ifelse(df$MACD_Hist >= 0, "Positive", "Negative")
  ggplot(df, aes(x = Date)) +
    geom_col(aes(y = MACD_Hist, fill = Hist_Sign), alpha = 0.6) +
    geom_line(aes(y = MACD, colour = "MACD"), linewidth = 0.7) +
    geom_line(aes(y = MACD_Signal, colour = "Signal"), linewidth = 0.7) +
    geom_hline(yintercept = 0, colour = "grey50") +
    scale_fill_manual(values = c(Positive = "#2e9d5b", Negative = "#d1495b"), guide = "none") +
    scale_colour_manual(values = c(MACD = "#2b4c7e", Signal = "#f08a24")) +
    labs(title = "MACD", x = NULL, y = NULL) +
    theme_dashboard()
}

# Volume panel
plot_volume_chart <- function(df) {
  df$Direction <- ifelse(df$Close >= df$Open, "Up", "Down")
  ggplot(df, aes(x = Date, y = Volume / 1e6, fill = Direction)) +
    geom_col(alpha = 0.8) +
    scale_fill_manual(values = c(Up = "#2e9d5b", Down = "#d1495b"), guide = "none") +
    labs(title = "Volume (millions)", x = NULL, y = NULL) +
    theme_dashboard()
}
