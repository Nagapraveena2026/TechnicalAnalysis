# =============================================================================
# app.R - Portfolio Dashboard (R Shiny)
# BDA400 Assignment 6: Technical Analysis using R, Visualization Phase
# Author: NagaPraveena Uppari
#
# Run: open this file in RStudio and click "Run App", or in the Console:
#        shiny::runApp("Assignment6")      (from the repository folder)
# Needs: shiny, ggplot2, quantmod. The indicators come from ../Assignment5.
#
# Sections follow the assignment steps:
#   Step 1 - Data collection and setup      (data source, symbol, fetching)
#   Step 2 - Visualizing stock data         (widgets, line/candlestick/area)
#   Step 3 - Overlay technical indicators   (MA, RSI, MACD on/off)
#   Step 4 - Trading rules and annotations  (Buy/Sell/Hold signals on chart)
# =============================================================================

# ---- Step 1: Install and load the packages -------------------------------------
# install.packages(c("shiny", "ggplot2", "quantmod"))   # run once
library(shiny)
library(ggplot2)
library(quantmod)

source("dashboard_functions.R")

portfolio_symbols <- tryCatch(read_portfolio("../Assignment2/portfolio.txt"),
                              error = function(e) c("AAPL", "MSFT", "GOOGL"))


# =============================================================================
# USER INTERFACE
# =============================================================================
ui <- fluidPage(
  tags$head(tags$style(HTML("
    body { background: #f4f6f9; }
    .well { background: #ffffff; border: 1px solid #dde3ea; }
    .kpi { background: #ffffff; border: 1px solid #dde3ea; border-radius: 8px;
           padding: 10px 14px; margin-bottom: 12px; }
    .kpi .label { color: #5a6b7d; font-size: 12px; text-transform: uppercase; }
    .kpi .value { font-size: 22px; font-weight: 700; color: #1d232b; }
    .up { color: #2e9d5b !important; } .down { color: #d1495b !important; }
    .sig-Buy { color: #2e9d5b !important; } .sig-Sell { color: #d1495b !important; }
    h4 { color: #1f3a5f; margin-top: 18px; }
  "))),

  titlePanel("Portfolio Technical Analysis Dashboard"),

  sidebarLayout(
    sidebarPanel(
      width = 3,

      # ---- Step 1: data source and symbol ----
      h4("1. Data"),
      selectInput("data_source", "Data source:",
                  choices = c("Yahoo Finance (live)" = "yahoo",
                              "Upload CSV file"      = "csv",
                              "Sample data (offline)" = "sample")),
      conditionalPanel(
        "input.data_source == 'yahoo'",
        selectInput("symbol", "Stock symbol:",
                    choices = c(portfolio_symbols, "Other..." = "other")),
        conditionalPanel(
          "input.symbol == 'other'",
          textInput("custom_symbol", "Enter a Yahoo symbol:", value = "NVDA")
        )
      ),
      conditionalPanel(
        "input.data_source == 'csv'",
        fileInput("csv_file", "CSV with Date, Open, High, Low, Close, Volume:",
                  accept = ".csv")
      ),

      # ---- Step 2: interactive widgets ----
      h4("2. Chart"),
      dateRangeInput("date_range", "Select Date Range:",
                     start = Sys.Date() - 365, end = Sys.Date(), max = Sys.Date()),
      selectInput("time_frame", "Select Time Frame:",
                  choices = c("Daily", "Weekly", "Monthly")),
      radioButtons("chart_type", "Chart type:",
                   choices = c("Line", "Candlestick", "Area"), inline = TRUE),

      # ---- Step 3: indicator overlays ----
      h4("3. Indicators"),
      checkboxGroupInput("technical_indicators", "Show:",
                         choices = c("Moving Averages", "RSI", "MACD", "Volume"),
                         selected = c("Moving Averages", "RSI", "MACD")),
      fluidRow(
        column(6, numericInput("ma_short", "Short SMA", 20, min = 2, max = 100)),
        column(6, numericInput("ma_long",  "Long SMA",  50, min = 5, max = 250))
      ),
      numericInput("rsi_period", "RSI period", 14, min = 2, max = 50),

      # ---- Step 4: trading rules ----
      h4("4. Trading rules"),
      checkboxGroupInput("rules", "Generate signals from:",
                         choices = c("Moving average crossover" = "ma_cross",
                                     "RSI leaving oversold / overbought" = "rsi",
                                     "MACD crossing its signal line" = "macd"),
                         selected = "ma_cross"),
      fluidRow(
        column(6, numericInput("rsi_low",  "Oversold",   30, min = 5,  max = 50)),
        column(6, numericInput("rsi_high", "Overbought", 70, min = 50, max = 95))
      ),
      checkboxInput("show_signals", "Annotate Buy/Sell signals on the chart", TRUE),

      actionButton("refresh", "Fetch / refresh data", class = "btn-primary",
                   width = "100%")
    ),

    mainPanel(
      width = 9,
      uiOutput("kpis"),
      tabsetPanel(
        tabPanel("Chart",
                 plotOutput("stock_chart", height = "430px"),
                 conditionalPanel("input.technical_indicators.indexOf('RSI') > -1",
                                  plotOutput("rsi_chart", height = "200px")),
                 conditionalPanel("input.technical_indicators.indexOf('MACD') > -1",
                                  plotOutput("macd_chart", height = "220px")),
                 conditionalPanel("input.technical_indicators.indexOf('Volume') > -1",
                                  plotOutput("volume_chart", height = "180px"))),
        tabPanel("Signals",
                 h4("Trading signals in the selected period"),
                 tableOutput("signal_table"),
                 h4("Back-test of the selected rules"),
                 p("Buys on a Buy signal, sells on the next Sell signal, one position at a time, no trading costs."),
                 tableOutput("backtest_table")),
        tabPanel("Data",
                 h4("Latest rows with indicator values"),
                 tableOutput("data_table")),
        tabPanel("About",
                 h4("How the signals work"),
                 tags$ul(
                   tags$li(strong("Moving average crossover: "),
                           "Buy when the short SMA crosses above the long SMA, Sell when it crosses below, otherwise Hold."),
                   tags$li(strong("RSI: "),
                           "Buy when RSI rises back above the oversold level, Sell when it falls back below the overbought level."),
                   tags$li(strong("MACD: "),
                           "Buy when the MACD line crosses above its signal line, Sell when it crosses below."),
                   tags$li("If two rules disagree on the same bar, the signal is Hold.")),
                 p("All indicators are calculated with the base R functions written in Assignment 5 (sma, ema, macd, rsi, stoch_rsi, crossover, crossunder)."),
                 p("This dashboard is a learning project, not financial advice."))
      )
    )
  )
)


# =============================================================================
# SERVER
# =============================================================================
server <- function(input, output, session) {

  # ---- Step 1: fetch historical data -----------------------------------------
  selected_symbol <- reactive({
    if (input$data_source == "sample") return("SAMPLE")
    if (input$data_source == "csv") {
      return(if (is.null(input$csv_file)) "CSV" else tools::file_path_sans_ext(input$csv_file$name))
    }
    if (input$symbol == "other") toupper(trimws(input$custom_symbol)) else input$symbol
  })

  # A typed symbol is fetched 1 second after the user stops typing
  custom_symbol_typed <- debounce(reactive(input$custom_symbol), 1000)

  raw_data <- eventReactive(
    list(input$refresh, input$data_source, input$symbol, custom_symbol_typed(),
         input$csv_file, input$date_range, input$time_frame, input$ma_long),
    {
      validate(need(input$date_range[1] < input$date_range[2],
                    "The start date must be before the end date."))
      if (input$data_source == "yahoo") {
        validate(need(nchar(selected_symbol()) > 0, "Enter a stock symbol."))
      }
      if (input$data_source == "csv") {
        validate(need(!is.null(input$csv_file), "Upload a CSV file to start."))
      }
      from <- input$date_range[1] - warmup_days(input$ma_long, input$time_frame)
      to   <- input$date_range[2]

      withProgress(message = paste("Loading", selected_symbol(), "..."), value = 0.5, {
        result <- tryCatch({
          switch(input$data_source,
                 yahoo  = fetch_yahoo(selected_symbol(), from, to),
                 csv    = read_price_csv(input$csv_file$datapath),
                 sample = sample_stock_data(from, to))
        }, error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = 8)
          NULL
        })
      })
      validate(need(!is.null(result) && nrow(result) > 0,
                    "No data could be loaded. Try another symbol, date range or data source."))
      # Remember which symbol this data belongs to, so the labels always match
      attr(result, "symbol") <- selected_symbol()
      result
    },
    ignoreNULL = FALSE
  )
  loaded_symbol <- reactive(attr(raw_data(), "symbol"))

  # ---- Steps 2-4: time frame, indicators, signals, date filter ----------------
  chart_data <- reactive({
    validate(need(input$ma_short < input$ma_long,
                  "The short SMA period must be smaller than the long SMA period."),
             need(input$rsi_low < input$rsi_high,
                  "The oversold level must be below the overbought level."))
    df <- prepare_chart_data(raw_data(), input$time_frame,
                             input$date_range[1], input$date_range[2],
                             ma_short = input$ma_short, ma_long = input$ma_long,
                             rsi_period = input$rsi_period,
                             rules = input$rules,
                             rsi_low = input$rsi_low, rsi_high = input$rsi_high)
    validate(need(nrow(df) >= 3,
                  "Not enough bars in this date range for the selected time frame."))
    df
  })

  # ---- Summary boxes ------------------------------------------------------------
  output$kpis <- renderUI({
    df <- chart_data()
    last <- df[nrow(df), ]
    prev <- df[max(1, nrow(df) - 1), ]
    change_pct <- 100 * (last$Close / prev$Close - 1)
    period_pct <- 100 * (last$Close / df$Close[1] - 1)
    last_signal <- tail(df$Signal[df$Signal != "Hold"], 1)
    if (length(last_signal) == 0) last_signal <- "Hold"

    kpi <- function(label, value, class = "") {
      column(3, div(class = "kpi", div(class = "label", label),
                    div(class = paste("value", class), value)))
    }
    fluidRow(
      kpi(paste(loaded_symbol(), "close"),
          sprintf("%.2f (%+.2f%%)", last$Close, change_pct),
          if (change_pct >= 0) "up" else "down"),
      kpi("Change in period", sprintf("%+.1f%%", period_pct),
          if (period_pct >= 0) "up" else "down"),
      kpi(paste0("RSI (", input$rsi_period, ")"),
          if (is.na(last$RSI)) "n/a" else sprintf("%.1f", last$RSI)),
      kpi("Latest signal", last_signal, paste0("sig-", last_signal))
    )
  })

  # ---- Step 2 + 3 + 4: main price chart ------------------------------------------
  output$stock_chart <- renderPlot({
    plot_price_chart(chart_data(), loaded_symbol(),
                     chart_type   = input$chart_type,
                     show_ma      = "Moving Averages" %in% input$technical_indicators,
                     show_signals = input$show_signals,
                     ma_short     = input$ma_short,
                     ma_long      = input$ma_long)
  })

  # ---- Step 3: indicator panels (each can be switched on and off) ---------------
  output$rsi_chart <- renderPlot({
    req("RSI" %in% input$technical_indicators)
    plot_rsi_chart(chart_data(), input$rsi_low, input$rsi_high)
  })
  output$macd_chart <- renderPlot({
    req("MACD" %in% input$technical_indicators)
    plot_macd_chart(chart_data())
  })
  output$volume_chart <- renderPlot({
    req("Volume" %in% input$technical_indicators)
    plot_volume_chart(chart_data())
  })

  # ---- Step 4: signal table and back-test ----------------------------------------
  output$signal_table <- renderTable({
    df <- chart_data()
    signals <- df[df$Signal != "Hold", c("Date", "Close", "SMA_Short", "SMA_Long", "RSI", "Signal")]
    validate(need(nrow(signals) > 0, "No Buy or Sell signals in this period with the selected rules."))
    signals$Date <- format(signals$Date)
    signals
  }, digits = 2)

  output$backtest_table <- renderTable({
    backtest_signals(chart_data())
  }, digits = 2)

  output$data_table <- renderTable({
    df <- tail(chart_data(), 15)
    df$Date <- format(df$Date)
    df$Volume <- format(round(df$Volume), big.mark = ",", scientific = FALSE)
    df[, c("Date", "Open", "High", "Low", "Close", "Volume", "SMA_Short", "SMA_Long",
           "MACD", "MACD_Signal", "RSI", "Signal")]
  }, digits = 2)
}

shinyApp(ui, server)
