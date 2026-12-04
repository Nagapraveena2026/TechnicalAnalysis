# Assignment 6: Portfolio Dashboard (Cover Page)

| | |
|---|---|
| **Name** | NagaPraveena Uppari |
| **Course** | BDA400: Data Science Tools and Techniques |
| **Assignment** | Assignment 6: Technical Analysis using R, Visualization Phase |
| **Repository** | https://github.com/Nagapraveena2026/TechnicalAnalysis/tree/main/Assignment6 |

## Project description

An interactive R Shiny dashboard for the stocks in my portfolio. It fetches historical prices from Yahoo Finance (or an uploaded CSV, or offline sample data), shows them as a line, candlestick or area chart for a chosen date range and time frame (daily, weekly, monthly), and overlays technical indicators that can be switched on and off: moving averages, RSI, MACD and volume.

Trading rules (moving average crossover, RSI leaving oversold/overbought, MACD crossing its signal line) generate Buy, Sell and Hold signals with adjustable parameters. Buy and Sell signals are annotated on the price chart, listed in a table, and back-tested against buy-and-hold.

All indicators use the base R functions I wrote in Assignment 5 (`../Assignment5`).

## How to run

```r
install.packages(c("shiny", "ggplot2", "quantmod"))   # once
shiny::runApp("Assignment6")                          # from the TechnicalAnalysis folder
```

Or open `app.R` in RStudio and click **Run App**. The `Assignment2` and `Assignment5` folders must be next to `Assignment6`.

| File | Purpose |
|------|---------|
| `app.R` | Shiny UI and server, organised by assignment step |
| `dashboard_functions.R` | Data loading (Yahoo, CSV, sample) and ggplot2 chart functions |
| `sample_prices.csv` | Synthetic price file for trying the CSV upload option |
