# TechnicalAnalysis

BDA400 (Data Science Tools and Techniques) course project by NagaPraveena Uppari: a three-stage technical analysis of a stock portfolio in R.

| Folder | Stage | Contents |
|--------|-------|----------|
| [`Assignment2/`](Assignment2) | Preliminary stage | Portfolio file, data import with quantmod, basic statistics, tables and charts |
| [`Assignment5/`](Assignment5) | Development phase | Nine technical indicators written in base R, tests, filters and trading rules |
| [`Assignment6/`](Assignment6) | Visualization phase | R Shiny portfolio dashboard |

## Setup

```r
install.packages(c("quantmod", "TTR", "shiny", "ggplot2"))
```

Set the working directory to the folder of the assignment you want to run.

## Assignment 2

```r
source("main.R")
```

| File | Purpose |
|------|---------|
| `portfolio.txt` | Stock symbols, one per line |
| `stock_functions.R` | `read_portfolio()`, `load_stock_data()`, `calculate_statistics()`, `calculate_all_statistics()` |
| `display_stocks.R` | Table and chart functions for the imported data and statistics |
| `main.R` | Runs the full workflow |

## Assignment 5

```r
source("test_indicators.R")   # runs the examples and 40 checks (39 + TTR cross-check)
source("run_portfolio.R")     # applies the indicators to the portfolio
```

One file per indicator: `sma.R`, `ema.R`, `macd.R`, `stdev.R`, `linreg.R`, `rsi.R`, `stoch_rsi.R`, `crossover.R`, `crossunder.R`. Only base R is used.

## Assignment 6

```r
shiny::runApp("Assignment6")   # from this folder
```

See [`Assignment6/README.md`](Assignment6/README.md) for the cover page and description.

Data source: Yahoo Finance via `quantmod::getSymbols()`.
