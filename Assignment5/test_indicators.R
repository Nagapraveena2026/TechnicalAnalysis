# =============================================================================
# test_indicators.R - Runs the examples from the assignment and checks every
# indicator against an independent calculation.
# BDA400 Assignment 5 | NagaPraveena Uppari
#
# Run: set the working directory to this Assignment5 folder, then
#      source("test_indicators.R")
# Every check prints PASS or FAIL; a summary is printed at the end.
# =============================================================================
for (f in c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R",
            "rsi.R", "stoch_rsi.R", "crossover.R", "crossunder.R")) {
  source(f)
}

results <- c()
check <- function(description, condition) {
  ok <- isTRUE(condition)
  results[description] <<- ok
  cat(sprintf("  [%s] %s\n", if (ok) "PASS" else "FAIL", description))
}
raises_error <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
header <- function(title) cat("\n==== ", title, " ", strrep("=", 60 - nchar(title)), "\n", sep = "")

data9 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

# ---- SMA --------------------------------------------------------------------
header("SMA")
sma_result <- sma(data9, period = 3)
print(sma_result)
check("First value is (10 + 12 + 15) / 3", all.equal(sma_result[1], 37 / 3))
check("Length is n - period + 1 = 7", length(sma_result) == 7)
check("Matches stats::filter() moving average",
      all.equal(sma_result, as.numeric(stats::filter(data9, rep(1/3, 3), sides = 1))[3:9]))
check("Error when data is shorter than period", raises_error(sma(1:2, 3)))

# ---- EMA --------------------------------------------------------------------
header("EMA")
ema_result <- ema(data9, period = 3)
print(round(ema_result, 4))
alpha <- 2 / (3 + 1)
check("First EMA equals the first data point", ema_result[1] == data9[1])
check("Second EMA is 10 + (12 - 10) * 0.5 = 11", all.equal(ema_result[2], 11))
check("Matches recursive filter y[i] = a*x[i] + (1-a)*y[i-1]",
      all.equal(ema_result, as.numeric(stats::filter(alpha * data9, 1 - alpha,
                                                        method = "recursive", init = data9[1]))))
check("Same length as data", length(ema_result) == length(data9))

# ---- MACD -------------------------------------------------------------------
header("MACD")
macd_data <- c(100, 105, 110, 115, 120, 125, 130)
macd_result <- macd(macd_data, short_period = 3, long_period = 5, signal_period = 2)
print(lapply(macd_result, round, 4))
check("MACD line = EMA(3) - EMA(5)",
      all.equal(macd_result$macd_line, ema(macd_data, 3) - ema(macd_data, 5)))
check("Signal line = EMA(2) of MACD line",
      all.equal(macd_result$signal_line, ema(macd_result$macd_line, 2)))
check("Histogram = MACD - signal",
      all.equal(macd_result$histogram, macd_result$macd_line - macd_result$signal_line))
check("Rising prices give a positive MACD line (after day 1)",
      all(macd_result$macd_line[-1] > 0))

# ---- Standard deviation -----------------------------------------------------
header("Standard deviation")
stdev_result <- stdev(data9)
print(stdev_result)
n9 <- length(data9)
check("Equals sd(x) * sqrt((n - 1) / n)  (population SD)",
      all.equal(stdev_result, sd(data9) * sqrt((n9 - 1) / n9)))
check("stdev(c(2, 4, 4, 4, 5, 5, 7, 9)) = 2 (textbook example)",
      all.equal(stdev(c(2, 4, 4, 4, 5, 5, 7, 9)), 2))
check("Constant data has SD 0", stdev(c(5, 5, 5)) == 0)

# ---- Linear regression ------------------------------------------------------
header("Linear regression")
lr <- linreg(data9, regressionLength = 5, regressionOffset = 0)
print(lapply(lr, round, 4))
subset_used <- data9[max(1, 9 - 5 + 0):min(9, 9 - 0)]
fit <- lm(subset_used ~ seq_along(subset_used))
check("Slope matches lm()",     all.equal(lr$slope, unname(coef(fit)[2])))
check("Intercept matches lm()", all.equal(lr$intercept, unname(coef(fit)[1])))
check("Predicted values match fitted(lm())",
      all.equal(lr$predicted_values, unname(fitted(fit))))
check("Perfect line y = 3 + 2x (x = 1..10) gives slope 2, intercept 3",
      all.equal(unlist(linreg(3 + 2 * (1:10), 10, 0)[1:2]), c(slope = 2, intercept = 3)))
check("Window follows the pseudocode: length 5, offset 0 uses 6 points",
      length(lr$predicted_values) == 6)
check("Error when regressionLength > n", raises_error(linreg(1:5, 6, 0)))
check("Error when regressionOffset >= regressionLength", raises_error(linreg(1:10, 5, 5)))

# ---- RSI --------------------------------------------------------------------
header("RSI")
rsi_data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
rsi_result <- rsi(rsi_data, period = 5)
print(round(rsi_result, 4))
# Independent calculation of the same algorithm, written differently
d <- diff(rsi_data); g <- pmax(d, 0); l <- pmax(-d, 0)
ag <- mean(g[1:5]); al <- mean(l[1:5]); expected <- rep(NA_real_, 10)
for (i in 6:10) {
  ag <- (ag * 4 + g[i - 1]) / 5; al <- (al * 4 + l[i - 1]) / 5
  expected[i] <- 100 * ag / (ag + al)        # same as 100 - 100 / (1 + ag/al)
}
check("Matches an independent calculation", all.equal(rsi_result, expected))
check("First 5 values are NA", all(is.na(rsi_result[1:5])))
check("All values are between 0 and 100",
      all(rsi_result[!is.na(rsi_result)] >= 0 & rsi_result[!is.na(rsi_result)] <= 100))
check("Prices that only rise give RSI 100", all(rsi(1:20, 5)[6:20] == 100))
check("Prices that only fall give RSI 0",   all(rsi(20:1, 5)[6:20] == 0))

# ---- Stochastic RSI ---------------------------------------------------------
header("Stochastic RSI")
set.seed(5)
prices <- 100 + cumsum(rnorm(60))
st <- stoch_rsi(prices, period = 14, k_period = 3, d_period = 3)
print(lapply(st, function(v) round(tail(v, 5), 4)))
check("%K length = n - k_period + 1", length(st$k_line) == 60 - 3 + 1)
check("%D length = length(%K) - d_period + 1", length(st$d_line) == length(st$k_line) - 3 + 1)
check("%K values are between 0 and 1",
      all(st$k_line[!is.na(st$k_line)] >= 0 & st$k_line[!is.na(st$k_line)] <= 1))
check("%D is the 3-period SMA of %K", all.equal(st$d_line, sma(st$k_line, 3)))
cat("  Assignment example (10 values, RSI period 14) is too short:\n")
short <- withCallingHandlers(stoch_rsi(rsi_data, 14, 3, 3),
                             warning = function(w) { cat("  warning:", conditionMessage(w), "\n"); invokeRestart("muffleWarning") })
check("Too-short data returns NA instead of crashing", is.na(short$k_line))

# ---- Crossover --------------------------------------------------------------
header("Crossover")
arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
co <- crossover(arr1, arr2)
print(co)
check("Assignment example: 'Up' at point 4 only",
      identical(co, c("None", "None", "None", "Up", "None", "None", "None", "None", "None")))
check("Swapped inputs give 'Down' at point 4",
      crossover(arr2, arr1)[4] == "Down")
check("Touching then crossing counts (<= rule)",
      identical(crossover(c(1, 2, 3), c(2, 2, 2)), c("None", "None", "Up")))
check("NA values give 'None'", crossover(c(NA, 1, 3), c(2, 2, 2))[2] == "None")
check("Error on different lengths", raises_error(crossover(1:3, 1:4)))

# ---- Crossunder -------------------------------------------------------------
header("Crossunder")
cu <- crossunder(arr2, arr1)
print(cu)
check("arr2 crosses under arr1 at point 4",
      identical(cu, c("None", "False", "False", "True", "False", "False", "False", "False", "False")))
check("Assignment example has no crossunder",
      !any(crossunder(arr1, arr2) == "True"))
check("Error on different lengths", raises_error(crossunder(1:3, 1:4)))

# ---- Optional: compare with the TTR package --------------------------------
if (requireNamespace("TTR", quietly = TRUE)) {
  header("Cross-check with TTR (optional)")
  check("sma() matches TTR::SMA()",
        all.equal(sma(prices, 10), as.numeric(TTR::SMA(prices, 10))[10:60]))
  cat("  Note: TTR::EMA() and TTR::RSI() start differently (TTR seeds the EMA\n",
      "  with an SMA), so they are not expected to match the assignment pseudocode.\n")
}

# ---- Summary ----------------------------------------------------------------
cat("\n", sum(results), " of ", length(results), " checks passed.\n", sep = "")
