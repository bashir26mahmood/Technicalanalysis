# Stochastic RSI (StochRSI), base R only
# This function uses rsi() and sma(), so rsi.R and sma.R must be in the same folder
if (!exists("rsi", mode = "function")) source("rsi.R")
if (!exists("sma", mode = "function")) source("sma.R")

stoch_rsi <- function(data, period, k_period, d_period) {
  # Calculate the RSI
  rsi_values <- rsi(data, period)

  # Keep only the real RSI values, the first 'period' values are NA
  rsi_valid <- rsi_values[!is.na(rsi_values)]
  if (length(rsi_valid) < k_period + d_period - 1) {
    stop("Not enough data for the chosen period, k_period and d_period")
  }

  # Calculate the StochRSI
  min_rsi <- min(rsi_valid)
  max_rsi <- max(rsi_valid)
  stoch_values <- (rsi_valid - min_rsi) / (max_rsi - min_rsi)

  # Calculate the %K line (StochRSI smoothed)
  k_line <- sma(stoch_values, k_period)

  # Calculate the %D line (simple moving average of %K)
  d_line <- sma(k_line, d_period)

  # Return the %K and %D lines as a list
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
