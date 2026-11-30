# Simple Moving Average (SMA), base R only
sma <- function(data, period) {
  # Check the inputs
  if (!is.numeric(data)) stop("data must be a numeric vector")
  if (!is.numeric(period) || length(period) != 1 || period < 1) {
    stop("period must be a single positive number")
  }

  # Check if the length of data is less than the specified period
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }

  # Initialize a vector to store the SMA values
  sma_values <- numeric(0)

  # Calculate SMA for each window of 'period' data points
  for (i in 1:(length(data) - period + 1)) {
    current_window <- data[i:(i + period - 1)]
    sma_values[i] <- sum(current_window) / period
  }

  return(sma_values)
}
