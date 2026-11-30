# analysis_functions.R

library(quantmod)

#  1. LOAD DATA 

# Returns a named list with one data frame per symbol.
load_stock_data <- function(file = "portfolio.txt",
                            from = "2025-01-01",
                            to = "2025-12-31") {
  if (!file.exists(file)) stop("Cannot find ", file, ". Check your working directory.")

  # Read symbols, one per line, and drop blank lines and comments
  symbols <- trimws(readLines(file, warn = FALSE))
  symbols <- symbols[symbols != "" & !startsWith(symbols, "#")]

  stocks <- list()
  for (s in symbols) {
    # Download one symbol, skipping it with a message if it fails
    xts_data <- tryCatch(
      suppressWarnings(getSymbols(s, src = "yahoo", from = from, to = to,
                                  auto.assign = FALSE)),
      error = function(e) {
        message("Could not download ", s, ": ", conditionMessage(e))
        NULL
      }
    )
    if (is.null(xts_data) || nrow(xts_data) == 0) next

    # Convert to a plain data frame with clean column names
    df <- data.frame(Date = zoo::index(xts_data), zoo::coredata(xts_data))
    names(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
    stocks[[s]] <- df
  }

  if (length(stocks) == 0) stop("No data loaded. Check your internet connection and symbols.")
  return(stocks)
}

#  2. STATISTICS 

# Mode of the closing prices, rounded to the nearest dollar because
# exact prices almost never repeat
get_mode <- function(x) {
  x <- round(x)
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# Simple moving average using base R, NA for the first period minus 1 days
calculate_sma <- function(x, period = 20) {
  as.numeric(stats::filter(x, rep(1 / period, period), sides = 1))
}

# Calculate statistics for one stock data frame
calculate_statistics <- function(df, sma_period = 20) {
  close <- df$Close
  list(
    mean   = mean(close),
    median = median(close),
    mode   = get_mode(close),
    sd     = sd(close),
    sma    = calculate_sma(close, sma_period),
    sma_period = sma_period
  )
}

# Turn the list of statistics into one tidy data frame
statistics_table <- function(stats_list) {
  rows <- lapply(names(stats_list), function(s) {
    x <- stats_list[[s]]
    data.frame(
      Symbol     = s,
      Mean       = round(x$mean, 2),
      Median     = round(x$median, 2),
      Mode       = x$mode,
      Std_Dev    = round(x$sd, 2),
      Latest_SMA = round(tail(x$sma[!is.na(x$sma)], 1), 2)
    )
  })
  do.call(rbind, rows)
}

#  3. DISPLAY 

# Show the first and last rows of one stock
display_stock_data <- function(df, symbol, n = 5) {
  cat("\n==== ", symbol, ": first and last ", n, " rows ====\n", sep = "")
  print(head(df, n), row.names = FALSE)
  cat("...\n")
  print(tail(df, n), row.names = FALSE)
  cat("Rows:", nrow(df), "| From", as.character(min(df$Date)),
      "to", as.character(max(df$Date)), "\n")
}

# Yahoo Finance style quote summary for all stocks
quote_summary <- function(stocks) {
  rows <- lapply(names(stocks), function(s) {
    d <- stocks[[s]]
    n <- nrow(d)
    last <- d$Close[n]
    prev <- d$Close[n - 1]
    data.frame(
      Symbol     = s,
      Last_Close = round(last, 2),
      Change     = round(last - prev, 2),
      Change_Pct = round((last - prev) / prev * 100, 2),
      Day_Low    = round(d$Low[n], 2),
      Day_High   = round(d$High[n], 2),
      Period_Low = round(min(d$Low), 2),
      Period_High = round(max(d$High), 2),
      Volume     = d$Volume[n]
    )
  })
  do.call(rbind, rows)
}

# Line chart of closing price with its moving average
plot_price_sma <- function(df, sma, symbol) {
  plot(df$Date, df$Close, type = "l", lwd = 2, col = "black",
       main = symbol, xlab = "Date", ylab = "Close Price")
  lines(df$Date, sma, col = "red", lwd = 2)
  legend("topleft", legend = c("Close", "20 day SMA"),
         col = c("black", "red"), lwd = 2, bty = "n", cex = 0.8)
}

# Candlestick chart with volume and moving average, like Yahoo Finance
plot_candlestick <- function(df, symbol, sma_period = 20) {
  x <- xts::xts(df[, c("Open", "High", "Low", "Close", "Volume")], order.by = df$Date)
  chartSeries(x, name = symbol, theme = chartTheme("white"),
              subset = "last 6 months",
              TA = paste0("addVo();addSMA(n=", sma_period, ")"))
}
