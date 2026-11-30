# Assignment 5: Development Phase

Technical indicators written in base R, with no libraries.

## Files

* `sma.R`, `ema.R`, `macd.R`, `stdev.R`, `linreg.R`, `rsi.R`, `stoch_rsi.R`, `crossover.R`, `crossunder.R` one file per indicator
* `test_indicators.R` runs a test for every indicator

## How to Run

1. Keep all files in one folder.
2. In RStudio, set the working directory to that folder.
3. Open `test_indicators.R` and click Source.
4. To use one indicator, run for example `source("sma.R")` then `sma(c(1, 2, 3, 4, 5), 3)`.
