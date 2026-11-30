# Assignment 6: Portfolio Dashboard

An R Shiny dashboard that charts stock prices, overlays technical indicators, and marks Buy and Sell signals.

## Files

* `app.R` the whole app, in sections that follow the assignment steps
* `portfolio.txt` symbols for the drop down, one per line
* `COVER.md` cover page

## How to Run

1. Open `app.R` in RStudio.
2. Click Run App. Missing packages install on the first run.
3. Pick a symbol, date range, time frame and chart type, then tick the indicators you want.

## Features

* Chart types: candlestick, line and area
* Time frames: daily, weekly and monthly
* Indicators with on and off toggles: moving averages, RSI and MACD, with adjustable periods
* Three trading rules: moving average crossover, RSI thresholds and MACD crossover
* Buy and Sell markers on the chart, optional Hold labels, a signal table and summary boxes
* Error messages for bad symbols or settings, and a simulated demo data option
* PNG download of the chart

## Note on the Sample Code

The assignment sample uses `geom_ma`, `geom_rsi` and `geom_macd`, which do not exist in ggplot2. The indicators here are calculated with the TTR package and drawn with regular ggplot2 layers, and RSI and MACD are stacked under the price chart with patchwork.
