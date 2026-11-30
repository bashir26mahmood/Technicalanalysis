# Assignment 6: Portfolio Dashboard (R Shiny)
# Technical Analysis using R, Visualization Phase

# STEP 1: DATA COLLECTION AND SETUP

# Install any missing packages, then load them
required_pkgs <- c("shiny", "ggplot2", "quantmod", "TTR", "xts", "patchwork")
missing_pkgs <- required_pkgs[!required_pkgs %in% rownames(installed.packages())]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)

library(shiny)
library(ggplot2)
library(quantmod)
library(patchwork)

# Stock symbols for the drop down: read portfolio.txt if it exists
default_symbols <- c("AAPL", "MSFT", "GOOGL", "AMZN", "TSLA")
portfolio_symbols <- function(file = "portfolio.txt") {
  if (file.exists(file)) {
    s <- trimws(readLines(file, warn = FALSE))
    s <- toupper(s[s != "" & !startsWith(s, "#")])
    if (length(s) > 0) return(s)
  }
  default_symbols
}

# Download history from Yahoo Finance. Returns NULL if anything goes wrong.
fetch_yahoo <- function(symbol, from, to = Sys.Date()) {
  x <- tryCatch(
    suppressWarnings(getSymbols(symbol, src = "yahoo", from = from, to = to,
                                auto.assign = FALSE)),
    error = function(e) NULL
  )
  if (is.null(x) || nrow(x) < 30) return(NULL)
  df <- data.frame(Date = as.Date(zoo::index(x)), zoo::coredata(x))
  names(df) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
  # Handle missing data: drop rows without a full price record
  df[complete.cases(df[, c("Open", "High", "Low", "Close")]), ]
}

# Simulated prices so the dashboard still works offline or if Yahoo blocks us.
# The same symbol always gives the same data.
make_demo_data <- function(symbol, from, to = Sys.Date()) {
  dates <- seq(as.Date(from), as.Date(to), by = "day")
  dates <- dates[!format(dates, "%u") %in% c("6", "7")]   # weekdays only
  n <- length(dates)
  set.seed(sum(utf8ToInt(symbol)))
  close <- 100 * exp(cumsum(rnorm(n, 0.0004, 0.015)))
  open  <- c(close[1], head(close, -1)) * (1 + rnorm(n, 0, 0.003))
  high  <- pmax(open, close) * (1 + abs(rnorm(n, 0, 0.006)))
  low   <- pmin(open, close) * (1 - abs(rnorm(n, 0, 0.006)))
  data.frame(Date = dates, Open = round(open, 2), High = round(high, 2),
             Low = round(low, 2), Close = round(close, 2),
             Volume = round(runif(n, 1e6, 5e6)), Adjusted = round(close, 2))
}

# Roll daily data up to weekly or monthly bars
aggregate_timeframe <- function(df, frame) {
  if (frame == "Daily") return(df)
  x <- xts::xts(df[, c("Open", "High", "Low", "Close", "Volume")], order.by = df$Date)
  period <- if (frame == "Weekly") "weeks" else "months"
  y <- xts::to.period(x, period = period, indexAt = "endof")
  out <- data.frame(Date = as.Date(zoo::index(y)), zoo::coredata(y))
  names(out) <- c("Date", "Open", "High", "Low", "Close", "Volume")
  out
}


# STEP 3 (helpers): TECHNICAL INDICATORS

# Add moving averages, RSI and MACD columns to the data
add_indicators <- function(df, p) {
  df$SMA_short <- as.numeric(TTR::SMA(df$Close, n = p$ma_short))
  df$SMA_long  <- as.numeric(TTR::SMA(df$Close, n = p$ma_long))
  df$RSI       <- as.numeric(TTR::RSI(df$Close, n = p$rsi_period))
  m <- TTR::MACD(df$Close, nFast = p$macd_fast, nSlow = p$macd_slow, nSig = p$macd_signal)
  df$MACD        <- as.numeric(m[, "macd"])
  df$MACD_signal <- as.numeric(m[, "signal"])
  df$MACD_hist   <- df$MACD - df$MACD_signal
  df
}


# STEP 4 (helpers): TRADING RULES

# TRUE at the bar where series a moves from at or below b to above b
cross_up <- function(a, b) {
  n <- length(a); out <- rep(FALSE, n)
  if (n > 1) {
    i <- 2:n
    ok <- !is.na(a[i]) & !is.na(b[i]) & !is.na(a[i - 1]) & !is.na(b[i - 1])
    out[i] <- ok & a[i] > b[i] & a[i - 1] <= b[i - 1]
  }
  out
}
# TRUE at the bar where series a moves from at or above b to below b
cross_down <- function(a, b) {
  n <- length(a); out <- rep(FALSE, n)
  if (n > 1) {
    i <- 2:n
    ok <- !is.na(a[i]) & !is.na(b[i]) & !is.na(a[i - 1]) & !is.na(b[i - 1])
    out[i] <- ok & a[i] < b[i] & a[i - 1] >= b[i - 1]
  }
  out
}

# Give every bar a Buy, Sell or Hold signal using the chosen rule
generate_signals <- function(df, rule, p) {
  n <- nrow(df)
  if (rule == "ma") {
    # Buy when the short MA crosses above the long MA, Sell when it crosses below
    buy  <- cross_up(df$SMA_short, df$SMA_long)
    sell <- cross_down(df$SMA_short, df$SMA_long)
  } else if (rule == "rsi") {
    # Buy when RSI climbs back above the oversold level,
    # Sell when RSI falls back below the overbought level
    buy  <- cross_up(df$RSI, rep(p$rsi_low, n))
    sell <- cross_down(df$RSI, rep(p$rsi_high, n))
  } else {
    # Buy when the MACD line crosses above its signal line, Sell when it crosses below
    buy  <- cross_up(df$MACD, df$MACD_signal)
    sell <- cross_down(df$MACD, df$MACD_signal)
  }
  df$Signal <- ifelse(buy, "Buy", ifelse(sell, "Sell", "Hold"))
  df
}

rule_names <- c(ma = "Moving average crossover", rsi = "RSI thresholds", macd = "MACD crossover")


# STEP 2 AND 3 (helpers): CHART BUILDING WITH GGPLOT2


build_price_panel <- function(d, chart_type, inds, p, show_signals, show_hold,
                              frame, symbol, demo) {
  bar_w <- switch(frame, Daily = 0.7, Weekly = 4, Monthly = 18)
  g <- ggplot(d, aes(x = Date))

  #  chart type 
  if (chart_type == "Line") {
    g <- g + geom_line(aes(y = Close), color = "#1f3b73", linewidth = 0.8)
  } else if (chart_type == "Area") {
    floor_y <- min(d$Low) * 0.98
    g <- g +
      geom_ribbon(aes(ymin = floor_y, ymax = Close), fill = "#9ec5fe", alpha = 0.6) +
      geom_line(aes(y = Close), color = "#1f3b73", linewidth = 0.7)
  } else {
    d$Direction <- ifelse(d$Close >= d$Open, "Up", "Down")
    g <- g +
      geom_linerange(data = d, aes(ymin = Low, ymax = High), color = "grey30") +
      geom_rect(data = d, aes(xmin = Date - bar_w / 2, xmax = Date + bar_w / 2,
                              ymin = pmin(Open, Close), ymax = pmax(Open, Close),
                              fill = Direction), color = "grey30", linewidth = 0.2) +
      scale_fill_manual(values = c(Up = "#2e9e5b", Down = "#d64545"), guide = "none")
  }

  #  moving average overlay (toggle) 
  if ("Moving Averages" %in% inds) {
    lab_s <- paste("SMA", p$ma_short)
    lab_l <- paste("SMA", p$ma_long)
    g <- g +
      geom_line(aes(y = SMA_short, color = lab_s), linewidth = 0.9, na.rm = TRUE) +
      geom_line(aes(y = SMA_long,  color = lab_l), linewidth = 0.9, na.rm = TRUE) +
      scale_color_manual(values = setNames(c("#f28e2b", "#8e44ad"), c(lab_s, lab_l)), name = NULL)
  }

  #  Buy and Sell annotations 
  if (show_signals) {
    buys  <- d[d$Signal == "Buy", ]
    sells <- d[d$Signal == "Sell", ]
    if (nrow(buys) > 0) {
      g <- g +
        geom_point(data = buys, aes(y = Low * 0.985), shape = 24, fill = "#1b8a3a",
                   color = "black", size = 3.5) +
        geom_text(data = buys, aes(y = Low * 0.965, label = "Buy"), color = "#1b8a3a",
                  fontface = "bold", size = 3.2)
    }
    if (nrow(sells) > 0) {
      g <- g +
        geom_point(data = sells, aes(y = High * 1.015), shape = 25, fill = "#c62828",
                   color = "black", size = 3.5) +
        geom_text(data = sells, aes(y = High * 1.035, label = "Sell"), color = "#c62828",
                  fontface = "bold", size = 3.2)
    }
    if (show_hold) {
      holds <- d[d$Signal == "Hold", ]
      if (nrow(holds) > 0) {
        g <- g + geom_text(data = holds, aes(y = High * 1.008, label = "Hold"),
                           color = "grey55", size = 2.2, check_overlap = TRUE)
      }
    }
  }

  g +
    scale_x_date(expand = expansion(mult = 0.01)) +
    scale_y_continuous(expand = expansion(mult = 0.08)) +
    labs(title = paste0(symbol, "  |  ", frame, "  |  ", chart_type),
         subtitle = if (demo) "Simulated demo data, not real prices" else NULL,
         x = NULL, y = "Price") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top", plot.title = element_text(face = "bold"))
}

build_rsi_panel <- function(d, p) {
  ggplot(d, aes(x = Date, y = RSI)) +
    annotate("rect", xmin = min(d$Date), xmax = max(d$Date), ymin = p$rsi_high, ymax = 100,
             fill = "#d64545", alpha = 0.08) +
    annotate("rect", xmin = min(d$Date), xmax = max(d$Date), ymin = 0, ymax = p$rsi_low,
             fill = "#2e9e5b", alpha = 0.08) +
    geom_hline(yintercept = c(p$rsi_low, p$rsi_high), linetype = "dashed", color = "grey50") +
    geom_line(color = "#7b3fbf", linewidth = 0.8, na.rm = TRUE) +
    scale_x_date(expand = expansion(mult = 0.01)) +
    scale_y_continuous(limits = c(0, 100)) +
    labs(x = NULL, y = paste0("RSI ", p$rsi_period)) +
    theme_minimal(base_size = 12)
}

build_macd_panel <- function(d, p) {
  ggplot(d, aes(x = Date)) +
    geom_col(aes(y = MACD_hist, fill = MACD_hist >= 0), na.rm = TRUE, alpha = 0.7) +
    scale_fill_manual(values = c("TRUE" = "#2e9e5b", "FALSE" = "#d64545"), guide = "none") +
    geom_line(aes(y = MACD), color = "#1f77b4", linewidth = 0.8, na.rm = TRUE) +
    geom_line(aes(y = MACD_signal), color = "#ff7f0e", linewidth = 0.8, na.rm = TRUE) +
    scale_x_date(expand = expansion(mult = 0.01)) +
    labs(x = NULL, y = paste0("MACD ", p$macd_fast, "/", p$macd_slow, "/", p$macd_signal)) +
    theme_minimal(base_size = 12)
}

# STEP 2: SHINY APP, USER INTERFACE AND WIDGETS

symbols_list <- portfolio_symbols()

ui <- fluidPage(
  tags$head(tags$style(HTML("
    .stat-box { background:#f4f6fa; border-radius:8px; padding:10px 14px; margin-bottom:10px; }
    .stat-box .label { font-size:12px; color:#555; }
    .stat-box .value { font-size:20px; font-weight:bold; }
    .well h4 { margin-top:6px; font-size:15px; }
  "))),
  titlePanel("Portfolio Dashboard"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Data"),
      selectizeInput("symbol", "Stock symbol (type to add another):",
                     choices = symbols_list, selected = symbols_list[1],
                     options = list(create = TRUE)),
      selectInput("source", "Data source:",
                  choices = c("Yahoo Finance", "Demo data (simulated)")),
      dateRangeInput("date_range", "Select Date Range:",
                     start = Sys.Date() - 365, end = Sys.Date(), max = Sys.Date()),
      selectInput("time_frame", "Select Time Frame:",
                  choices = c("Daily", "Weekly", "Monthly")),
      radioButtons("chart_type", "Chart type:",
                   choices = c("Candlestick", "Line", "Area"), inline = TRUE),

      h4("Technical indicators"),
      checkboxGroupInput("indicators", "Overlay on chart:",
                         choices = c("Moving Averages", "RSI", "MACD"),
                         selected = "Moving Averages"),
      conditionalPanel(
        "(input.indicators && input.indicators.indexOf('Moving Averages') > -1) || input.rule == 'ma'",
        numericInput("ma_short", "Short MA period:", 20, min = 2, max = 200),
        numericInput("ma_long", "Long MA period:", 50, min = 3, max = 400)),
      conditionalPanel(
        "(input.indicators && input.indicators.indexOf('RSI') > -1) || input.rule == 'rsi'",
        numericInput("rsi_period", "RSI period:", 14, min = 2, max = 100),
        numericInput("rsi_low", "RSI oversold level:", 30, min = 1, max = 49),
        numericInput("rsi_high", "RSI overbought level:", 70, min = 51, max = 99)),
      conditionalPanel(
        "(input.indicators && input.indicators.indexOf('MACD') > -1) || input.rule == 'macd'",
        numericInput("macd_fast", "MACD fast period:", 12, min = 2, max = 100),
        numericInput("macd_slow", "MACD slow period:", 26, min = 3, max = 200),
        numericInput("macd_signal", "MACD signal period:", 9, min = 2, max = 100)),

      h4("Trading rule"),
      selectInput("rule", "Rule that creates signals:",
                  choices = setNames(names(rule_names), rule_names)),
      checkboxInput("show_signals", "Show Buy and Sell signals", TRUE),
      checkboxInput("show_hold", "Also label Hold bars", FALSE),
      downloadButton("download_png", "Download chart as PNG")
    ),
    mainPanel(
      width = 9,
      fluidRow(
        column(3, uiOutput("box_close")),
        column(3, uiOutput("box_change")),
        column(3, uiOutput("box_signal")),
        column(3, uiOutput("box_counts"))
      ),
      tabsetPanel(
        tabPanel("Chart", plotOutput("stock_chart", height = "auto")),
        tabPanel("Signals", br(), tableOutput("signal_table")),
        tabPanel("About", br(),
                 p("Signals come from simple rules and are for learning only. They are not financial advice."),
                 tags$ul(
                   tags$li("Moving average crossover: Buy when the short average crosses above the long average, Sell when it crosses below."),
                   tags$li("RSI thresholds: Buy when RSI rises back above the oversold level, Sell when it falls back below the overbought level."),
                   tags$li("MACD crossover: Buy when the MACD line crosses above its signal line, Sell when it crosses below."),
                   tags$li("Every other bar is a Hold.")))
      )
    )
  )
)


# SERVER: REACTIVE LOGIC

server <- function(input, output, session) {

  history_start <- as.Date("2018-01-01")
  cache <- new.env()   # remember downloads so changing settings is fast

  #  STEP 1: fetch the data, with error handling 
  raw_data <- reactive({
    req(input$symbol)
    symbol <- toupper(trimws(input$symbol))
    key <- paste(symbol, input$source)
    if (!is.null(cache[[key]])) return(cache[[key]])

    if (input$source == "Yahoo Finance") {
      df <- fetch_yahoo(symbol, history_start)
      if (is.null(df)) {
        showNotification(paste("Could not download", symbol,
                               "from Yahoo Finance. Check the symbol or your connection, or try the demo data."),
                         type = "error", duration = 8)
      }
    } else {
      df <- make_demo_data(symbol, history_start)
    }
    validate(need(!is.null(df), paste("No data available for", symbol)))
    cache[[key]] <- df
    df
  })

  params <- reactive({
    req(input$ma_short, input$ma_long, input$rsi_period, input$rsi_low, input$rsi_high,
        input$macd_fast, input$macd_slow, input$macd_signal)
    validate(
      need(input$ma_short < input$ma_long, "The short MA period must be smaller than the long MA period."),
      need(input$macd_fast < input$macd_slow, "The MACD fast period must be smaller than the slow period."),
      need(input$rsi_low < input$rsi_high, "The RSI oversold level must be below the overbought level.")
    )
    list(ma_short = input$ma_short, ma_long = input$ma_long, rsi_period = input$rsi_period,
         rsi_low = input$rsi_low, rsi_high = input$rsi_high, macd_fast = input$macd_fast,
         macd_slow = input$macd_slow, macd_signal = input$macd_signal)
  })

  #  STEPS 3 AND 4: indicators and signals on the full history 
  analysis <- reactive({
    p <- params()
    d <- aggregate_timeframe(raw_data(), input$time_frame)
    validate(need(nrow(d) > max(p$ma_long, p$macd_slow + p$macd_signal, p$rsi_period) + 5,
                  "Not enough data for these periods. Try Daily data or smaller periods."))
    d <- add_indicators(d, p)
    generate_signals(d, input$rule, p)
  })

  #  STEP 2: filter by the selected date range 
  view_data <- reactive({
    validate(need(input$date_range[1] < input$date_range[2], "The start date must be before the end date."))
    d <- analysis()
    d <- d[d$Date >= input$date_range[1] & d$Date <= input$date_range[2], ]
    validate(need(nrow(d) >= 5, "Too few bars in this date range. Widen the range or use Daily data."))
    d
  })

  #  the combined chart 
  chart_plot <- reactive({
    d <- view_data()
    p <- params()
    demo <- input$source != "Yahoo Finance"
    plots <- list(build_price_panel(d, input$chart_type, input$indicators, p,
                                    input$show_signals, input$show_hold,
                                    input$time_frame, toupper(trimws(input$symbol)), demo))
    heights <- 3
    if ("RSI" %in% input$indicators)  { plots <- c(plots, list(build_rsi_panel(d, p)));  heights <- c(heights, 1) }
    if ("MACD" %in% input$indicators) { plots <- c(plots, list(build_macd_panel(d, p))); heights <- c(heights, 1) }
    wrap_plots(plots, ncol = 1, heights = heights)
  })

  output$stock_chart <- renderPlot({
    chart_plot()
  }, height = function() 430 + 190 * sum(c("RSI", "MACD") %in% input$indicators))

  output$download_png <- downloadHandler(
    filename = function() paste0(toupper(trimws(input$symbol)), "_chart.png"),
    content = function(file) {
      n_extra <- sum(c("RSI", "MACD") %in% input$indicators)
      ggsave(file, chart_plot(), width = 11, height = 5 + 2 * n_extra, dpi = 150)
    }
  )

  #  summary boxes 
  stat_box <- function(label, value) {
    div(class = "stat-box", div(class = "label", label), div(class = "value", value))
  }
  output$box_close <- renderUI({
    d <- view_data(); stat_box("Latest close", sprintf("%.2f", tail(d$Close, 1)))
  })
  output$box_change <- renderUI({
    d <- view_data()
    chg <- (tail(d$Close, 1) / d$Close[1] - 1) * 100
    stat_box("Change over range", sprintf("%+.1f%%", chg))
  })
  output$box_signal <- renderUI({
    d <- view_data()
    acted <- d[d$Signal != "Hold", ]
    txt <- if (nrow(acted) == 0) "No signal yet" else
      paste(tail(acted$Signal, 1), format(tail(acted$Date, 1), "%b %d, %Y"))
    stat_box("Latest signal", txt)
  })
  output$box_counts <- renderUI({
    d <- view_data()
    stat_box("Buy / Sell / Hold",
             paste(sum(d$Signal == "Buy"), "/", sum(d$Signal == "Sell"), "/", sum(d$Signal == "Hold")))
  })

  #  signal table 
  output$signal_table <- renderTable({
    d <- view_data()
    acted <- d[d$Signal != "Hold", c("Date", "Close", "Signal")]
    validate(need(nrow(acted) > 0, "No Buy or Sell signals in this date range."))
    acted <- acted[order(acted$Date, decreasing = TRUE), ]
    acted$Date <- format(acted$Date, "%Y-%m-%d")
    acted$Close <- sprintf("%.2f", acted$Close)
    acted$Rule <- rule_names[[input$rule]]
    head(acted, 100)
  })
}

shinyApp(ui, server)
