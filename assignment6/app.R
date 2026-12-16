# =============================================================================
# BDA400 - Assignment 6: Technical Analysis using R (Visualization Phase)
# Name: Hirenkumar Jivani
# Student ID: 664433472

# Portfolio dashboard built with R Shiny. Third stage of the three-part
# Technical Analysis project: Assignment 2 collected the data, Assignment 5
# implemented the indicators, and this stage visualises them interactively.
#
# The code is organised into sections matching the assignment instructions:
#   Section 0 - Technical indicator functions (from Assignment 5)
#   Step 1    - Data Collection and Setup
#   Step 2    - Visualizing Stock Data (UI widgets + reactive chart)
#   Step 3    - Overlay Technical Indicators
#   Step 4    - Trading Rules and Annotations
#
# Data comes from Yahoo Finance via quantmod. If Yahoo cannot be reached
# (no internet, rate limit), the app falls back to the CSV files in data/
# downloaded in Assignment 2, and says so on the dashboard.
# =============================================================================

library(shiny)
library(ggplot2)
library(quantmod)

# =============================================================================
# Section 0 - Technical indicator functions (implemented in Assignment 5)
# Base R implementations following the Assignment 5 templates/pseudocode,
# included here so this single script contains the whole dashboard.
# =============================================================================

# Simple Moving Average: mean of each window of 'period' values.
sma <- function(data, period) {
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }
  sma_values <- numeric(length(data) - period + 1)
  for (i in 1:(length(data) - period + 1)) {
    current_window <- data[i:(i + period - 1)]
    sma_values[i] <- sum(current_window) / period
  }
  return(sma_values)
}

# Exponential Moving Average: weights recent prices more heavily.
ema <- function(data, period) {
  multiplier <- 2 / (period + 1)
  ema_values <- numeric(length(data))
  for (i in 1:length(data)) {
    if (i == 1) {
      ema_values[i] <- data[i]
    } else {
      ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier + ema_values[i - 1]
    }
  }
  return(ema_values)
}

# MACD: short EMA minus long EMA, signal line, and histogram.
macd <- function(data, short_period, long_period, signal_period) {
  short_ema <- ema(data, short_period)
  long_ema <- ema(data, long_period)
  macd_line <- short_ema - long_ema
  signal_line <- ema(macd_line, signal_period)
  histogram <- macd_line - signal_line
  return(list(macd_line = macd_line, signal_line = signal_line,
              histogram = histogram))
}

# Relative Strength Index (Wilder's smoothing); first 'period' values are NA.
rsi <- function(data, period) {
  diff_values <- numeric(length(data) - 1)
  for (i in 1:(length(data) - 1)) {
    diff_values[i] <- data[i + 1] - data[i]
  }
  gains <- numeric(length(diff_values))
  losses <- numeric(length(diff_values))
  for (i in 1:length(diff_values)) {
    if (diff_values[i] > 0) {
      gains[i] <- diff_values[i]
    } else {
      losses[i] <- abs(diff_values[i])
    }
  }
  avg_gain <- sum(gains[1:period]) / period
  avg_loss <- sum(losses[1:period]) / period
  rsi_values <- rep(NA, length(data))
  if (period < length(data)) {
    for (i in (period + 1):length(data)) {
      avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
      avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period
      rs <- avg_gain / avg_loss
      rsi_values[i] <- 100 - (100 / (1 + rs))
    }
  }
  return(rsi_values)
}

# Crossover: "Up"/"Down"/"None" where arr1 crosses arr2.
crossover <- function(arr1, arr2) {
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }
  crossover_signals <- character(length(arr1))
  crossover_signals[1] <- "None"
  for (i in 2:length(arr1)) {
    if (arr1[i] > arr2[i] && arr1[i - 1] <= arr2[i - 1]) {
      crossover_signals[i] <- "Up"
    } else if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
      crossover_signals[i] <- "Down"
    } else {
      crossover_signals[i] <- "None"
    }
  }
  return(crossover_signals)
}

# Crossunder: "True" where arr1 crosses below arr2, "False" otherwise.
crossunder <- function(arr1, arr2) {
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }
  crossunder_signals <- character(length(arr1))
  crossunder_signals[1] <- "None"
  for (i in 2:length(arr1)) {
    if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
      crossunder_signals[i] <- "True"
    } else {
      crossunder_signals[i] <- "False"
    }
  }
  return(crossunder_signals)
}

# Pad an indicator vector at the front with NA so it lines up with the
# price rows (sma() returns a shorter vector than the data).
pad_front <- function(values, n) c(rep(NA, n - length(values)), values)

# =============================================================================
# Step 1 - Data Collection and Setup
# Data source: Yahoo Finance, fetched with quantmod::getSymbols(). If the
# fetch fails (offline, Yahoo rate limit, symbol not found), fall back to
# the Assignment 2 CSV files in data/ so the dashboard still runs.
# =============================================================================

portfolio_symbols <- c("AAPL", "MSFT", "GOOGL", "AMZN", "TSLA")

fetch_stock_data <- function(symbol, from, to) {
  # Try Yahoo Finance first.
  xts_data <- tryCatch(
    getSymbols(symbol, src = "yahoo", from = from, to = to,
               auto.assign = FALSE),
    error = function(e) NULL
  )
  if (!is.null(xts_data) && nrow(xts_data) > 0) {
    df <- data.frame(
      Date = as.Date(index(xts_data)),
      Open = as.numeric(Op(xts_data)),
      High = as.numeric(Hi(xts_data)),
      Low = as.numeric(Lo(xts_data)),
      Close = as.numeric(Cl(xts_data)),
      Volume = as.numeric(Vo(xts_data))
    )
    df <- df[complete.cases(df), ]
    if (nrow(df) > 0) {
      attr(df, "source") <- "Yahoo Finance (live fetch via quantmod)"
      return(df)
    }
  }

  # Fallback: the Assignment 2 download for this symbol.
  local_file <- file.path("data", paste0(symbol, ".csv"))
  if (file.exists(local_file)) {
    df <- read.csv(local_file, stringsAsFactors = FALSE)
    df$Date <- as.Date(df$Date)
    df <- df[, c("Date", "Open", "High", "Low", "Close", "Volume")]
    df <- df[complete.cases(df), ]
    attr(df, "source") <- "local CSV in data/ (Assignment 2 download; Yahoo fetch unavailable)"
    return(df)
  }

  stop("No data available for ", symbol,
       ": Yahoo fetch failed and no local file found.")
}

# Aggregate daily bars to weekly or monthly bars (OHLC rules: first open,
# highest high, lowest low, last close, summed volume).
aggregate_bars <- function(df, time_frame) {
  if (time_frame == "Daily" || nrow(df) == 0) {
    return(df)
  }
  group <- if (time_frame == "Weekly") {
    format(df$Date, "%Y-%U")
  } else {
    format(df$Date, "%Y-%m")
  }
  out <- do.call(rbind, lapply(split(df, group), function(g) {
    data.frame(Date = max(g$Date), Open = g$Open[1], High = max(g$High),
               Low = min(g$Low), Close = tail(g$Close, 1),
               Volume = sum(g$Volume))
  }))
  rownames(out) <- NULL
  out[order(out$Date), ]
}

# =============================================================================
# Step 2 - Visualizing Stock Data: user interface
# Widgets: stock symbol, date range, time frame, chart type, indicator
# toggles (Step 3) and trading-rule settings (Step 4).
# =============================================================================

ui <- fluidPage(
  titlePanel("Portfolio Dashboard - Technical Analysis using R"),
  p("BDA400 Assignment 6 (Visualization Phase) - Hirenkumar Jivani. ",
    "Indicators are the base R implementations from Assignment 5."),
  sidebarLayout(
    sidebarPanel(
      selectInput("symbol", "Stock symbol:",
                  choices = portfolio_symbols, selected = "AAPL"),
      dateRangeInput("date_range", "Select Date Range:",
                     start = "2025-12-02", end = "2026-12-01"),
      selectInput("time_frame", "Select Time Frame:",
                  choices = c("Daily", "Weekly", "Monthly")),
      selectInput("chart_type", "Chart Type:",
                  choices = c("Line", "Candlestick", "Area")),

      # Step 3 widgets: turn each indicator overlay on or off.
      checkboxGroupInput("technical_indicators", "Technical Indicators:",
                         choices = c("Moving Averages", "RSI", "MACD"),
                         selected = c("Moving Averages", "RSI", "MACD")),
      sliderInput("short_ma", "Short MA period:", min = 5, max = 50,
                  value = 20, step = 1),
      sliderInput("long_ma", "Long MA period:", min = 20, max = 200,
                  value = 50, step = 1),

      # Step 4 widget: show or hide the trading-rule annotations.
      checkboxInput("show_signals", "Show buy/sell signals", value = TRUE),
      hr(),
      textOutput("data_source")
    ),
    mainPanel(
      plotOutput("stock_chart", height = "420px"),
      conditionalPanel("input.technical_indicators.includes('RSI')",
                       plotOutput("rsi_chart", height = "180px")),
      conditionalPanel("input.technical_indicators.includes('MACD')",
                       plotOutput("macd_chart", height = "180px")),
      h4("Latest values and current trading-rule state"),
      verbatimTextOutput("summary_text"),
      h4("Most recent buy/sell signals"),
      tableOutput("signals_table")
    )
  )
)

# =============================================================================
# Steps 2-4 - Server logic
# =============================================================================

server <- function(input, output) {

  # Step 1/2: fetch a generous history (so indicators have warm-up data),
  # aggregate to the chosen time frame, compute indicators on the full
  # series, then filter to the displayed date range.
  chart_data <- reactive({
    # Fetch from well before the display start so the moving averages,
    # RSI and MACD are already warmed up when the display window begins.
    fetch_from <- input$date_range[1] - 400
    fetch_to <- input$date_range[2] + 1  # getSymbols 'to' is exclusive
    df <- fetch_stock_data(input$symbol, fetch_from, fetch_to)
    source_label <- attr(df, "source")

    df <- aggregate_bars(df, input$time_frame)
    n <- nrow(df)

    # Step 3: indicator overlays, computed with the Assignment 5 functions.
    df$SMA_short <- pad_front(sma(df$Close, input$short_ma), n)
    df$SMA_long <- pad_front(sma(df$Close, input$long_ma), n)
    df$RSI <- rsi(df$Close, 14)
    m <- macd(df$Close, short_period = 14, long_period = 25, signal_period = 7)
    df$MACD <- m$macd_line
    df$MACD_signal <- m$signal_line
    df$MACD_hist <- m$histogram

    # Step 4: trading rule - short MA crossing the long MA.
    # Buy when the short MA crosses above the long MA, sell when it crosses
    # below, hold otherwise. Rows where either MA is still warming up get
    # no signal.
    valid <- !is.na(df$SMA_short) & !is.na(df$SMA_long)
    df$Signal <- "Hold"
    if (sum(valid) >= 2) {
      cross_up <- crossover(df$SMA_short[valid], df$SMA_long[valid]) == "Up"
      cross_down <- crossunder(df$SMA_short[valid], df$SMA_long[valid]) == "True"
      sig <- rep("Hold", sum(valid))
      sig[cross_up] <- "Buy"
      sig[cross_down] <- "Sell"
      df$Signal[valid] <- sig
    }
    # Current state of the rule (the brief's ifelse form): short above long
    # is the buy zone, short below long the sell zone.
    df$State <- ifelse(is.na(df$SMA_short) | is.na(df$SMA_long), "Hold",
                       ifelse(df$SMA_short > df$SMA_long, "Buy",
                              ifelse(df$SMA_short < df$SMA_long, "Sell", "Hold")))

    display <- df[df$Date >= input$date_range[1] &
                  df$Date <= input$date_range[2], ]
    attr(display, "source") <- source_label
    display
  })

  output$data_source <- renderText({
    paste("Data source:", attr(chart_data(), "source"))
  })

  # Step 2/3/4: price chart with optional MA overlays and signal annotations.
  output$stock_chart <- renderPlot({
    df <- chart_data()
    validate(need(nrow(df) > 0,
                  "No data in the selected date range. Widen the range."))

    p <- ggplot(df, aes(x = Date))

    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = Close), colour = "black", linewidth = 0.8)
    } else if (input$chart_type == "Area") {
      p <- p + geom_area(aes(y = Close), fill = "steelblue", alpha = 0.4) +
        geom_line(aes(y = Close), colour = "steelblue", linewidth = 0.8)
    } else {
      # Candlestick: high-low wick plus open-close body, green up / red down.
      df$up <- df$Close >= df$Open
      bar_width <- if (nrow(df) > 1) {
        as.numeric(median(diff(df$Date))) * 0.7
      } else {
        1
      }
      p <- p +
        geom_segment(aes(xend = Date, y = Low, yend = High, colour = up),
                     linewidth = 0.5) +
        geom_rect(aes(xmin = Date - bar_width / 2, xmax = Date + bar_width / 2,
                      ymin = pmin(Open, Close), ymax = pmax(Open, Close),
                      fill = up), colour = NA) +
        scale_colour_manual(values = c("TRUE" = "forestgreen",
                                       "FALSE" = "firebrick"),
                            guide = "none") +
        scale_fill_manual(values = c("TRUE" = "forestgreen",
                                     "FALSE" = "firebrick"),
                          guide = "none")
    }

    # Step 3: moving-average overlays, toggled by the checkbox group.
    if ("Moving Averages" %in% input$technical_indicators) {
      p <- p +
        geom_line(aes(y = SMA_short, colour = "Short MA"), linewidth = 0.9,
                  na.rm = TRUE) +
        geom_line(aes(y = SMA_long, colour = "Long MA"), linewidth = 0.9,
                  na.rm = TRUE) +
        scale_colour_manual(
          name = NULL,
          values = c("Short MA" = "blue", "Long MA" = "orange"))
    }

    # Step 4: annotate the bars where the trading rule fires.
    if (input$show_signals) {
      buys <- df[df$Signal == "Buy", ]
      sells <- df[df$Signal == "Sell", ]
      if (nrow(buys) > 0) {
        p <- p +
          geom_point(data = buys, aes(x = Date, y = Low * 0.98),
                     shape = 24, size = 3, fill = "forestgreen",
                     colour = "forestgreen") +
          geom_text(data = buys, aes(x = Date, y = Low * 0.98, label = "Buy"),
                    vjust = 1.8, size = 3, colour = "forestgreen")
      }
      if (nrow(sells) > 0) {
        p <- p +
          geom_point(data = sells, aes(x = Date, y = High * 1.02),
                     shape = 25, size = 3, fill = "firebrick",
                     colour = "firebrick") +
          geom_text(data = sells, aes(x = Date, y = High * 1.02, label = "Sell"),
                    vjust = -0.9, size = 3, colour = "firebrick")
      }
    }

    p + labs(title = paste(input$symbol, "-", input$chart_type, "chart,",
                           input$time_frame),
             x = "Date", y = "Price ($)") +
      theme_minimal()
  })

  # Step 3: RSI panel with the traditional 30 / 70 levels.
  output$rsi_chart <- renderPlot({
    df <- chart_data()
    ggplot(df, aes(x = Date, y = RSI)) +
      geom_line(colour = "purple", linewidth = 0.9, na.rm = TRUE) +
      geom_hline(yintercept = c(30, 70), linetype = "dashed",
                 colour = "grey50") +
      ylim(0, 100) +
      labs(title = "RSI (14)", x = "Date", y = "RSI") +
      theme_minimal()
  })

  # Step 3: MACD panel - MACD line, signal line and histogram.
  output$macd_chart <- renderPlot({
    df <- chart_data()
    ggplot(df, aes(x = Date)) +
      geom_col(aes(y = MACD_hist), fill = "grey70", width = 2) +
      geom_line(aes(y = MACD, colour = "MACD"), linewidth = 0.9) +
      geom_line(aes(y = MACD_signal, colour = "Signal"), linewidth = 0.9) +
      geom_hline(yintercept = 0, colour = "grey50") +
      scale_colour_manual(name = NULL,
                          values = c("MACD" = "blue", "Signal" = "red")) +
      labs(title = "MACD (14, 25, 7)", x = "Date", y = "MACD") +
      theme_minimal()
  })

  output$summary_text <- renderText({
    df <- chart_data()
    last <- tail(df, 1)
    paste0(
      input$symbol, " on ", last$Date,
      ": Close $", sprintf("%.2f", last$Close),
      " | SMA", input$short_ma, " ",
      ifelse(is.na(last$SMA_short), "n/a", sprintf("%.2f", last$SMA_short)),
      " | SMA", input$long_ma, " ",
      ifelse(is.na(last$SMA_long), "n/a", sprintf("%.2f", last$SMA_long)),
      " | RSI14 ",
      ifelse(is.na(last$RSI), "n/a", sprintf("%.2f", last$RSI)),
      " | MACD ", sprintf("%.2f", last$MACD),
      " | Trading-rule state: ", last$State
    )
  })

  output$signals_table <- renderTable({
    df <- chart_data()
    sig <- df[df$Signal %in% c("Buy", "Sell"),
              c("Date", "Signal", "Close", "SMA_short", "SMA_long")]
    if (nrow(sig) == 0) {
      return(data.frame(Note = "No buy/sell signals in the selected range."))
    }
    sig$Date <- as.character(sig$Date)
    tail(sig, 10)
  })
}

shinyApp(ui = ui, server = server)
