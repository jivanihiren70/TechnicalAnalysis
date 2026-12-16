# Assignment 6: Technical Analysis using R (Visualization Phase)

BDA400 / Data Science Tools and Techniques
Student: Hirenkumar Jivani

Repository: https://github.com/jivanihiren70/TechnicalAnalysis
(this assignment is in the `assignment6` folder)

## Brief description of the project

Third and final stage of the three-part Technical Analysis project.
Assignment 2 collected one year of daily prices for a five-stock portfolio
(AAPL, MSFT, GOOGL, AMZN, TSLA) from Yahoo Finance, and Assignment 5
implemented nine technical indicators in base R. This stage is an interactive
portfolio dashboard built with R Shiny (`app.R`):

- Fetches stock data from Yahoo Finance via `quantmod::getSymbols()`, with a
  fallback to the Assignment 2 CSV files in `data/` if Yahoo cannot be
  reached (the dashboard states which source was used).
- Widgets for stock symbol, date range, time frame (Daily / Weekly /
  Monthly), chart type (Line / Candlestick / Area), indicator toggles
  (Moving Averages, RSI, MACD), and short/long MA periods.
- Overlays the Assignment 5 indicators (SMA, RSI, MACD) on the price chart.
- Trading rule: buy when the short MA crosses above the long MA, sell when
  it crosses below, hold otherwise. Signals are annotated on the chart and
  listed in a table, with a summary of the latest values.

The code is organised into sections matching the assignment instructions
(Step 1 Data Collection and Setup, Step 2 Visualizing Stock Data, Step 3
Overlay Technical Indicators, Step 4 Trading Rules and Annotations) and
commented throughout. The indicator functions from Assignment 5 are included
at the top of `app.R`, so the single script contains the whole dashboard.

## How to run

Install the packages once:

    install.packages(c("shiny", "ggplot2", "quantmod"))

Then open `app.R` in RStudio and click "Run App", or from this folder:

    shiny::runApp("app.R")

