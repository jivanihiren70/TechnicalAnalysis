# Stock Functions — load data and compute statistics
# ------------------------------------------------------
# Assignment 2 (BDA400): Technical Analysis using R, Preliminary Stage.
# Functions:
#   load_stock_data()       — read portfolio.txt, download daily data
#   calculate_statistics()  — mean, median, mode, SD, 20-day moving average
#   get_mode()              — helper: most frequent value
#
# Run from the assignment2 folder:
#   source("R/stock_functions.R")
#
# Author: Hiren
# Date: 2026-12-02

# ---------------------------------------------------------------------------
# Helper: mode of a numeric vector.
# Closing prices are continuous, so an exact mode is meaningless — two days
# almost never close at exactly the same price. I define the mode as the
# most frequent closing price rounded to the nearest dollar, and say so in
# the report. Ties are broken by taking the smallest value.
# ---------------------------------------------------------------------------
get_mode <- function(x) {
  x <- round(x)                 # nearest dollar
  x <- x[!is.na(x)]
  values <- sort(unique(x))     # sorted, so which.max takes the smallest on ties
  counts <- tabulate(match(x, values))
  values[which.max(counts)]
}

# ---------------------------------------------------------------------------
# load_stock_data(portfolio_file, from, to, data_dir)
# Reads stock symbols from a text file (one symbol per line), downloads
# daily OHLC data for each symbol, and returns a named list of data frames.
# Each data frame has columns: Date, Open, High, Low, Close, Volume,
# Adjusted (Adjusted only when the Yahoo download provides it).
# Also saves one CSV per symbol into data_dir.
#
# Data source: Yahoo Finance through quantmod::getSymbols(). If Yahoo
# refuses the download, the function falls back to Stooq's free daily CSV
# (stooq.com) for the same symbol and date range, and notes this in a
# warning so the report says which source was actually used.
# ---------------------------------------------------------------------------
load_stock_data <- function(portfolio_file = "portfolio.txt",
                            from = Sys.Date() - 365,
                            to = Sys.Date(),
                            data_dir = "data") {
  symbols <- readLines(portfolio_file, warn = FALSE)
  symbols <- trimws(symbols)
  symbols <- symbols[symbols != "" & !startsWith(symbols, "#")]
  symbols <- toupper(symbols)

  dir.create(data_dir, showWarnings = FALSE)
  stock_list <- list()

  for (symbol in symbols) {
    message("Loading ", symbol, " ...")
    stock <- tryCatch(
      {
        # First try Yahoo Finance via quantmod
        raw <- quantmod::getSymbols(symbol, src = "yahoo",
                                    from = from, to = to,
                                    auto.assign = FALSE)
        df <- data.frame(Date = zoo::index(raw),
                         zoo::coredata(raw))
        names(df) <- c("Date", "Open", "High", "Low", "Close",
                       "Volume", "Adjusted")
        attr(df, "source") <- "Yahoo Finance (quantmod)"
        df
      },
      error = function(e) {
        message("Yahoo download failed for ", symbol,
                " (", conditionMessage(e), "). Trying Stooq ...")
        stooq_symbol <- paste0(tolower(symbol), ".us")
        url <- paste0("https://stooq.com/q/d/l/?s=",
                      stooq_symbol, "&i=d")
        tmp <- tempfile(fileext = ".csv")
        utils::download.file(url, tmp, quiet = TRUE)
        df <- utils::read.csv(tmp)
        df$Date <- as.Date(df$Date)
        df <- df[df$Date >= as.Date(from) & df$Date <= as.Date(to), ]
        df <- df[order(df$Date), ]
        names(df) <- c("Date", "Open", "High", "Low", "Close", "Volume")
        attr(df, "source") <- "Stooq (free daily CSV)"
        df
      }
    )

    stock_list[[symbol]] <- stock
    utils::write.csv(stock,
                     file.path(data_dir, paste0(symbol, ".csv")),
                     row.names = FALSE)
    message("  ", symbol, ": ", nrow(stock), " rows, ",
            as.character(min(stock$Date)), " to ",
            as.character(max(stock$Date)),
            " (", attr(stock, "source"), ")")
  }

  stock_list
}

# ---------------------------------------------------------------------------
# calculate_statistics(stock_data)
# Takes one stock's data frame (as returned by load_stock_data) and returns
# a one-row data frame with the required statistics on closing prices:
# mean, median, mode, standard deviation, and the latest 20-day moving
# average (TTR::SMA), plus context: number of observations, date range,
# latest close, and the lowest/highest close in the period.
# ---------------------------------------------------------------------------
calculate_statistics <- function(stock_data) {
  close <- stock_data$Close
  close <- close[!is.na(close)]

  ma20 <- TTR::SMA(stock_data$Close, n = 20)
  ma20 <- ma20[!is.na(ma20)]

  data.frame(
    observations   = length(close),
    first_date     = as.character(min(stock_data$Date)),
    last_date      = as.character(max(stock_data$Date)),
    mean_close     = round(mean(close), 2),
    median_close   = round(stats::median(close), 2),
    mode_close     = get_mode(close),
    sd_close       = round(stats::sd(close), 2),
    latest_ma20    = round(ma20[length(ma20)], 2),
    latest_close   = round(close[length(close)], 2),
    min_close      = round(min(close), 2),
    max_close      = round(max(close), 2)
  )
}

# ---------------------------------------------------------------------------
# calculate_all_statistics(stock_list)
# Applies calculate_statistics() to every stock in the list and returns one
# data frame with a Symbol column first.
# ---------------------------------------------------------------------------
calculate_all_statistics <- function(stock_list) {
  stats_list <- lapply(stock_list, calculate_statistics)
  stats <- do.call(rbind, stats_list)
  stats <- cbind(Symbol = rownames(stats), stats)
  rownames(stats) <- NULL
  stats
}
