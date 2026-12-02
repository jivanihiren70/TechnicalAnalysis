# Display Results — show data, statistics, and charts
# --------------------------------------------------------
# Assignment 2 (BDA400): Technical Analysis using R, Preliminary Stage.
# Functions:
#   display_stock_data()   — print the head of each stock's data frame
#   display_statistics()   — print the statistics table
#   plot_stock_price()     — closing price + 20-day moving average chart
#   plot_comparison()      — all stocks normalised to 100 on one chart
#   display_results()      — run all of the above and save the charts
#
# Run from the assignment2 folder:
#   source("R/display_results.R")
#
# Author: Hiren
# Date: 2026-12-02

# ---------------------------------------------------------------------------
# display_stock_data(stock_list, n)
# Prints the first n rows of each stock's data frame, with the number of
# rows and the date range, so you can see what was actually downloaded.
# ---------------------------------------------------------------------------
display_stock_data <- function(stock_list, n = 6) {
  for (symbol in names(stock_list)) {
    stock <- stock_list[[symbol]]
    cat("\n## ", symbol, " — ", nrow(stock), " rows, ",
        as.character(min(stock$Date)), " to ",
        as.character(max(stock$Date)), "\n", sep = "")
    print(utils::head(stock, n))
  }
  invisible(NULL)
}

# ---------------------------------------------------------------------------
# display_statistics(stats)
# Prints the statistics table produced by calculate_all_statistics().
# ---------------------------------------------------------------------------
display_statistics <- function(stats) {
  cat("\n## Statistics summary (closing prices)\n")
  print(stats, row.names = FALSE)
  invisible(NULL)
}

# ---------------------------------------------------------------------------
# plot_stock_price(stock, symbol, out_dir)
# Line chart of the closing price with the 20-day moving average overlaid,
# saved as a PNG. This is how Yahoo Finance presents a stock: price line
# with a moving-average overlay.
# ---------------------------------------------------------------------------
plot_stock_price <- function(stock, symbol, out_dir = "output/charts") {
  dir.create(out_dir, showWarnings = FALSE)
  ma20 <- TTR::SMA(stock$Close, n = 20)
  file <- file.path(out_dir, paste0(symbol, "_price_ma.png"))

  grDevices::png(file, width = 900, height = 500)
  graphics::plot(stock$Date, stock$Close,
                 type = "l", col = "steelblue", lwd = 2,
                 main = paste(symbol, "- Closing Price and 20-Day Moving Average"),
                 xlab = "Date", ylab = "Price ($)")
  graphics::lines(stock$Date, ma20, col = "firebrick", lwd = 2)
  graphics::legend("topleft",
                   legend = c("Closing price", "20-day moving average"),
                   col = c("steelblue", "firebrick"), lwd = 2, bty = "n")
  grDevices::dev.off()

  message("Saved chart: ", file)
  file
}

# ---------------------------------------------------------------------------
# plot_comparison(stock_list, out_dir)
# One chart with every stock normalised to 100 on the first day, so the
# stocks can be compared on the same scale — the way Yahoo Finance's
# comparison chart does it.
# ---------------------------------------------------------------------------
plot_comparison <- function(stock_list, out_dir = "output/charts") {
  dir.create(out_dir, showWarnings = FALSE)
  file <- file.path(out_dir, "comparison_normalised.png")

  # Normalise each stock's close to 100 at its first observation
  normalised <- lapply(stock_list, function(stock) {
    stock$Close / stock$Close[1] * 100
  })

  all_dates <- sort(unique(do.call(c, lapply(stock_list, function(s) s$Date))))
  y_range <- range(unlist(normalised), na.rm = TRUE)
  colours <- c("steelblue", "firebrick", "darkgreen", "darkorange", "purple")

  grDevices::png(file, width = 900, height = 500)
  graphics::plot(range(all_dates), y_range,
                 type = "n",
                 main = "Stocks Compared (first day = 100)",
                 xlab = "Date", ylab = "Normalised price")
  for (i in seq_along(stock_list)) {
    graphics::lines(stock_list[[i]]$Date, normalised[[i]],
                    col = colours[i], lwd = 2)
  }
  graphics::legend("topleft", legend = names(stock_list),
                   col = colours, lwd = 2, bty = "n")
  grDevices::dev.off()

  message("Saved chart: ", file)
  file
}

# ---------------------------------------------------------------------------
# display_results(stock_list, stats, out_dir)
# Prints the data and statistics, draws one chart per stock plus the
# comparison chart, and returns the chart file paths.
# ---------------------------------------------------------------------------
display_results <- function(stock_list, stats, out_dir = "output/charts") {
  display_stock_data(stock_list)
  display_statistics(stats)

  charts <- c()
  for (symbol in names(stock_list)) {
    charts <- c(charts,
                plot_stock_price(stock_list[[symbol]], symbol, out_dir))
  }
  charts <- c(charts, plot_comparison(stock_list, out_dir))
  charts
}
