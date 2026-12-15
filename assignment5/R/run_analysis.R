
source("R/sma.R")
source("R/ema.R")
source("R/macd.R")
source("R/stdev.R")
source("R/linreg.R")
source("R/rsi.R")
source("R/stoch_rsi.R")
source("R/crossover.R")
source("R/crossunder.R")

symbols <- c("AAPL", "MSFT", "GOOGL", "AMZN", "TSLA")

# --- Build a data frame per stock symbol ------------------------------------
stocks <- list()
for (sym in symbols) {
  df <- read.csv(file.path("data", paste0(sym, ".csv")),
                 stringsAsFactors = FALSE)
  df$Date <- as.Date(df$Date)
  stocks[[sym]] <- df
  cat(sym, ":", nrow(df), "trading days,",
      as.character(min(df$Date)), "to", as.character(max(df$Date)), "\n")
}

# --- Apply the indicators to every stock ------------------------------------
pad_front <- function(values, n) c(rep(NA, n - length(values)), values)

results <- list()
for (sym in symbols) {
  close <- stocks[[sym]]$Close
  n <- length(close)

  sma20 <- pad_front(sma(close, 20), n)
  ema20 <- ema(close, 20)
  m <- macd(close, short_period = 14, long_period = 25, signal_period = 7)
  rsi14 <- rsi(close, 14)
  sr <- stoch_rsi(close, period = 14, k_period = 3, d_period = 3)
  lr <- linreg(close, regressionLength = 30, regressionOffset = 0)

  results[[sym]] <- list(
    close = close, sma20 = sma20, ema20 = ema20,
    macd_line = m$macd_line, signal_line = m$signal_line,
    histogram = m$histogram, rsi14 = rsi14,
    stoch_k = pad_front(sr$k_line, n), stoch_d = pad_front(sr$d_line, n),
    stdev_close = stdev(close),
    linreg_slope = lr$slope, linreg_intercept = lr$intercept
  )
}

# --- Latest values table ------------------------------------------------------
latest <- data.frame(
  Symbol = symbols,
  LastClose = sapply(symbols, function(s) tail(results[[s]]$close, 1)),
  SMA20 = sapply(symbols, function(s) tail(results[[s]]$sma20, 1)),
  EMA20 = sapply(symbols, function(s) tail(results[[s]]$ema20, 1)),
  MACD = sapply(symbols, function(s) tail(results[[s]]$macd_line, 1)),
  Signal = sapply(symbols, function(s) tail(results[[s]]$signal_line, 1)),
  Histogram = sapply(symbols, function(s) tail(results[[s]]$histogram, 1)),
  RSI14 = sapply(symbols, function(s) tail(results[[s]]$rsi14, 1)),
  StochRSI_K = sapply(symbols, function(s) tail(results[[s]]$stoch_k, 1)),
  StochRSI_D = sapply(symbols, function(s) tail(results[[s]]$stoch_d, 1)),
  StDevClose = sapply(symbols, function(s) results[[s]]$stdev_close),
  LinregSlope30 = sapply(symbols, function(s) results[[s]]$linreg_slope)
)
cat("\n=== Latest indicator values (last trading day) ===\n")
print(round(latest[, -1], 2), row.names = FALSE)
write.csv(latest, "output/latest_indicators.csv", row.names = FALSE)

# --- Filters: stocks meeting indicator criteria ------------------------------
cat("\n=== Filters on the latest values ===\n")
cat("Price above SMA20 (uptrend):",
    paste(latest$Symbol[latest$LastClose > latest$SMA20], collapse = ", "), "\n")
cat("Price below SMA20 (downtrend):",
    paste(latest$Symbol[latest$LastClose < latest$SMA20], collapse = ", "), "\n")
cat("RSI14 above 70 (overbought):",
    paste(latest$Symbol[latest$RSI14 > 70], collapse = ", "), "\n")
cat("RSI14 below 30 (oversold):",
    paste(latest$Symbol[latest$RSI14 < 30], collapse = ", "), "\n")
cat("MACD histogram positive (bullish momentum):",
    paste(latest$Symbol[latest$Histogram > 0], collapse = ", "), "\n")
cat("Positive 30-day regression slope:",
    paste(latest$Symbol[latest$LinregSlope30 > 0], collapse = ", "), "\n")

# Time-period filter example: AAPL closes in the last 30 trading days
aapl <- stocks[["AAPL"]]
last30 <- aapl[aapl$Date >= max(aapl$Date) - 45, ]
cat("\nAAPL rows in the last 45 calendar days:", nrow(last30),
    " mean close:", round(mean(last30$Close), 2), "\n")

# --- Trading rule: MACD crossover buy / crossunder sell ----------------------
cat("\n=== Trading rule: buy on MACD crossover, sell on crossunder ===\n")
signals <- data.frame()
for (sym in symbols) {
  r <- results[[sym]]
  buy <- crossover(r$macd_line, r$signal_line) == "Up"
  sell <- crossunder(r$macd_line, r$signal_line) == "True"
  signals <- rbind(signals, data.frame(
    Symbol = sym, BuySignals = sum(buy), SellSignals = sum(sell),
    LastSignal = ifelse(max(which(buy), 0) > max(which(sell), 0),
                        "Buy", "Sell"),
    LastSignalDate = as.character(stocks[[sym]]$Date[max(max(which(buy), 0),
                                                         max(which(sell), 0))])
  ))
}
print(signals, row.names = FALSE)
write.csv(signals, "output/trading_signals.csv", row.names = FALSE)

# --- Charts (AAPL as the worked example) -------------------------------------
dir.create("output", showWarnings = FALSE)
r <- results[["AAPL"]]
dates <- stocks[["AAPL"]]$Date

png("output/AAPL_price_sma_ema.png", width = 1000, height = 550)
plot(dates, r$close, type = "l", col = "black", lwd = 1.5,
     main = "AAPL Close with SMA20 and EMA20",
     xlab = "Date", ylab = "Price ($)")
lines(dates, r$sma20, col = "blue", lwd = 1.5)
lines(dates, r$ema20, col = "red", lwd = 1.5)
legend("topleft", legend = c("Close", "SMA20", "EMA20"),
       col = c("black", "blue", "red"), lty = 1, lwd = 1.5, bty = "n")
dev.off()

png("output/AAPL_macd.png", width = 1000, height = 550)
plot(dates, r$macd_line, type = "l", col = "blue", lwd = 1.5,
     main = "AAPL MACD (14, 25, 7) and Signal Line",
     xlab = "Date", ylab = "MACD")
lines(dates, r$signal_line, col = "red", lwd = 1.5)
abline(h = 0, col = "grey")
legend("topleft", legend = c("MACD line", "Signal line"),
       col = c("blue", "red"), lty = 1, lwd = 1.5, bty = "n")
dev.off()

png("output/AAPL_rsi.png", width = 1000, height = 550)
plot(dates, r$rsi14, type = "l", col = "purple", lwd = 1.5, ylim = c(0, 100),
     main = "AAPL RSI (14) with 30 / 70 levels",
     xlab = "Date", ylab = "RSI")
abline(h = c(30, 70), col = "grey", lty = 2)
dev.off()

cat("\nCharts saved to output/: AAPL_price_sma_ema.png, AAPL_macd.png,",
    "AAPL_rsi.png\n")
cat("Tables saved to output/: latest_indicators.csv, trading_signals.csv\n")
