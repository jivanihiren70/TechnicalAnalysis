
# Simple Moving Average (same implementation as sma.R)
sma <- function(data, period) {
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }
  sma_values <- numeric(length(data) - period + 1)
  for (i in 1:(length(data) - period + 1)) {
    current_window <- data[i:(i + period - 1)]
    mean_value <- sum(current_window) / period
    sma_values[i] <- mean_value
  }
  return(sma_values)
}

# Relative Strength Index (same implementation as rsi.R)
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

stoch_rsi <- function(data, period, k_period, d_period) {
  # Calculate the RSI
  rsi_values <- rsi(data, period)

  # If there is no usable RSI value yet (period >= length(data)), there is
  # nothing to normalise; return NA lines instead of dividing by an empty
  # range. The pseudocode does not cover this case.
  if (all(is.na(rsi_values))) {
    return(list(k_line = rep(NA, length(data)),
                d_line = rep(NA, length(data))))
  }

  # Calculate the StochRSI. The first 'period' RSI values are NA, so the
  # range is taken over the values that exist (na.rm = TRUE).
  min_rsi <- min(rsi_values, na.rm = TRUE)
  max_rsi <- max(rsi_values, na.rm = TRUE)
  k_values <- (rsi_values - min_rsi) / (max_rsi - min_rsi)

  # Calculate the %K line (StochRSI smoothed by a short SMA). Windows that
  # still contain the leading NA RSI values come out as NA.
  k_line <- sma(k_values, k_period)

  # Calculate the %D line (3-day simple moving average of %K)
  d_line <- sma(k_line, d_period)

  # Return the %K and %D lines as a list
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}

# Example from the brief uses period = 14 on 10 data points, which is not
# enough history for an RSI value; use a longer series, e.g.:
# data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
# stoch_rsi(data, period = 5, k_period = 3, d_period = 3)
