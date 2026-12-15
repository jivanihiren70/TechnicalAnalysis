

stdev <- function(data) {
  # Calculate the mean of the data
  mean_value <- sum(data) / length(data)

  # Calculate the differences between the data points and the mean
  diff_values <- numeric(length(data))
  for (i in 1:length(data)) {
    diff_values[i] <- data[i] - mean_value
  }

  # Calculate the squared differences
  squared_diff <- numeric(length(diff_values))
  for (i in 1:length(diff_values)) {
    squared_diff[i] <- diff_values[i] * diff_values[i]
  }

  # Calculate the variance (mean of squared differences)
  variance <- sum(squared_diff) / length(squared_diff)

  # Calculate the standard deviation (square root of the variance)
  standard_deviation <- sqrt(variance)

  return(standard_deviation)
}

# Example from the brief:
# data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
# stdev(data)
# [1] 4.946629
# (R's sd(data) gives 5.246693 because it divides by n - 1 instead of n.)
