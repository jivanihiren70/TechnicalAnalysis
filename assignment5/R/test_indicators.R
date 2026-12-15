
source("R/sma.R")
source("R/ema.R")
source("R/macd.R")
source("R/stdev.R")
source("R/linreg.R")
source("R/rsi.R")
source("R/stoch_rsi.R")
source("R/crossover.R")
source("R/crossunder.R")

check <- function(name, got, expected, tol = 1e-6) {
  ok <- length(got) == length(expected) &&
    all((is.na(got) & is.na(expected)) |
        (!is.na(got) & !is.na(expected) & abs(got - expected) < tol))
  cat(sprintf("%-28s %s\n", name, if (ok) "PASS" else "FAIL"))
  if (!ok) {
    cat("  got:      ", paste(round(got, 6), collapse = ", "), "\n")
    cat("  expected: ", paste(round(expected, 6), collapse = ", "), "\n")
  }
  invisible(ok)
}

data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

cat("--- Brief examples ---\n")
check("sma(data, 3)", sma(data, 3),
      c(12.333333, 15.666667, 17.666667, 20, 21.666667, 23.666667, 23.333333))
check("ema(data, 3)", ema(data, 3),
      c(10, 11, 13, 16.5, 17.25, 19.625, 22.3125, 23.15625, 22.078125))
check("stdev(data)", stdev(data), 4.946629)

m <- macd(c(100, 105, 110, 115, 120, 125, 130),
          short_period = 3, long_period = 5, signal_period = 2)
check("macd line", m$macd_line,
      c(0, 0.833333, 1.805556, 2.662037, 3.337191, 3.839378, 4.200210))
check("macd signal", m$signal_line,
      c(0, 0.555556, 1.388889, 2.237654, 2.970679, 3.549811, 3.983410))
check("macd histogram", m$histogram,
      c(0, 0.277778, 0.416667, 0.424383, 0.366512, 0.289566, 0.216800))

lr <- linreg(data, regressionLength = 5, regressionOffset = 0)
check("linreg slope", lr$slope, 0.742857)
check("linreg intercept", lr$intercept, 19.066667)
check("linreg predicted", lr$predicted_values,
      c(19.809524, 20.552381, 21.295238, 22.038095, 22.780952, 23.523810))
# Independent check against R's built-in linear model on the same window
fit <- lm(c(20, 18, 22, 25, 24, 21) ~ I(1:6))
check("linreg vs lm() slope", lr$slope, unname(coef(fit)[2]))
check("linreg vs lm() intercept", lr$intercept, unname(coef(fit)[1]))

rdata <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
check("rsi(data, 5)", rsi(rdata, 5),
      c(NA, NA, NA, NA, NA, 50.526316, 68.925620, 71.835206, 78.210793, 66.859664))

sr <- stoch_rsi(rdata, period = 5, k_period = 3, d_period = 3)
check("stoch_rsi %K", sr$k_line,
      c(NA, NA, NA, NA, NA, 0.478104, 0.811438, 0.786563))
check("stoch_rsi %D", sr$d_line,
      c(NA, NA, NA, NA, NA, 0.692035))

arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
cat(sprintf("%-28s %s\n", "crossover example",
            if (identical(crossover(arr1, arr2),
                          c("None", "None", "None", "Up", "None", "None",
                            "None", "None", "None"))) "PASS" else "FAIL"))
cat(sprintf("%-28s %s\n", "crossunder example",
            if (identical(crossunder(arr1, arr2),
                          c("None", rep("False", 8)))) "PASS" else "FAIL"))

cat("\n--- Edge cases and error handling ---\n")
cat("sma period > length errors:",
    inherits(tryCatch(sma(1:3, 5), error = function(e) e), "error"), "\n")
cat("linreg length > n errors:",
    inherits(tryCatch(linreg(1:5, 10, 0), error = function(e) e), "error"), "\n")
cat("linreg offset >= length errors:",
    inherits(tryCatch(linreg(1:10, 5, 5), error = function(e) e), "error"), "\n")
cat("crossover unequal lengths errors:",
    inherits(tryCatch(crossover(1:3, 1:4), error = function(e) e), "error"), "\n")
cat("crossunder unequal lengths errors:",
    inherits(tryCatch(crossunder(1:3, 1:4), error = function(e) e), "error"), "\n")
check("rsi rising series = 100", rsi(1:20, 14)[15:20], rep(100, 6))
cat("rsi period >= length returns all NA:",
    all(is.na(rsi(rdata, 14))), "\n")
cat("stoch_rsi period >= length returns NA lines:",
    all(is.na(stoch_rsi(rdata, 14, 3, 3)$k_line)), "\n")
cat("stdev vs sd() ratio sqrt(n/(n-1)):",
    abs(sd(data) / stdev(data) - sqrt(9 / 8)) < 1e-9, "\n")
