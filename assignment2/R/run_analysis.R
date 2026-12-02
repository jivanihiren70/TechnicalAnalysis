# Run Analysis — driver script for Assignment 2
# ------------------------------------------------
# Runs the whole preliminary-stage analysis:
#   1. reads portfolio.txt and downloads 12 months of daily data
#   2. calculates the statistics for each stock
#   3. displays the data and statistics
#   4. saves the statistics table and the charts
#
# Run from the assignment2 folder, in R or RStudio:
#   source("R/run_analysis.R")
#
# Requirements: R 4.0 or later, packages quantmod and TTR.
# Install them first with: install.packages(c("quantmod", "TTR"))
#
# Author: Hiren
# Date: 2026-12-02

# Packages -------------------------------------------------------------------
suppressPackageStartupMessages(library(quantmod))
suppressPackageStartupMessages(library(TTR))

# Load the functions -----------------------------------------------------------
source("R/stock_functions.R")
source("R/display_results.R")

# Settings ---------------------------------------------------------------------
from_date <- Sys.Date() - 365
to_date <- Sys.Date()

cat("Technical Analysis — Preliminary Stage\n")
cat("Period:", as.character(from_date), "to", as.character(to_date), "\n")
cat("R version:", as.character(getRversion()), "\n")
cat("quantmod:", as.character(utils::packageVersion("quantmod")),
    " TTR:", as.character(utils::packageVersion("TTR")), "\n\n")

# 1. Load the stock data --------------------------------------------------------
stock_list <- load_stock_data("portfolio.txt",
                             from = from_date,
                             to = to_date,
                             data_dir = "data")

# 2. Calculate the statistics ----------------------------------------------------
stats <- calculate_all_statistics(stock_list)

# 3. Save the statistics table ----------------------------------------------------
dir.create("output", showWarnings = FALSE)
utils::write.csv(stats, "output/statistics_summary.csv", row.names = FALSE)
cat("\nSaved: output/statistics_summary.csv\n")

# 4. Display the data, the statistics, and the charts ------------------------------
charts <- display_results(stock_list, stats, out_dir = "output/charts")

cat("\nDone. Charts saved:\n")
cat(paste(" -", charts), sep = "\n")
