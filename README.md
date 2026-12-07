<!-- AI Assistance Declaration: I used GEMINI for drafting and formatting assistance on this repository README. Prompts used: "Draft a short README for a course GitHub repo named TechnicalAnalysis with one folder per assignment." I verified outputs using: a Markdown render check and a read-through against the assignment instructions. All final calculations are done by myself. I am responsible for the accuracy and originality of this work. -->

# TechnicalAnalysis

Repository for my BDA400 (Data Science Tools and Techniques) assignments. This is a three-stage technical analysis project that runs over three assignments. Each assignment lives in its own folder.

## Structure

```text
TechnicalAnalysis/
├── assignment2/                # Assignment 2 — Technical Analysis using R, Preliminary Stage
│   ├── portfolio.txt           # Stock symbols, one per line
│   ├── R/
│   │   ├── stock_functions.R   # load_stock_data() and calculate_statistics()
│   │   ├── display_results.R   # Display functions and charts
│   │   └── run_analysis.R      # Driver script: runs the whole analysis
│   ├── data/                   # Downloaded stock data (one CSV per symbol)
│   ├── output/
│   │   ├── statistics_summary.csv
│   │   └── charts/             # Price + 20-day moving average charts
│   └── report/                 # Assignment report (Word + PDF)
├── assignment3/                # Stage 2 (later)
└── assignment4/                # Stage 3 (later)
```

## Assignment 2 — what it does

1. Reads the stock symbols from `assignment2/portfolio.txt`.
2. Downloads 12 months of daily data for each symbol from Yahoo Finance with the `quantmod` package.
3. Computes basic statistics for each stock: mean, median, mode, standard deviation, and the 20-day moving average.
4. Prints the data and the statistics, and saves a price chart with the 20-day moving average for each stock.

## How to run it

```r
# From the assignment2 folder, in R or RStudio:
source("R/run_analysis.R")
```

You need R (4.0 or later) and the `quantmod` and `TTR` packages:

```r
install.packages(c("quantmod", "TTR"))
```

## Data

Stock data come from Yahoo Finance via `quantmod::getSymbols()`. The portfolio is five large US technology stocks: AAPL, MSFT, GOOGL, AMZN, and TSLA. The brief does not name specific symbols, so I chose these five and said so in the report.
