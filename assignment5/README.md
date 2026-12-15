# Assignment 5: Technical Analysis using R (Development Phase)

BDA400 / Data Science Tools and Techniques
Student: Hirenkumar Jivani

Second stage of the three-part Technical Analysis project. Nine technical
indicators implemented in base R (no libraries), following the templates and
pseudocode in the assignment brief, then applied to the Assignment 2 portfolio
(AAPL, MSFT, GOOGL, AMZN, TSLA; 251 trading days each from Yahoo Finance).

## Structure

- `R/` - one file per indicator, named after the function it defines:
  `sma.R`, `ema.R`, `macd.R`, `stdev.R`, `linreg.R`, `rsi.R`, `stoch_rsi.R`,
  `crossover.R`, `crossunder.R`. `macd.R` and `stoch_rsi.R` include the
  functions they depend on, so every file also runs on its own.
  `test_indicators.R` checks every function against the brief's examples;
  `run_analysis.R` applies the indicators to the portfolio.
- `data/` - daily prices per symbol (Date, Open, High, Low, Close, Volume,
  Adjusted), downloaded from Yahoo Finance in Assignment 2.
- `output/` - latest indicator values, trading-rule signal counts, AAPL charts.
- `report/` - the assignment report (Word + PDF) with a brief explanation of
  each implementation.

## How to run

Base R only; no packages to install. From this folder:

    Rscript R/test_indicators.R   # 25 checks against the brief's examples
    Rscript R/run_analysis.R      # portfolio analysis, tables and charts

Repository: https://github.com/jivanihiren70/TechnicalAnalysis
