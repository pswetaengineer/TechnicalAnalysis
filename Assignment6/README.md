# BDA400 Assignment 6 — Technical Analysis using R

## Overview
An interactive Shiny dashboard that retrieves stock history from Yahoo Finance, visualizes price movement, overlays technical indicators, and marks moving-average crossover signals.

## Features
- Yahoo Finance data retrieval using `quantmod::getSymbols()`.
- User-selectable ticker symbol and date range.
- Daily, weekly, and monthly aggregation.
- Line, candlestick, and area price charts.
- Optional SMA 20 / SMA 50 overlay.
- Optional RSI (14) and MACD (12, 26, 9) indicator panels.
- Buy signal when SMA 20 crosses above SMA 50.
- Sell signal when SMA 20 crosses below SMA 50.
- Hold signal otherwise.
- Buy/Sell crossover annotations and recent-signal table.
- Input validation and data-fetch error messages.

## Requirements
R and the following packages:
`shiny`, `ggplot2`, `quantmod`, `TTR`, `dplyr`, `scales`, and `zoo` (installed as a dependency of quantmod).

Install packages once:
```r
install.packages(c("shiny", "ggplot2", "quantmod", "TTR", "dplyr", "scales"))
```

Run from the project folder:
```r
shiny::runApp()
```
Or open `app.R` in RStudio and click **Run App**.

## Trading Rule
The dashboard uses the 20-period and 50-period simple moving averages of adjusted closing prices:
- **Buy:** SMA 20 crosses from at/below SMA 50 to above SMA 50.
- **Sell:** SMA 20 crosses from at/above SMA 50 to below SMA 50.
- **Hold:** no crossover on that observation, including the indicator warm-up period.

These are educational signals, not investment advice. They do not account for transaction costs, slippage, taxes, or portfolio risk.
