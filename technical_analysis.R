# BDA400 - Assignment 2: Technical Analysis using R
# Student: [Your full name]
# Course: BDA400 - Data Science Tools and Techniques
# Purpose: Import portfolio prices, calculate statistics, and display results.

# 1. Install packages (run once; comment out after successful installation if desired)
required_packages <- c("quantmod", "TTR", "xts", "ggplot2", "dplyr")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

# 2. Load packages
suppressPackageStartupMessages({
  library(quantmod)
  library(TTR)
  library(ggplot2)
  library(dplyr)
})

# 3. Project paths and analysis period
portfolio_file <- "portfolio.txt"
output_dir <- "output"
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

# Change these dates if a different analysis period is required.
from_date <- Sys.Date() - 365
to_date <- Sys.Date()

# 4. Read the portfolio symbols (one symbol per line)
read_portfolio <- function(file = portfolio_file) {
  if (!file.exists(file)) {
    stop("Cannot find ", file, ". Place it in the project working directory.")
  }
  symbols <- readLines(file, warn = FALSE)
  symbols <- trimws(symbols)
  symbols <- symbols[nzchar(symbols) & !grepl("^#", symbols)]
  symbols <- unique(symbols)
  if (length(symbols) == 0) stop("portfolio.txt contains no stock symbols.")
  symbols
}

# 5. Import data for every symbol.
# auto.assign = FALSE returns the data directly instead of creating objects
# with names in the global environment.
load_stock_data <- function(file = portfolio_file,
                            from = from_date,
                            to = to_date) {
  symbols <- read_portfolio(file)
  stock_data <- list()
  failed_symbols <- character(0)

  for (symbol in symbols) {
    message("Downloading: ", symbol)
    result <- tryCatch(
      suppressWarnings(
        quantmod::getSymbols(
          Symbols = symbol,
          src = "yahoo",
          from = from,
          to = to,
          auto.assign = FALSE
        )
      ),
      error = function(e) {
        message("Could not download ", symbol, ": ", conditionMessage(e))
        NULL
      }
    )

    if (!is.null(result) && NROW(result) > 0) {
      stock_data[[symbol]] <- result
    } else {
      failed_symbols <- c(failed_symbols, symbol)
    }
  }

  if (length(stock_data) == 0) {
    stop("No stock data was downloaded. Check internet access and ticker symbols.")
  }
  if (length(failed_symbols) > 0) {
    warning("No data returned for: ", paste(failed_symbols, collapse = ", "))
  }
  stock_data
}

# 6. Calculate required statistics using Adjusted Close prices.
# The mode is implemented because base R does not provide a statistical mode
# function (base::mode returns an object's storage type).
calculate_mode <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0) return(NA_real_)
  values <- unique(x)
  counts <- tabulate(match(x, values))
  modes <- values[counts == max(counts)]
  # If all values occur equally often, return the first observed mode.
  as.numeric(modes[1])
}

calculate_statistics <- function(stock_xts, symbol,
                                  short_window = 20,
                                  long_window = 50) {
  adjusted <- as.numeric(quantmod::Ad(stock_xts))
  adjusted <- adjusted[is.finite(adjusted)]

  if (length(adjusted) == 0) {
    stop("No valid adjusted closing prices for ", symbol)
  }

  short_ma <- TTR::SMA(adjusted, n = short_window)
  long_ma <- TTR::SMA(adjusted, n = long_window)

  data.frame(
    Symbol = symbol,
    Observations = length(adjusted),
    Mean = mean(adjusted),
    Mode = calculate_mode(adjusted),
    Median = median(adjusted),
    Standard_Deviation = stats::sd(adjusted),
    Latest_Adjusted_Close = tail(adjusted, 1),
    SMA_20 = if (all(is.na(tail(short_ma, 1)))) NA_real_ else tail(short_ma, 1),
    SMA_50 = if (all(is.na(tail(long_ma, 1)))) NA_real_ else tail(long_ma, 1),
    stringsAsFactors = FALSE
  )
}

# 7. Convert and display data frames for each symbol.
display_stock_data <- function(stock_data, rows = 6) {
  for (symbol in names(stock_data)) {
    cat("\n================ ", symbol, " ================\n", sep = "")
    stock_df <- data.frame(
      Date = as.Date(zoo::index(stock_data[[symbol]])),
      zoo::coredata(stock_data[[symbol]]),
      check.names = FALSE
    )
    print(utils::head(stock_df, rows))
    cat("Total rows:", nrow(stock_df), "\n")
  }
}

# 8. Create a combined statistics table.
create_statistics_table <- function(stock_data) {
  results <- lapply(names(stock_data), function(symbol) {
    calculate_statistics(stock_data[[symbol]], symbol)
  })
  dplyr::bind_rows(results)
}

# 9. Save a price chart for each stock.
create_stock_plots <- function(stock_data, directory = output_dir) {
  for (symbol in names(stock_data)) {
    xts_data <- stock_data[[symbol]]
    plot_df <- data.frame(
      Date = as.Date(zoo::index(xts_data)),
      Adjusted = as.numeric(quantmod::Ad(xts_data))
    )
    plot_df <- plot_df[is.finite(plot_df$Adjusted), ]

    p <- ggplot(plot_df, aes(x = Date, y = Adjusted)) +
      geom_line(linewidth = 0.6) +
      labs(
        title = paste(symbol, "- Adjusted Closing Price"),
        x = "Date",
        y = "Adjusted closing price"
      ) +
      theme_minimal()

    ggsave(
      filename = file.path(directory, paste0(gsub("[^A-Za-z0-9_.-]", "_", symbol), "_price.png")),
      plot = p, width = 9, height = 5, dpi = 300
    )
  }
}

# 10. Run the complete analysis.
portfolio_data <- load_stock_data()
display_stock_data(portfolio_data)

statistics_table <- create_statistics_table(portfolio_data)
print(statistics_table)

# Save outputs for the report and future project stages.
utils::write.csv(
  statistics_table,
  file = file.path(output_dir, "portfolio_statistics.csv"),
  row.names = FALSE
)

for (symbol in names(portfolio_data)) {
  safe_symbol <- gsub("[^A-Za-z0-9_.-]", "_", symbol)
  stock_df <- data.frame(
    Date = as.Date(zoo::index(portfolio_data[[symbol]])),
    zoo::coredata(portfolio_data[[symbol]]),
    check.names = FALSE
  )
  utils::write.csv(
    stock_df,
    file = file.path(output_dir, paste0(safe_symbol, "_data.csv")),
    row.names = FALSE
  )
}

create_stock_plots(portfolio_data)
cat("\nAnalysis completed. CSV files and charts are saved in:", output_dir, "\n")
