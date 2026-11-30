# BDA400 Assignment 6 - Technical Analysis using R, Visualization Phase
# Interactive stock portfolio dashboard using Shiny, quantmod, ggplot2, and TTR.
#
# Data source: Yahoo Finance through quantmod::getSymbols()
# Indicators: SMA(20), SMA(50), RSI(14), MACD(12, 26, 9)
# Trading rule: Buy when SMA(20) crosses above SMA(50);
#               Sell when SMA(20) crosses below SMA(50);
#               Hold otherwise.
#
# Install packages once if needed:
# install.packages(c("shiny", "ggplot2", "quantmod", "TTR", "dplyr", "scales"))
#
# Run this file in RStudio with shiny::runApp().

required_packages <- c("shiny", "ggplot2", "quantmod", "TTR", "dplyr", "scales")
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop(
    "Install these packages before running the app: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)
library(dplyr)
library(scales)

# Convert Yahoo Finance OHLC data into a clean data frame and calculate indicators.
get_stock_frame <- function(symbol, from_date, to_date, timeframe) {
  symbol <- toupper(trimws(symbol))
  if (!grepl("^[A-Z0-9.^=_-]{1,15}$", symbol)) {
    stop("Enter a valid Yahoo Finance ticker symbol.")
  }

  xt <- tryCatch(
    suppressWarnings(
      quantmod::getSymbols(
        Symbols = symbol,
        src = "yahoo",
        from = as.Date(from_date),
        to = as.Date(to_date) + 1,
        auto.assign = FALSE
      )
    ),
    error = function(e) {
      stop("Yahoo Finance could not return data for ", symbol, ": ", conditionMessage(e))
    }
  )

  if (NROW(xt) < 55) {
    stop("Not enough historical observations. Select a longer date range (at least 55 trading days).")
  }

  # Convert the daily Yahoo Finance series to a data frame first. This keeps
  # adjusted close separate from the OHLC columns during aggregation.
  d <- data.frame(
    Date = as.Date(zoo::index(xt)),
    Open = as.numeric(quantmod::Op(xt)),
    High = as.numeric(quantmod::Hi(xt)),
    Low = as.numeric(quantmod::Lo(xt)),
    Close = as.numeric(quantmod::Cl(xt)),
    Adjusted = as.numeric(quantmod::Ad(xt))
  ) %>% arrange(Date)

  # Aggregate OHLC correctly: first open, highest high, lowest low, last close.
  if (timeframe == "Weekly") {
    d <- d %>%
      mutate(Period = format(Date, "%G-%V")) %>%
      group_by(Period) %>%
      summarise(
        Date = max(Date), Open = first(Open), High = max(High),
        Low = min(Low), Close = last(Close), Adjusted = last(Adjusted),
        .groups = "drop"
      )
  } else if (timeframe == "Monthly") {
    d <- d %>%
      mutate(Period = format(Date, "%Y-%m")) %>%
      group_by(Period) %>%
      summarise(
        Date = max(Date), Open = first(Open), High = max(High),
        Low = min(Low), Close = last(Close), Adjusted = last(Adjusted),
        .groups = "drop"
      )
  }
  if (nrow(d) < 50) {
    stop("The selected time frame has fewer than 50 observations. Choose a longer date range.")
  }
  d$SMA20 <- as.numeric(TTR::SMA(d$Adjusted, n = 20))
  d$SMA50 <- as.numeric(TTR::SMA(d$Adjusted, n = 50))
  d$RSI14 <- as.numeric(TTR::RSI(d$Adjusted, n = 14))
  macd_values <- TTR::MACD(d$Adjusted, nFast = 12, nSlow = 26, nSig = 9)
  d$MACD <- as.numeric(macd_values[, "macd"])
  d$MACD_Signal <- as.numeric(macd_values[, "signal"])
  d$MACD_Histogram <- d$MACD - d$MACD_Signal

  # Generate a signal only on a crossover date. All other dates are Hold.
  previous_difference <- d$SMA20 - d$SMA50
  prior_difference <- dplyr::lag(previous_difference)
  d$Signal <- ifelse(
    !is.na(prior_difference) & !is.na(previous_difference) &
      prior_difference <= 0 & previous_difference > 0,
    "Buy",
    ifelse(
      !is.na(prior_difference) & !is.na(previous_difference) &
        prior_difference >= 0 & previous_difference < 0,
      "Sell",
      "Hold"
    )
  )
  d$Signal[is.na(d$SMA20) | is.na(d$SMA50)] <- "Hold"
  d
}

# Build the main stock-price visualization.
make_price_plot <- function(data, chart_type, indicators, symbol) {
  p <- ggplot(data, aes(x = Date))

  if (chart_type == "Line") {
    p <- p + geom_line(aes(y = Adjusted, colour = "Adjusted close"), linewidth = 0.65)
  } else if (chart_type == "Area") {
    p <- p +
      geom_area(aes(y = Adjusted), fill = "#7FB3D5", alpha = 0.45) +
      geom_line(aes(y = Adjusted), colour = "#154360", linewidth = 0.45)
  } else {
    # Candlestick body and wick: green for up sessions, red for down sessions.
    candle_data <- data %>%
      mutate(
        CandleDirection = ifelse(Close >= Open, "Up", "Down"),
        BodyBottom = pmin(Open, Close),
        BodyTop = pmax(Open, Close)
      )
    p <- p +
      geom_segment(
        data = candle_data,
        aes(x = Date, xend = Date, y = Low, yend = High, colour = CandleDirection),
        linewidth = 0.45
      ) +
      geom_linerange(
        data = candle_data,
        aes(x = Date, ymin = BodyBottom, ymax = BodyTop, colour = CandleDirection),
        linewidth = 2
      ) +
  }

  # Moving averages are plotted on the same price scale.
  if ("Moving Averages" %in% indicators) {
    p <- p +
      geom_line(aes(y = SMA20, colour = "SMA 20"), linewidth = 0.65, na.rm = TRUE) +
      geom_line(aes(y = SMA50, colour = "SMA 50"), linewidth = 0.65, na.rm = TRUE)
  }

  # Mark only actual crossover dates to avoid covering every bar with text.
  signal_points <- data %>% filter(Signal %in% c("Buy", "Sell"))
  if (nrow(signal_points) > 0) {
    p <- p +
      geom_point(
        data = signal_points,
        aes(y = Adjusted, shape = Signal, colour = Signal),
        size = 2.8,
        inherit.aes = TRUE
      ) +
      scale_shape_manual(values = c(Buy = 24, Sell = 25), name = "Trading signal") +
  }

  # One shared scale supports candle direction, moving averages, and signal markers.
  colour_values <- c(
    "Adjusted close" = "#154360", "SMA 20" = "#E67E22",
    "SMA 50" = "#8E44AD", "Up" = "#16803C", "Down" = "#C0392B",
    "Buy" = "#16803C", "Sell" = "#C0392B"
  )
  p <- p + scale_colour_manual(values = colour_values, name = "Series / Signal")

  p +
    labs(
      title = paste(symbol, "— Stock Price and Trading Signals"),
      subtitle = paste(chart_type, "chart | Signals use SMA 20 / SMA 50 crossovers"),
      x = NULL, y = "Price (USD)"
    ) +
    scale_y_continuous(labels = dollar_format(prefix = "$")) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      legend.position = "bottom",
      panel.grid.minor = element_blank()
    )
}

# Separate indicator panels keep RSI and MACD readable because they use
# different scales from the stock price.
make_rsi_plot <- function(data) {
  ggplot(data, aes(Date, RSI14)) +
    geom_line(colour = "#2874A6", linewidth = 0.65, na.rm = TRUE) +
    geom_hline(yintercept = c(30, 70), linetype = "dashed",
               colour = c("#16803C", "#C0392B")) +
    coord_cartesian(ylim = c(0, 100)) +
    labs(title = "Relative Strength Index (RSI 14)",
         x = NULL, y = "RSI") +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"))
}

make_macd_plot <- function(data) {
  ggplot(data, aes(Date)) +
    geom_col(aes(y = MACD_Histogram), fill = "#85C1E9", alpha = 0.8) +
    geom_line(aes(y = MACD), colour = "#154360", linewidth = 0.65, na.rm = TRUE) +
    geom_line(aes(y = MACD_Signal), colour = "#D35400", linewidth = 0.65, na.rm = TRUE) +
    labs(title = "MACD (12, 26, 9)", x = NULL, y = "MACD") +
    theme_minimal(base_size = 11) +
    theme(plot.title = element_text(face = "bold"))
}

ui <- fluidPage(
  titlePanel("Interactive Technical Analysis Portfolio Dashboard"),
  sidebarLayout(
    sidebarPanel(
      textInput("symbol", "Yahoo Finance ticker:", value = "AAPL"),
      dateRangeInput(
        "date_range", "Select Date Range:",
        start = Sys.Date() - 365 * 3,
        end = Sys.Date(),
        min = "2000-01-01",
        max = Sys.Date()
      ),
      selectInput(
        "time_frame", "Select Time Frame:",
        choices = c("Daily", "Weekly", "Monthly"),
        selected = "Daily"
      ),
      selectInput(
        "chart_type", "Stock Chart Type:",
        choices = c("Line", "Candlestick", "Area"),
        selected = "Candlestick"
      ),
      checkboxGroupInput(
        "technical_indicators", "Technical Indicators:",
        choices = c("Moving Averages", "RSI", "MACD"),
        selected = c("Moving Averages", "RSI", "MACD")
      ),
      actionButton("refresh", "Load / Update Stock Data", class = "btn-primary"),
      helpText("Data is retrieved from Yahoo Finance when the button is clicked."),
      helpText("Buy/Sell markers show SMA crossover dates; Hold applies otherwise.")
    ),
    mainPanel(
      h4("Market Overview"),
      uiOutput("summary_cards"),
      plotOutput("stock_chart", height = "430px"),
      conditionalPanel(
        condition = "input.technical_indicators.indexOf('RSI') >= 0",
        plotOutput("rsi_chart", height = "220px")
      ),
      conditionalPanel(
        condition = "input.technical_indicators.indexOf('MACD') >= 0",
        plotOutput("macd_chart", height = "240px")
      ),
      h4("Recent Trading Signals"),
      tableOutput("signal_table"),
      textOutput("status_message")
    )
  )
)

server <- function(input, output, session) {
  stock_data <- eventReactive(input$refresh, {
    req(input$symbol, input$date_range)
    validate(
      need(input$date_range[1] < input$date_range[2],
           "The start date must be earlier than the end date.")
    )
    get_stock_frame(
      symbol = input$symbol,
      from_date = input$date_range[1],
      to_date = input$date_range[2],
      timeframe = input$time_frame
    )
  }, ignoreInit = FALSE)

  output$stock_chart <- renderPlot({
    d <- stock_data()
    validate(need(nrow(d) > 0, "No stock observations are available for this selection."))
    make_price_plot(d, input$chart_type, input$technical_indicators, toupper(input$symbol))
  })

  output$rsi_chart <- renderPlot({
    req("RSI" %in% input$technical_indicators)
    make_rsi_plot(stock_data())
  })

  output$macd_chart <- renderPlot({
    req("MACD" %in% input$technical_indicators)
    make_macd_plot(stock_data())
  })

  output$summary_cards <- renderUI({
    d <- stock_data()
    latest <- d[nrow(d), ]
    previous <- if (nrow(d) > 1) d[nrow(d) - 1, ] else latest
    change <- latest$Adjusted - previous$Adjusted
    change_pct <- if (is.finite(previous$Adjusted) && previous$Adjusted != 0) {
      100 * change / previous$Adjusted
    } else {
      NA_real_
    }
    fluidRow(
      column(4, wellPanel(strong("Latest adjusted close"),
                          h3(dollar(latest$Adjusted)))),
      column(4, wellPanel(strong("Daily / period change"),
                          h3(paste0(ifelse(change >= 0, "+", ""),
                                    dollar(change))),
                          span(ifelse(is.na(change_pct), "n/a",
                                      paste0(round(change_pct, 2), "%"))))),
      column(4, wellPanel(strong("Latest signal"),
                          h3(latest$Signal)))
    )
  })

  output$signal_table <- renderTable({
    d <- stock_data() %>%
      filter(Signal %in% c("Buy", "Sell")) %>%
      select(Date, Adjusted, SMA20, SMA50, Signal) %>%
      arrange(desc(Date)) %>%
      head(10)
    if (nrow(d) == 0) {
      data.frame(Message = "No Buy/Sell crossover signals in the selected period.")
    } else {
      d %>% mutate(
        Adjusted = round(Adjusted, 2),
        SMA20 = round(SMA20, 2),
        SMA50 = round(SMA50, 2)
      )
    }
  }, striped = TRUE, bordered = TRUE, spacing = "s")

  output$status_message <- renderText({
    d <- stock_data()
    paste("Loaded", nrow(d), "observations from",
          min(d$Date), "to", max(d$Date),
          "| Data source: Yahoo Finance")
  })
}

shinyApp(ui = ui, server = server)
