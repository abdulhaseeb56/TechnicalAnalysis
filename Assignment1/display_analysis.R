
# BDA400 - Technical Analysis
# Assignment 1 - Data Display and Visualization

# Run the stock analysis script
source("stock_analysis.R")

# Display calculated statistics
cat("\n===== STOCK STATISTICS =====\n")
print(stock_statistics)

# Display first six rows of each stock
cat("\n===== IMPORTED STOCK DATA =====\n")

for (symbol in names(stock_data)) {
  
  cat("\nStock:", symbol, "\n")
  
  print(head(stock_data[[symbol]]))
}

# Create stock price visualizations

for (symbol in names(stock_data)) {
  
  data <- stock_data[[symbol]]
  
  # Extract adjusted closing prices
  adjusted_column <- grep(
    "Adjusted$",
    names(data),
    value = TRUE
  )
  
  prices <- as.numeric(data[[adjusted_column[1]]])
  
  # Calculate 20-day moving average
  moving_average <- SMA(prices, n = 20)
  
  # Prepare plotting data
  plot_data <- data.frame(
    Date = data$Date,
    Price = prices,
    Moving_Average = as.numeric(moving_average)
  )
  
  # Create visualization
  p <- ggplot(plot_data, aes(x = Date)) +
    geom_line(aes(y = Price, color = "Stock Price")) +
    geom_line(
      aes(y = Moving_Average, color = "20-Day Moving Average"),
      linewidth = 0.8
    ) +
    labs(
      title = paste(symbol, "Stock Price Analysis"),
      x = "Date",
      y = "Adjusted Closing Price (USD)",
      color = "Indicator"
    ) +
    theme_minimal()
  
  print(p)
}
