
# BDA400 - Technical Analysis
# Assignment 1
# Stock Data Import and Statistics

# Load required packages
library(quantmod)
library(TTR)
library(ggplot2)
library(dplyr)

# Function 1: Calculate statistical mode
calculate_mode <- function(x) {
  x <- na.omit(x)
  unique_values <- unique(x)
  unique_values[which.max(tabulate(match(x, unique_values)))]
}

# Function 2: Load stock data from portfolio.txt
load_stock_data <- function(file = "portfolio.txt") {
  
  symbols <- readLines(file)
  symbols <- trimws(symbols)
  symbols <- symbols[symbols != ""]
  
  stock_data <- list()
  
  for (symbol in symbols) {
    
    cat("Downloading:", symbol, "\n")
    
    tryCatch({
      
      data <- getSymbols(
        symbol,
        src = "yahoo",
        from = Sys.Date() - 365,
        to = Sys.Date(),
        auto.assign = FALSE
      )
      
      stock_data[[symbol]] <- data.frame(
        Date = index(data),
        coredata(data)
      )
      
    }, error = function(e) {
      message("Could not download ", symbol, ": ", e$message)
    })
  }
  
  return(stock_data)
}

# Function 3: Calculate stock statistics
calculate_statistics <- function(stock_data) {
  
  results <- data.frame()
  
  for (symbol in names(stock_data)) {
    
    data <- stock_data[[symbol]]
    
    # Use adjusted closing prices
    adjusted_column <- grep("Adjusted$", names(data), value = TRUE)
    
    prices <- as.numeric(data[[adjusted_column[1]]])
    prices <- na.omit(prices)
    
    # Calculate 20-day simple moving average
    moving_average <- SMA(prices, n = 20)
    
    statistics <- data.frame(
      Stock = symbol,
      Moving_Average_20_Day = round(tail(moving_average, 1), 2),
      Mean = round(mean(prices), 2),
      Mode = round(calculate_mode(prices), 2),
      Median = round(median(prices), 2),
      Standard_Deviation = round(sd(prices), 2)
    )
    
    results <- rbind(results, statistics)
  }
  
  return(results)
}

# Load the stock data
stock_data <- load_stock_data()

# Calculate statistics
stock_statistics <- calculate_statistics(stock_data)

# Display results
print(stock_statistics)
