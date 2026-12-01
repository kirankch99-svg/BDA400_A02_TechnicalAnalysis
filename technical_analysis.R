load_stock_data <- function(file_name)
{
  symbols <- readLines(file_name)
  
  stock_list <- list()
  
  for(sym in symbols)
  {
    stock_data <- getSymbols(sym,
                             src = "yahoo",
                             auto.assign = FALSE)
    
    stock_list[[sym]] <- stock_data
  }
  
  return(stock_list)
}

get_mode <- function(x)
{
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

calculate_statistics <- function(stock_data)
{
  close_prices <- as.numeric(Cl(stock_data))
  
  moving_average <- SMA(close_prices, n = 20)
  
  statistics <- list(
    Mean = mean(close_prices, na.rm = TRUE),
    Median = median(close_prices, na.rm = TRUE),
    Mode = get_mode(close_prices),
    SD = sd(close_prices, na.rm = TRUE),
    MovingAverage = tail(moving_average, 1)
  )
  
  return(statistics)
}

stocks <- load_stock_data("portfolio.txt")

for(name in names(stocks))
{
  cat("\n====================\n")
  cat("Stock:", name, "\n")
  print(head(stocks[[name]]))
}

for(name in names(stocks))
{
  stats <- calculate_statistics(stocks[[name]])
  
  cat("\n====================\n")
  cat("Statistics for", name, "\n")
  print(stats)
}

for(name in names(stocks))
{
  chartSeries(stocks[[name]],
              name = name,
              theme = chartTheme("white"))
}
