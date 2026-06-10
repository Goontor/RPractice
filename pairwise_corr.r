
# FILTERING FUNCTIONS

filter_and_sort_symbols <- function(symbols) {
  # Name: filter_and_sort_symbols
  # Purpose: Convert to upper case if not and remove any non valid symbols
  # Input: symbols = vector of stock tickers
  # Output: filtered_symbols = filtered symbols
  
  # Convert to uppercase
  symbols <- toupper(symbols)
  
  #Validate the symbols name
  valid_symbols <- regexpr("(^[A-Z]{2,4}$)|(^[0-9]{4}\\.[A-Z]{1,2}$)",symbols)
  
  #Return only the valid ones
  return(sort(symbols[valid_symbols==1]))
}

extract_prices <- function(filtered_symbols,file_path){
  # Name: extract_prices
  # Purpose: Read price data from a given file
  # Input: filtered_symbols = vector of symbols,
  #          file_path = location of the historical_price_file
  # Output: prices= data.frame of price per symbol
  
  #Read in the csv file
  all_prices <- read.csv(file = file_path, header = TRUE,
                         stringsAsFactors = FALSE)
  
  # Make the dates row names 
  rownames(all_prices) <- all_prices$Date
  
  #Remove the date column 
  all_prices$Date<- NULL
  
  #Extract only th relevant data
  valid_columns<-colnames(all_prices) %in% filtered_symbols
  return(all_prices[,valid_columns])
}

filter_prices <- function(prices){
  # Name: filter_prices
  # Purpose: Identify rows with missing values
  # Input: prices = data.frame of prices
  # Output: missing_rows = vector of indexes with missing data in any column
  
  #Returns a boolean vector of good or bad rows
  valid_rows <- complete.cases(prices)
  
  #Identify the index of the missing rows
  missing_rows <- which(valid_rows == FALSE)
  
  return(missing_rows)
}


# MATHEMATICAL FUNCTIONS

compute_pairwise_correlations <- function(prices){
  # Name: compute_pairwise_correlations
  # Purpose: Calculates the pairwise correlation of returns an plots
  # the pairwise relationships
  # Input: prices = data.frame of prices
  # Output: correlation_matix = A Correlation matrix
  
  # Convert prices to returns
  returns <- apply(prices, 2,function(x) diff(log(x)))
  
  # Plot all the pairwise relationships
  pairs(returns,main = "Pairwise return scatter plot")
  
  #Compute the pairwise correlation
  correlation_matrix <- cor(returns, use="complete.obs")
  return(correlation_matrix)
}

path <- "C:\\Users\\clave\\Documents\\Playground\\resources\\historical_data.csv"
filtered_symbols <- filter_and_sort_symbols(c("AAPL","BA","CME","CVX","GS",
                                              "IBM","TEVA","XOM"))
price_df = extract_prices(filtered_symbols = filtered_symbols,
               file_path = path)
filter_prices(price_df)
compute_pairwise_correlations(price_df)
