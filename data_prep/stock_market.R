# Author: Charlie Dees
# Date: Dec 7, 2026

library(tidyquant)
library(tidyverse)

start_date <- as.Date('2000-01-01')
end_date   <- Sys.Date()

brands <- read_csv('../data/nyse_brand_tickers.csv') %>%
  filter(!is.na(ticker))

prices <- tq_get(brands$ticker,
                 get  = 'stock.prices',
                 from = start_date,
                 to   = end_date)

#write_csv(prices, '../data/nyse_prices_since_2000.csv')
