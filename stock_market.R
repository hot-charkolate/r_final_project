# ---------------------------------------------------------------
# Historical daily prices from Yahoo Finance, 2000 onward
# Two routes: (A) a few tickers with tidyquant, (B) many tickers
# with yfR (caching, handles failures). Untested against live data;
# Yahoo changes its service often, so update packages if it breaks.
#
# install.packages(c("tidyquant", "yfR", "dplyr", "readr"))
# ---------------------------------------------------------------
library(tidyquant)
library(yfR)
library(dplyr)
library(readr)

start_date <- as.Date("2000-01-01")
end_date   <- Sys.Date()

# ---- A. A few tickers with tidyquant ---------------------------
prices_a <- tq_get(c("JPM", "XOM", "KO"),
                   get  = "stock.prices",
                   from = start_date,
                   to   = end_date)

# Columns: symbol, date, open, high, low, close, volume, adjusted
glimpse(prices_a)

# ---- B. Many tickers with yfR ----------------------------------
# Get a ticker list. tq_exchange() pulls listed symbols; it depends on
# an external website, so fall back to your own vector if it fails.
nyse <- tryCatch(tq_exchange("NYSE"), error = function(e) NULL)

if (!is.null(nyse)) {
  tickers <- nyse$symbol
  # Yahoo uses a hyphen for share classes: BRK.B -> BRK-B
  tickers <- gsub("\\.", "-", tickers)
} else {
  tickers <- c("JPM", "XOM", "KO", "GE", "BRK-B")
}

# Start small. Try the first 50 before running the whole exchange.

prices_b <- yf_get(
  tickers       = tickers,
  first_date    = start_date,
  last_date     = end_date,
  freq_data     = "daily",
  thresh_bad_data = 0.75,   # drops tickers with <75% of expected days
  do_cache      = TRUE,     # re-runs reuse downloaded data
  cache_folder  = "yf_cache",
  do_parallel   = FALSE,    # keep off at first to avoid rate limiting
  be_quiet      = FALSE
)

# Columns include: ticker, ref_date, price_open, price_high,
# price_low, price_close, volume, price_adjusted,
# ret_adjusted_prices, ret_closing_prices, cumret_adjusted_prices
glimpse(prices_b)

# ---- Which tickers failed or were dropped? ---------------------
missing <- setdiff(tickers, unique(prices_b$ticker))
message(length(missing), " tickers returned no usable data: ",
        paste(head(missing, 20), collapse = ", "))

# ---- Save so you don't have to re-download ---------------------
write_csv(prices_b, "nyse_prices_2000_onward.csv")