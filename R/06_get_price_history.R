#' Get Price History
#' https://developer.tdameritrade.com/price-history/apis/get/marketdata/%7Bsymbol%7D/pricehistory

source(here::here("./R/03_refresh_access_token.R"))

rameritrade::td_priceHistory(
  tickers = "AAPL", 
  freq = "5min", 
  startDate = Sys.Date() - lubridate::days(30)
)
