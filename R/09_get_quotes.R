#' Get Quotes
#' https://developer.tdameritrade.com/quotes/apis/get/marketdata/quotes

source(here::here("./R/03_refresh_access_token.R"))

quotes <- rameritrade::td_get_quotes(symbols = symbols)
