#' Get Quotes
#' https://developer.tdameritrade.com/quotes/apis/get/marketdata/quotes

source(here::here("./R/003-refresh-access-token.R"))

quotes <- rameritrade::td_get_quotes(symbols = symbols)
