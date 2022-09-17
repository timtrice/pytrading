#' Get instrument details
#' https://developer.tdameritrade.com/instruments/apis/get/instruments/%7Bcusip%7D

source(here::here("./R/03_refresh_access_token.R"))

instrument <- td_symbolDetail(ticker = "AAPL")
