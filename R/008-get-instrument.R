#' Get instrument details
#' https://developer.tdameritrade.com/instruments/apis/get/instruments/%7Bcusip%7D

source(here::here("./R/003-refresh-access-token.R"))

instrument <- rameritrade::td_symbolDetail(ticker = params$stock)
