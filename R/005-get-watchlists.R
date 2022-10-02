#' Get Watchlist(s)
#' https://developer.tdameritrade.com/transaction-history/apis

source(here::here("./R/003-refresh-access-token.R"))

watchlists <- rameritrade::td_get_watchlists(Sys.getenv("tda_real_account_number"))
