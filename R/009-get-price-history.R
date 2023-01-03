#' Refresh access token
source(here::here("./R/003-refresh-access-token.R"))

ohlc <- rameritrade::td_priceHistory(
    tickers = Sys.getenv("MARKET"),
    startDate = lubridate::today() - lubridate::years(30),
    endDate = lubridate::today(),
    freq = "daily")

head(ohlc)

tail(ohlc)
