#' Refresh access token
source(here::here("./R/003-refresh-access-token.R"))

# ohlc <- rameritrade::td_priceHistory(symbol = "AAPL", freq = "M1")
# head(ohlc)
# tail(ohlc)
# 
# ohlc <- rameritrade::td_priceHistory(symbol = "AAPL", freq = "M5")
# head(ohlc)
# tail(ohlc)
# 
# ohlc <- rameritrade::td_priceHistory(symbol = "AAPL", freq = "M15")
# head(ohlc)
# tail(ohlc)
# 
# ohlc <- rameritrade::td_priceHistory(symbol = "AAPL", freq = "M30")
# head(ohlc)
# tail(ohlc)

ohlc <- rameritrade::td_priceHistory(symbol = "AAPL", freq = "D1")
head(ohlc)
tail(ohlc)
