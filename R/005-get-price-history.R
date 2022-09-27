symbols <- c("AAPL")

library(here)
library(rameritrade)

refresh_token <- readRDS(file = here("./data/tda_token.rds"))

#' Generate new access token if token < 30 minutes old
access_token <- td_auth_accessToken(
  consumerKey = Sys.getenv("tda_consumer_key"), 
  refreshToken = refresh_token
)

ohlc <- rameritrade:::td_price_history(
  symbol = symbols, 
  period_type = "day",
  period = 5,
  frequency_type = "minute", 
  frequency = 5, 
  end_date = "2022-09-13 11:45:00",
  start_date = "2022-09-09 11:45:00",
  need_extended_hours_data = FALSE
)
