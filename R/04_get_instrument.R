library(rameritrade)

#' Load access token
refresh_token <- readRDS(file = here("tda_token.rds"))

#' Generate new access token
access_token <- td_auth_accessToken(
  consumerKey = Sys.getenv("tda_consumer_key"), 
  refreshToken = refresh_token
)

instrument <- td_symbolDetail(ticker = "AAPL")

str(instrument)
