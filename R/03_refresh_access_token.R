#' Refresh TDA Access Token

#' Load access token
refresh_token <- readRDS(file = here::here("./data/tda_token.rds"))

#' Generate new access token
access_token <- rameritrade::td_auth_accessToken(
  consumerKey = Sys.getenv("tda_consumer_key"), 
  refreshToken = refresh_token
)
