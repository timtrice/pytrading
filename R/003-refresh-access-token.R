#' Refresh TDA Access Token

#' Load access token
refresh_token <- readRDS(file = here::here("./data/tda_token.rds"))

if (Sys.time() > refresh_token$refreshExpire)
  stop(
    paste(
      "Refresh token has expired. Run ./R/01_generate_tda_token.R and ", 
      "./R/02_generate_access_token.R to create a new token.", 
      sep = " "
    )
  )

#' Generate new access token
access_token <- rameritrade::td_auth_accessToken(
  consumerKey = Sys.getenv("tda_consumer_key"), 
  refreshToken = refresh_token
)
