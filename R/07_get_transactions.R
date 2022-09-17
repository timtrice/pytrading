library(here)
library(rameritrade)

refresh_token <- readRDS(file = here("tda_token.rds"))

#' Refresh token for an additional 90 days.
refresh_token <- td_auth_refreshToken(
  consumerKey = Sys.getenv("tda_consumer_key"), 
  codeToken = refresh_token
)

saveRDS(object = refresh_token, file = here("tda_token.rds"))

#' Generate new access token if token < 30 minutes old
access_token <- td_auth_accessToken(
  consumerKey = Sys.getenv("tda_consumer_key"), 
  refreshToken = refresh_token
)


transactions <- td_transactSearch(
  accountNumber = Sys.getenv("tda_real_account_number")
)
