#' Only run this script if a new token needs to be generated.

library(here)
library(rameritrade)

#' Get URL to obtain access code. Paste URL into browser and log in. After 
#' successful login, copy URL and paste it into `tda_access_token_url` variable 
#' in .Renviron and in `Sys.setenv` call below. Do not save the URL to a 
#' commit.
td_auth_loginURL(
  consumerKey = Sys.getenv("tda_consumer_key"), 
  callbackURL = Sys.getenv("tda_callback_url")
)

Sys.setenv(tda_access_token_url = "") #' !!DO NOT COMMIT!!

refresh_token <- td_auth_refreshToken(
  consumerKey = Sys.getenv("tda_consumer_key"), 
  callbackURL = Sys.getenv("tda_callback_url"), 
  codeToken = Sys.getenv("tda_access_token_url")
)

saveRDS(refresh_token, file = here("tda_token.rds"))
