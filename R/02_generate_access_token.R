#' Create and Save Access Token
#' 
#' Must run ./R/01_generate_tda_token.R first to populate `tda_access_token_url`
#' system environment variable.
#' 
#' This only needs to be run once to generate the access token. Not to refresh 
#' it.

if (Sys.getenv("tda_access_token_url" == ""))
  stop(
    paste(
      "Must run ./R/01_generate_tda_token.R first and populate the", 
      "`tda_access_token_url` environment variable.", 
      sep = " "
    )
  )

refresh_token <- rameritrade::td_auth_refreshToken(
  consumerKey = Sys.getenv("tda_consumer_key"), 
  callbackURL = Sys.getenv("tda_callback_url"), 
  codeToken = Sys.getenv("tda_access_token_url")
)

saveRDS(refresh_token, file = here::here("./data/tda_token.rds"))
