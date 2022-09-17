#' Generate TDA token
#' 
#' This script should only be run if a new authorization token needs to be 
#' generated. Generally this should only need to be done once unless it has 
#' been an extended period of time since last used (I believe, 30 days).

#' Get URL to obtain access code. Paste URL into browser and log in. After 
#' successful login, copy URL and paste it into `tda_access_token_url` variable 
#' in .Renviron and in `Sys.setenv` call below. Do not save the URL to a 
#' commit.
rameritrade::td_auth_loginURL(
  consumerKey = Sys.getenv("tda_consumer_key"), 
  callbackURL = Sys.getenv("tda_callback_url")
)

message(
  paste("Copy the url above into a web browser and log into TDA. After", 
         "logging in, copy the entire URL and paste into the", 
         "`tda_access_token_url` environment variable in ./.Renviron", 
        sep = " "
  )
)
