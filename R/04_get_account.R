#' Get Account Data

source(here::here("./R/03_refresh_access_token.R"))

account <- rameritrade::td_accountData()
