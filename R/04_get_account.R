#' Get Account Data
#' https://developer.tdameritrade.com/account-access/apis/get/accounts/%7BaccountId%7D-0

source(here::here("./R/03_refresh_access_token.R"))

account <- rameritrade::td_accountData()
