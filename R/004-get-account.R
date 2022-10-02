#' Get Account Data
#' https://developer.tdameritrade.com/account-access/apis/get/accounts/%7BaccountId%7D-0

source(here::here("./R/003-refresh-access-token.R"))

account <- rameritrade::td_accountData()
