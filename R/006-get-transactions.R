#' Get transactions
#' https://developer.tdameritrade.com/transaction-history/apis/get/accounts/%7BaccountId%7D/transactions/%7BtransactionId%7D-0

source(here::here("./R/03_refresh_access_token.R"))

rameritrade::td_transactSearch(
  accountNumber = Sys.getenv("tda_real_account_number")
)
