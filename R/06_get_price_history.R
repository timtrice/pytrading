library(dplyr)
library(googlesheets4)
library(here)
library(lubridate)
library(purrr)
library(rameritrade)
library(readr)

trades <- read_sheet(
  ss = Sys.getenv("gd_ss_statistics"), 
  sheet = "Raw Transactions (timtrice)", 
)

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

#' Group trades by `symbol`, `exp`, `strike`, and `type`. 
#' Filter out Futures as there are too many and I never had a trade plan for 
#' these unfortunately.
#' Convert `exec_time_open` and `exec_time_close` to `date_open` and 
#' `date_close`. 
df <- 
  trades %>% 
  group_by(symbol, exp, strike, type) %>% 
  filter(
    type != "FUTURE", 
    floor_date(exec_time_close, unit = "day") >= "2022-01-17"
  ) %>% 
  summarise(
    date_open = floor_date(min(exec_time_open, na.rm = TRUE), unit = "day"), 
    date_close = floor_date(max(exec_time_close, na.rm = TRUE), unit = "day")
  ) %>% 
  ungroup() %>%
  distinct() %>% 
  group_by(symbol) %>% 
  summarise(
    date_open = min(date_open), 
    date_close = max(date_close)
  )

symbols <- df$symbol
start_date <- as_date(df$date_open) - days(28)
end_date <- as_date(df$date_close)

price_history <- map_dfr(
  .x = 1:length(symbols), 
  .f = ~td_priceHistory(
    tickers = symbols[.x], 
    freq = "5min", 
    startDate = start_date[.x], 
    endDate = end_date[.x]
  ) 
)

saveRDS(price_history, file = here("./price_history.rds"))
