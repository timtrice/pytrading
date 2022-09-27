#' Plot a line chart for TRS for all symbols in a wachtlist again a market symbol.

# settings ----
watchlist_name <- "4000 - Sector ETFs"
market <- "SPY"
period_type <- "year"
period <- 1
frequency_type <- "daily"
frequency <- 1
# end_date <- format(Sys.time(), "%F %H:%M:%S")
need_extended_hours_data <- FALSE
atr_n <- 10L
trs_fast_n <- 3L
trs_slow_n <- 8L

# libraries ----
library(dplyr)
library(ggplot2)
library(glue)
library(here)
library(hrbrthemes)
library(lubridate)
library(purrr)
library(quantmod)
library(rameritrade)
library(tibble)
library(tidyr)

# access token ----
#' Refresh access token
source(here("./R/003-refresh-access-token.R"))

# functions ----
#' Functions
source(here("./R/functions.R"))

# data ----

#' Get watchlists
watchlists <-td_get_watchlists(Sys.getenv("tda_real_account_number"))

#' Filter on specified watchlist
watchlist <- 
  watchlists %>% 
  filter(name == watchlist_name) %>% 
  unnest(cols = "instrument")

ohlc <- td_price_history(
  symbols = c(market, watchlist$symbol), 
  period_type = period_type, 
  period = period, 
  frequency_type = frequency_type, 
  frequency = frequency, 
  need_extended_hours_data = need_extended_hours_data
)

ohlc <- split(ohlc, ohlc$symbol)

#' Convert datasets to xts
ohlc <- map(ohlc, ~ xts(.x[, -c(1:3)], order.by = as.POSIXct(.x$date_time), tz = "America/New_York"))

# * (`tpc`) true price change ----
ohlc <- map(.x = ohlc, .f = tpc, atr_n = atr_n)

# * (`trs`) true relative strength ----
ohlc <- map_at(
  .x = ohlc, 
  .at = vars(-{{market}}), 
  .f = ~trs(
    x = .x, 
    y = ohlc[[market]], 
    trs_fast_n = trs_fast_n, 
    trs_slow_n = trs_slow_n
  )
)

ohlc <- map(.x = ohlc, .f = ~ as_tibble(fortify.zoo(.x, names = "date_time")))

ohlc <- map2_df(.x = ohlc[watchlist$symbol], .y = watchlist$symbol, .f = ~ mutate(.x, symbol = .y))

  # plot ----
ohlc %>% 
  group_by(symbol) %>% 
  arrange(symbol, date_time) %>% 
  select(date_time, symbol, trs_f, trs_s) %>% 
  filter(date_time >= Sys.Date() - days(70)) %>% 
  pivot_longer(
    cols = c(trs_f, trs_s), 
    names_to = "key", 
    values_to = "value"
  ) %>% 
  ggplot(aes(x = date_time, y = value, group = key, color = key)) + 
  geom_line() + 
  geom_hline(yintercept = 0, color = "black") + 
  facet_grid(rows = vars(symbol), scales = "free") + 
  scale_color_manual(guide = "none", values = c("#0000FF", "#FF0000")) +
  labs(
    title = "True Relative Strength", 
    subtitle = stringr::str_to_title(frequency_type), 
    x = "Date", 
    y = "TRS"
  ) + 
  theme_bw()
