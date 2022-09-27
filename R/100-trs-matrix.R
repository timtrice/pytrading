#' @title true-relative-strength
#' @description Given a watchlist name, identify the strongest and weakest 
#'   stocks within that watchlist for potential trade opportunities. 
#' @param watchlist_name Name of watchlist as listed in TD Ameritrade. Not all 
#'   watchlists are available. And I'm not sure how the TDA API distinguishes as 
#'   all of my watchlists were created in ThinkOrSwim but only some appear. The 
#'   lists that are available though are found online in account. And they can 
#'   be modified there, as well.
#' @param period_type The type of period to show. Valid values are day, month, 
#'   year, or ytd (year to date).
#' @param period The number of periods to show. 
#' @param frequency_type The type of frequency with which a new candle is 
#'   formed.
#' @param frequency The number of the frequencyType to be included in each 
#'   candle.
#' @param start_date First date of observations to retrieve. Time is ignored. 
#' @param end_date Last date of observations to retrieve. Time is ignored. 
#' @param need_extended_hours_data Should extended data be included?
#' @param atr_n The ATR period to be applied to price change.
#' @param trs_fast_n Applies an EMA to `trs` based on the value of `trs_fast_n`
#' @param trs_slow_n Applies an EMA to `trs` based on the value of `trs_slow_n`

# settings ----
watchlist_name <- "ETFs"
tf <- "D1" # M1, M5, M15, M30, D1
include_today <- TRUE
atr_n <- 10L
trs_fast_n <- 3L
trs_slow_n <- 8L

# libraries ----
library(dplyr)
library(ggplot2)
library(glue)
library(here)
library(kableExtra)
library(purrr)
library(quantmod)
library(rameritrade)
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

if (tf == "D1" & include_today) {
  
  ohlc <- td_price_history(
    symbols = c("SPY", watchlist$symbol), 
    period_type = "year", 
    period = 1, 
    frequency_type = "daily", 
    frequency = 1, 
    end_date = format(Sys.time(), format = "%F")
  )

} else if (tf == "D1" & !include_today) {

  ohlc <- td_price_history(
    symbols = c("SPY", watchlist$symbol), 
    period_type = "year", 
    period = 1, 
    frequency_type = "daily", 
    frequency = 1
  )
  
} else if (tf == "M5" & include_today) {
  ohlc <- td_price_history(
    symbols = c("SPY", watchlist$symbol), 
    frequency_type = "minute", 
    frequency = 5, 
    start_date = format(Sys.time() - lubridate::weeks(180), format = "%F %R"), 
    end_date = format(Sys.time(), format = "%F %R")
  )

} else if (tf == "M5" & !include_today) {
  ohlc <- td_price_history(
    symbols = c("SPY", watchlist$symbol), 
    period_type = "day", 
    period = 5, 
    frequency_type = "minute", 
    frequency = 5
  )
  
}

last_observation <- last(ohlc$date_time)

ohlc <- split(ohlc, ohlc$symbol)

#' Convert datasets to xts
ohlc <- map(ohlc, ~ xts(.x[, -c(1:3)], order.by = as.POSIXct(.x$date_time), tz = "America/New_York"))

ohlc <- map(.x = ohlc, .f = tpc, atr_n = atr_n)

last_tpc <- map_df(.x = ohlc, .f = ~last(.x)$tpc[[1]])

last_tpc <- pivot_longer(last_tpc, cols = everything(), names_to = "symbol", values_to = "tpc")

df_trs <- lapply(last_tpc$tpc, FUN = function(.x, .y) {.x - .y}, last_tpc$tpc)

df_trs <- do.call(rbind.data.frame, df_trs)

names(df_trs) <- last_tpc$symbol

df_trs <- mutate(df_trs, symbol = last_tpc$symbol)

df_trs <- pivot_longer(df_trs, cols = -symbol, names_to = "symbol2", values_to = "trs")

# plots ----
df_trs %>% 
  ggplot(aes(x = symbol, y = symbol2, fill = trs)) + 
  geom_tile() + 
  geom_text(aes(label = round(trs, digits = 2))) + 
  scale_fill_gradientn(colors = c("darkred", "white", "darkgreen"), values = c(0, 0.5, 1)) + 
  labs(
    title = "True Relative Strength", 
    subtitle = glue("{format(last_observation, format = '%F')} ({tf})"),
    caption = "x versus y", 
    x = "", 
    y = ""
  ) + 
  theme_bw() + 
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), 
    legend.position = "none"
  )

# table ----

# Strongest
df_trs %>% 
  group_by(symbol) %>% 
  slice_max(trs) %>%
  ungroup() %>% 
  slice_max(trs, n = 10L) %>% 
  select(symbol, trs) %>% 
  kbl(
    caption = glue("Ten Strongest in {watchlist_name}"), 
    digits = 2, 
    col.names = c("Symbol", "Relative Strength"), 
  ) %>% 
  kable_paper("hover", full_width = FALSE)

# Weakest
df_trs %>% 
  group_by(symbol) %>% 
  slice_min(trs) %>%
  ungroup() %>% 
  slice_min(trs, n = 10L) %>% 
  select(symbol, trs) %>% 
  kbl(
    caption = glue("Ten Strongest in {watchlist_name}"), 
    digits = 2, 
    col.names = c("Symbol", "Relative Strength"), 
  ) %>% 
  kable_paper("hover", full_width = FALSE)
