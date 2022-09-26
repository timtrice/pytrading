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
#' @param vsma_n The number of bars to calculate Volume SMA. If the data is 
#'   intraday then the vsma will be calculated by that time period per the last 
#'   `vsma_n` bars. For example, a `vsma_n` for a 5m chart will calculate the 
#'   VSMA for that specific time period. If the data is daily or larger, it is 
#'   simply calculated over the last n bars. 
#' @param atr_n The ATR period to be applied to price change.
#' @param trs_fast_n Applies an EMA to `trs` based on the value of `trs_fast_n`
#' @param trs_slow_n Applies an EMA to `trs` based on the value of `trs_slow_n`
#' @param trv_fast_n Applies an EMA to `trv` based on the value of `trv_fast_n`
#' @param trv_slow_n Applies an EMA to `trv` based on the value of `trv_slow_n`

# default settings ----
#' Returns a 5-day 5m OHLC dataset for all SPDR Sector ETFs
watchlist_name <- "4000 - Sector ETFs"
period_type <- "year"
period <- 1
frequency_type <- "daily"
frequency <- 1
# end_date <- Sys.Date()
need_extended_hours_data <- FALSE
vsma_n <- 20L
atr_n <- 10L
trs_fast_n <- 3L
trs_slow_n <- 8L
trv_fast_n <- 3L
trv_slow_n <- 8L

# libraries ----
library(dplyr)
library(ggplot2)
library(glue)
library(here)
library(lubridate)
library(purrr)
library(quantmod)
library(rameritrade)
library(tidyr)

# access token ----
#' Refresh access token
source(here("./R/03-refresh-access-token.R"))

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

if (exists("end_date")) {
  
  ohlc <- td_price_history(
    symbols = c("SPY", watchlist$symbol), 
    frequency_type = frequency_type, 
    frequency = frequency, 
    end_date = end_date, 
    start_date = start_date, 
    need_extended_hours_data = need_extended_hours_data
  )
  
} else {
  
  ohlc <- td_price_history(
    symbols = c("SPY", watchlist$symbol), 
    period_type = period_type, 
    period = period, 
    frequency_type = frequency_type, 
    frequency = frequency, 
    need_extended_hours_data = need_extended_hours_data
  )
  
}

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
    subtitle = "TRS of x versus y", 
    caption = glue("{format({Sys.Date()}, format = '%F')} ({frequency} {frequency_type})"), 
    x = "", 
    y = ""
  ) + 
  theme_bw() + 
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), 
    legend.position = "none"
  )
