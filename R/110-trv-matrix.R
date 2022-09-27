#' @title true-relative-volume
#' @description Given a watchlist name, identify the stocks with the heaviest 
#'   and lighest volume.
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
#' @param trv_fast_n Applies an EMA to `trv` based on the value of `trv_fast_n`
#' @param trv_slow_n Applies an EMA to `trv` based on the value of `trv_slow_n`

# settings ----
watchlist_name <- "ETFs"
tf <- "D1" # M1, M5, M15, M30, D1
include_today <- FALSE
vsma_n <- 20L
trv_fast_n <- 3L
trv_slow_n <- 8L

# libraries ----
library(dplyr)
library(ggplot2)
library(glue)
library(here)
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

ohlc <- map(.x = ohlc, .f = tvc, vsma_n = vsma_n)

last_tvc <- map_df(.x = ohlc, .f = ~last(.x)$tvc[[1]])

last_tvc <- pivot_longer(last_tvc, cols = everything(), names_to = "symbol", values_to = "tvc")

df_trv <- lapply(last_tvc$tvc, FUN = function(.x, .y) {.x - .y}, last_tvc$tvc)

df_trv <- do.call(rbind.data.frame, df_trv)

names(df_trv) <- last_tvc$symbol

df_trv <- mutate(df_trv, symbol = last_tvc$symbol)

df_trv <- pivot_longer(df_trv, cols = -symbol, names_to = "symbol2", values_to = "trv")

# plots ----
df_trv %>% 
  ggplot(aes(x = symbol, y = symbol2, fill = trv)) + 
  geom_tile() + 
  geom_text(aes(label = round(trv, digits = 2))) + 
  scale_fill_gradientn(colors = c("darkred", "white", "darkgreen"), values = c(0, 0.5, 1)) + 
  labs(
    title = "True Relative Volume", 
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
