# settings ----
x_symbol <- "XLE"
y_symbol <- "XLV"
freq <- "5min"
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

#' Get price history
ohlc <- td_priceHistory(tickers = c(x_symbol, y_symbol), freq = freq)

ohlc.bak <- ohlc

# Split by symbol
ohlc <- split(ohlc, ohlc$symbol)

#' Convert datasets to xts
ohlc <- map(ohlc, ~ xts(.x[, -c(1:3)], order.by = as.POSIXct(.x$date_time), tz = "America/New_York"))

ohlc <- map(.x = ohlc, .f = tpc, atr_n = atr_n)

ohlc[x_symbol] <- map2(.x = ohlc[x_symbol], .y = ohlc[y_symbol], .f = trs, trs_fast_n = trs_fast_n, trs_slow_n = trs_slow_n)

ohlc[y_symbol] <- map2(.x = ohlc[y_symbol], .y = ohlc[x_symbol], .f = trs, trs_fast_n = trs_fast_n, trs_slow_n = trs_slow_n)

ohlc <- map(.x = ohlc, .f = tvc, vsma_n = vsma_n)

ohlc[x_symbol] <- map2(.x = ohlc[x_symbol], .y = ohlc[y_symbol], .f = trv, trv_fast_n = trv_fast_n, trv_slow_n = trv_slow_n)

ohlc[y_symbol] <- map2(.x = ohlc[y_symbol], .y = ohlc[x_symbol], .f = trv, trv_fast_n = trv_fast_n, trv_slow_n = trv_slow_n)

# print_daily_chart(x_symbol, subset = "last 2 days")
