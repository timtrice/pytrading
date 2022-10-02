#' @title Get Data
#' @description Get price history and build studies

## ----libraries----------------------------------------------------------------
library(dplyr)
library(glue)
library(here)
library(lubridate)
library(purrr)
library(quantmod)
library(tibble)
library(tidyr)
library(reticulate)

## ----access-token-------------------------------------------------------------
#' Refresh access token
# source(here("./R/003-refresh-access-token.R"))

## ----functions----------------------------------------------------------------
source(here("./R/functions.R"))

## ----watchlists---------------------------------------------------------------

# This python script uses the python TDA API library to get all watchlists in 
# the acccount.
source_python(here::here("./py/005-get-watchlists.py"))

#' Filter on specified watchlist
watchlist <- filter(watchlists, name == params$watchlist_name)

##----symbols-------------------------------------------------------------------
symbols <- unique(
  c(params$stock, params$sector, params$market, watchlist$instrument.symbol)
)

## ----instrument-details-------------------------------------------------------
# This script will retrieve fundamental details on symbols. The advantage here 
# is that it has the symbols' description (e.g., company name), exchange, and 
# dividend info which could come in handy on plots.

py$symbols = symbols
source_python(here::here("./py/008-get-instrument.py"))

## ----price-history------------------------------------------------------------
# Get OHLC data for all symbols
ohlc <- map_df(
  .x = symbols, 
  .f = function(x) {
    py$symbol <- x
    py$frequency <- params$frequency
    source_python(here::here("./py/009-get-price-history.py"))
    return (ohlc)
  }
)

# Get date and time of last observation
last_observation <- last(ohlc$datetime)

# Format a subttitle for all plots showing the date (if weekly or daily) and 
# time (if intraday) along with the frequency.
if (!(params$frequency %in% c("W1", "D1"))) {
  subtitle <- glue(
    "{format(last_observation, format = '%F %T %Z')} ({params$freq})"
  )
} else {
  subtitle <- glue(
    "{format(last_observation, format = '%F')} ({params$freq})"
  )
}

# Split both datasets by symbol
ohlc <- split(ohlc, f = ohlc$symbol)

# Convert all to xts
ohlc <- map(
  .x = ohlc, 
  .f = ~ xts(
    x = .x[, -c(1:2)], 
    order.by = as.POSIXct(.x$datetime), 
    tz = "America/New_York"
  )
)
  
## ----true-price-change--------------------------------------------------------
ohlc <- map(.x = ohlc, .f = tpc, atr_n = params$atr_n)

## ----true-relative-strength---------------------------------------------------
ohlc <- map_at(
  .x = ohlc, 
  .at = vars(-{params$market}), 
  .f = ~ trs(
    x = .x, 
    y = ohlc[[params$market]]
  )
)

## ----true-volume-change-------------------------------------------------------
ohlc <- map(.x = ohlc, .f = tvc, vsma_n = params$vsma_n)

## ----true-relative-volume-----------------------------------------------------
ohlc <- map_at(
  .x = ohlc, 
  .at = vars(-{params$market}), 
  .f = ~ trv(
    x = .x, 
    y = ohlc[[params$market]]
  )
)

## ----studies------------------------------------------------------------------
# ohlc <- map_at(
#   .x = ohlc, 
#   .at = vars(-{params$market}), 
#   .f = function(x) {
#     x$ema_f <- EMA(Cl(x), n = params$ema_fast_n)
#     x$ema_s <- EMA(Cl(x), n = params$ema_slow_n)
#     x$trs_f <- EMA(x$trs, n = params$trs_fast_n)
#     x$trs_s <- EMA(x$trs, n = params$trs_slow_n)
#     x$trv_f <- EMA(x$trv, n = params$trv_fast_n)
#     x$trv_s <- EMA(x$trv, n = params$trv_slow_n)
#     return(x)
#   }
# )
# 
# # `params$market` is not going to have a `trs` or `trv`. Nonetheless, create 
# # one based off `tpc` and `tvc`, respectively.
# ohlc[[params$market]]$ema_f <- EMA(
#   Cl(ohlc[[params$market]]), n = params$ema_fast_n
# )
# 
# ohlc[[params$market]]$ema_s <- EMA(
#   Cl(ohlc[[params$market]]), n = params$ema_fast_n
# )
# 
# ohlc[[params$market]]$trs_f <- EMA(
#   ohlc[[params$market]]$tpc, n = params$trs_fast_n
# )
# 
# ohlc[[params$market]]$trs_s <- EMA(
#   ohlc[[params$market]]$tpc, n = params$trs_slow_n
# )
# 
# ohlc[[params$market]]$trv_f <- EMA(
#   ohlc[[params$market]]$tvc, n = params$trv_fast_n
# )
# 
# ohlc[[params$market]]$trv_s <- EMA(
#   ohlc[[params$market]]$tvc, n = params$trv_slow_n
# )
