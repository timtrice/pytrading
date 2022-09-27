# settings ----
x_symbol <- "SPY"
y_symbol <- "QQQ"
frequency_type <- "minute"
frequency <- 5
end_date <- format(Sys.time(), "%F %H:%M:%S")
vsma_n <- 10L
atr_n <- 10L
ema_fast_n <- trs_fast_n <- trv_fast_n <- 3L
ema_slow_n <- trs_slow_n <- trv_slow_n <- 8L

# libraries ----
library(glue)
library(here)
library(purrr)
library(quantmod)
library(rameritrade)

# access token ----
#' Refresh access token
source(here("./R/003-refresh-access-token.R"))

# functions ----
#' Functions
source(here("./R/functions.R"))

# data ----

#' Get price history
  ohlc <- td_price_history(
    symbols = c(x_symbol, y_symbol), 
    frequency_type = frequency_type, 
    frequency = frequency, 
    end_date = end_date
  )

ohlc <- split(ohlc, ohlc$symbol)

#' Convert each dataframe object to XTS
ohlc <- map(
  .x = ohlc, 
  .f = ~xts(x = .x[, -c(1:2)], order.by = as.POSIXct(.x$date_time), tz = "America/New_York")
)

# * tpc - true price change ----
ohlc <- map(.x = ohlc, .f = tpc, atr_n = atr_n)

# * trs - true relative strength ----
ohlc[x_symbol] <- map2(
  .x = ohlc[x_symbol], 
  .y = ohlc[y_symbol], 
  .f = trs, trs_fast_n = trs_fast_n, trs_slow_n = trs_slow_n
)

# * tvc - true volume change ----
ohlc <- map(.x = ohlc, .f = tvc, vsma_n = vsma_n)

# * trv - true relative volume ----
ohlc[x_symbol] <- map2(
  .x = ohlc[x_symbol],
  .y = ohlc[y_symbol], 
  .f = trv, trv_fast_n = trv_fast_n, trv_slow_n = trv_slow_n)

# plot ----
chob <- 
  chartSeries(
    x = ohlc[[x_symbol]], 
    type = "candlesticks",
    subset = "last 78",
    name = glue("{x_symbol} (v. {y_symbol})"),
    log.scale = FALSE,
    TA = c(
      addEMA(n = ema_fast_n, col = "blue", on = 1),
      addEMA(n = ema_slow_n, col = "red", on = 1),
      addVo(),
      addTA(ta = ohlc[[x_symbol]]$vsma, col = "red", on = 2), 
      addTA(ta = ohlc[[x_symbol]]$trv_f, col = "blue", on = NA),
      addTA(ta = ohlc[[x_symbol]]$trv_s, col = "red", on = 3),
      addLines(h = 0, col = 'black', on = 3), 
      addTA(ta = ohlc[[x_symbol]]$trs_f, col = "blue", on = NA),
      addTA(ta = ohlc[[x_symbol]]$trs_s, col = "red", on = 4),
      addLines(h = 0, col = 'black', on = 4)
    ), 
    theme = "white",
    plot = FALSE, 
    up.col = "white",
    dn.col = "black"
  )

#' #' Adjust `vsma` based on the scale of `addVo`
#' Find the TA element for "vsma"
x <- map(
  .x = chob@passed.args$TA,
  .f = ~sum(stringr::str_detect(deparse(.x), "vsma"))
)

y <- which(x > 0)

#' Find the scale for volume
vol_scale <- chob@passed.args$TA[[y - 1]]@params$vol.scale[[1]]
vsma <- chob@passed.args$TA[[y]]@TA.values

#' Calculate new vsma
new_vsma <- vsma/vol_scale

#' Replace vsma
chob@passed.args$TA[[y]]@TA.values <- new_vsma

quantmod:::chartSeries.chob(chob)

rm(chob)
