#' Gap Analysis
#' 
#' There are many different types of gaps in the market. The one's this script 
#' is most concerned about is full gaps and partial gaps. 
#' 
#' A Full Gap Up is defined as when the open is greater than the previous high. 
#' A Full Gap Down is when the open is less than the low of the previous bar.
#' 
#' A Partial Gap Up is defined as when the open is greater than the previous 
#' bar's close but less than the previous bar's high. A Partial Gap Down is 
#' when the open is less than the close of the previous bar but greater than 
#' the low of the previous bar. 
#' 
#' Then we have reversals and continuations. Reversals is when the close is in 
#' the opposite direction of a gap. For example, a Full Gap Up Reversa means 
#' the open was greater than yesterday's high but the current bar's close was 
#' less than the current bar's open. A continuation would be a close in the 
#' direction of the gap. For example, a Full Gap Up Continuation would be an 
#' open greater than the previous bar's high and a close greater than the 
#' current bar's open.
#' 
#' In the plot produced below, red colors are reversals and greens are 
#' continuations. Traingles represent full gaps and circles represent partial 
#' gaps. If the icon is above the bar it is a gap up. An icon below the bar is 
#' a gap down.

# settings ----
symbol <- "SPY"
period_type <- "year"
period <- 1
frequency_type <- "daily"
frequency <- 1
end_date <- format(Sys.time(), "%F %H:%M:%S")

# libraries ----
library(glue)
library(here)
library(quantmod)
library(rameritrade)

# access token ----
#' Refresh access token
source(here("./R/003-refresh-access-token.R"))

# functions ----
#' Functions
source(here("./R/functions.R"))

# data ----
if (tf == "D1" & include_today) {
  
  ohlc <- td_price_history(
    symbols = symbol, 
    period_type = "year", 
    period = 1, 
    frequency_type = "daily", 
    frequency = 1, 
    end_date = format(Sys.time(), format = "%F")
  )
  
} else if (tf == "D1" & !include_today) {
  
  ohlc <- td_price_history(
    symbols = symbol, 
    period_type = "year", 
    period = 1, 
    frequency_type = "daily", 
    frequency = 1
  )
  
} else if (tf == "M5" & include_today) {
  ohlc <- td_price_history(
    symbols = symbol, 
    frequency_type = "minute", 
    frequency = 5, 
    start_date = format(Sys.time() - lubridate::weeks(180), format = "%F %R"), 
    end_date = format(Sys.time(), format = "%F %R")
  )
  
} else if (tf == "M5" & !include_today) {
  ohlc <- td_price_history(
    symbols = symbol, 
    period_type = "day", 
    period = 5, 
    frequency_type = "minute", 
    frequency = 5
  )
  
}

last_observation <- last(ohlc$date_time)

#' Convert each dataframe object to XTS
ohlc <- xts(x = ohlc[, -c(1:2)], order.by = as.POSIXct(ohlc$date_time), tz = "America/New_York")

# * ga - gap analysis  ----
ohlc <- ga(ohlc)

# plot ----
chartSeries(
  x = ohlc,
  type = "candlesticks",
  subset = "last 78",
  name = glue("Gap Analysis ({symbol})"),
  log.scale = FALSE,
  TA = c(
    #' Full gap up continuation
    addPoints(x = which(ohlc$fguc == TRUE) - 1, y = ohlc[which(ohlc$fguc == TRUE)]$high, col = "black", bg = "green", pch = 24, cex = 1.25), 
    #' Full gap up reversal
    addPoints(x = which(ohlc$fgur == TRUE) - 1, y = ohlc[which(ohlc$fgur == TRUE)]$high, col = "black", bg = "red", pch = 24, cex = 1.25), 
    #' Partial gap up continuation
    addPoints(x = which(ohlc$pguc == TRUE) - 1, y = ohlc[which(ohlc$pguc == TRUE)]$high, col = "black", bg = "green", pch = 21, cex = 1.25), 
    #' Partial gap up reversal
    addPoints(x = which(ohlc$pgur == TRUE) - 1, y = ohlc[which(ohlc$pgur == TRUE)]$high, col = "black", bg = "red", pch = 21, cex = 1.25), 
    #' Full gap down continuation
    addPoints(x = which(ohlc$fgdc == TRUE) - 1, y = ohlc[which(ohlc$fgdc == TRUE)]$low, col = "black", bg = "green", pch = 25, cex = 1.25), 
    #' Full gap down reversal
    addPoints(x = which(ohlc$fgdr == TRUE) - 1, y = ohlc[which(ohlc$fgdr == TRUE)]$low, col = "black", bg = "red", pch = 25, cex = 1.25), 
    #' Partial gap down continuation
    addPoints(x = which(ohlc$pgdc == TRUE) - 1, y = ohlc[which(ohlc$pgdc == TRUE)]$low, col = "black", bg = "green", pch = 21, cex = 1.25), 
    #' Partial gap down reversal
    addPoints(x = which(ohlc$pgdr == TRUE) - 1, y = ohlc[which(ohlc$pgdr == TRUE)]$low, col = "black", bg = "red", pch = 21, cex = 1.25)
  ),
  theme = "white",
  up.col = "white",
  dn.col = "black"
)
