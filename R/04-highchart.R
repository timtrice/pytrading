library(dplyr)
library(glue)
library(highcharter)
library(lubridate)
library(reticulate)
library(xts)

source(here::here("./R/functions.R"))

input <- list(
  "symbols" = "SPY", 
  "market" = "SPY", 
  "frequency" = "D1",
  "start_datetime" = Sys.Date() - lubridate::years(1),
  "end_datetime" = Sys.Date(),
  "atr_n" = 10L, 
  "vsma_n" = 10L, 
  "ema_fast_n" = 9L, 
  "ema_slow_n" = 21L,
  "trs_fast_n" = 9L, 
  "trs_slow_n" = 21L,
  "trv_fast_n" = 9L, 
  "trv_slow_n" = 21L
)

create_full_highchart(input)
