# settings ----
watchlist_name <- "4000 - Sector ETFs"
freq <- "daily"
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

#' Get watchlists
watchlists <-td_get_watchlists(Sys.getenv("tda_real_account_number"))

#' Filter on specified watchlist
watchlist <- 
  watchlists %>% 
  filter(name == watchlist_name) %>% 
  unnest(cols = "instrument")

ohlc <- td_priceHistory(
  tickers = c("SPY", watchlist$symbol), 
  freq = freq
)

ohlc <- split(ohlc, ohlc$symbol)

#' Convert datasets to xts
ohlc <- map(ohlc, ~ xts(.x[, -c(1:3)], order.by = as.POSIXct(.x$date_time), tz = "America/New_York"))

ohlc <- map(.x = ohlc, .f = tpc, atr_n = atr_n)

ohlc <- map(.x = ohlc, .f = tvc, vsma_n = vsma_n)

last_tpc <- map_df(.x = ohlc, .f = ~last(.x)$tpc[[1]])

last_tpc <- pivot_longer(last_tpc, cols = everything(), names_to = "symbol", values_to = "tpc")

df_trs <- lapply(last_tpc$tpc, FUN = function(.x, .y) {.x - .y}, last_tpc$tpc)

df_trs <- do.call(rbind.data.frame, df_trs)

names(df_trs) <- last_tpc$symbol

df_trs <- mutate(df_trs, symbol = last_tpc$symbol)

df_trs <- pivot_longer(df_trs, cols = -symbol, names_to = "symbol2", values_to = "trs")

last_tvc <- map_df(.x = ohlc, .f = ~last(.x)$tvc[[1]])

last_tvc <- pivot_longer(last_tvc, cols = everything(), names_to = "symbol", values_to = "tvc")

df_trv <- lapply(last_tvc$tvc, FUN = function(.x, .y) {.x - .y}, last_tvc$tvc)

df_trv <- do.call(rbind.data.frame, df_trv)

names(df_trv) <- last_tvc$symbol

df_trv <- mutate(df_trv, symbol = last_tvc$symbol)

df_trv <- pivot_longer(df_trv, cols = -symbol, names_to = "symbol2", values_to = "trv")

# plots ----

df_trs %>% 
  ggplot(aes(x = symbol, y = symbol2, fill = trs)) + 
  geom_tile() + 
  scale_fill_gradientn(colors = c("darkred", "white", "darkgreen"), values = c(0, 0.5, 1)) + 
  labs(
    title = "True Relative Strength", 
    subtitle = "TRS of x versus y", 
    caption = glue("{format(Sys.Date(), format = '%F')} ({freq})"), 
    x = "", 
    y = ""
  ) + 
  theme_bw() + 
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), 
    legend.position = "none"
  )

df_trv %>% 
  ggplot(aes(x = symbol, y = symbol2, fill = trv)) + 
  geom_tile() + 
  scale_fill_gradientn(colors = c("darkred", "white", "darkgreen"), values = c(0, 0.5, 1)) + 
  labs(
    title = "True Relative Volume", 
    subtitle = "TRV of x versus y", 
    caption = glue("{format(Sys.Date(), format = '%F')} ({freq})"), 
    x = "", 
    y = ""
  ) + 
  theme_bw() + 
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), 
    legend.position = "none"
  )
