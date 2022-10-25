##----libraries-----------------------------------------------------------------
library(dplyr)
library(ggplot2)
library(ggrepel)
library(glue)
library(highcharter)
library(reticulate)
library(purrr)
library(shinydashboard)
library(tibble)
library(tidyr)

##----functions-----------------------------------------------------------------
test <- function() {
  print(Sys.time())
}

build_matrix <- function(.data, .col = c("tpc", "tvc")) {
  
  symbols <- .data$symbol
  
  mat <- lapply(.data[[.col]], FUN = function(.x, .y) {.x - .y}, .data[[.col]])
  
  mat <- do.call(rbind.data.frame, mat)
  
  names(mat) <- symbols
  
  mat <- add_column(mat, symbol = symbols)
  
  mat <- 
    pivot_longer(
      mat, 
      cols = -symbol, 
      names_to = "symbol2", 
      values_to = .col
    )
  
  return (mat)
  
}

build_rs_matrix <- function(input) {
  
  watchlist <- get_watchlists(input$watchlist)
  
  symbols <- watchlist$instrument.symbol
  
  instruments <- get_instruments(symbols)
  
  ohlc <- get_ohlc(symbols)
  
  # Get last row of each symbol
  last_row <- 
    ohlc %>% 
    group_by(symbol) %>% 
    slice_tail(n = 1L)
  
  df_tpc <- build_matrix(last_row, "tpc")
  
  last_observation <- max(ohlc$datetime)
  
  # Format a subttitle for all plots showing the date (if weekly or daily) and 
  # time (if intraday) along with the frequency.
  if (!(input$frequency %in% c("W1", "D1"))) {
    subtitle <- glue(
      "{format(last_observation, format = '%F %T %Z', tz = 'America/New_York')}", 
      " ", 
      "({input$frequency})"
    )
  } else {
    subtitle <- glue(
      "{format(last_observation, format = '%F')} ({input$frequency})"
    )
  }
  
  ##----trs-matrix----------------------------------------------------------------
  trs_matrix <- 
    df_tpc %>% 
    ggplot(aes(x = symbol, y = symbol2, fill = tpc)) + 
    geom_tile() + 
    geom_text(aes(label = round(tpc, digits = 2))) + 
    scale_fill_gradientn(
      colors = c("darkred", "white", "darkgreen"), 
      values = c(0, 0.5, 1)
    ) + 
    labs(
      title = glue("Relative Strength - {input$watchlist}"), 
      subtitle = subtitle,
      caption = "@timtrice",
      x = "", 
      y = ""
    ) + 
    theme_bw() + 
    theme(
      axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), 
      legend.position = "none"
    )
  
  return(trs_matrix)
  
}

build_rv_matrix <- function(input) {
  
  watchlist <- get_watchlists(input$watchlist)
  
  symbols <- watchlist$instrument.symbol
  
  instruments <- get_instruments(symbols)
  
  ohlc <- get_ohlc(symbols)
  
  # Get last row of each symbol
  last_row <- 
    ohlc %>% 
    group_by(symbol) %>% 
    slice_tail(n = 1L)
  
  df_tvc <- build_matrix(last_row, "tvc")
  
  last_observation <- max(ohlc$datetime)
  
  # Format a subttitle for all plots showing the date (if weekly or daily) and 
  # time (if intraday) along with the frequency.
  if (!(input$frequency %in% c("W1", "D1"))) {
    subtitle <- glue(
      "{format(last_observation, format = '%F %T %Z', tz = 'America/New_York')}", 
      " ", 
      "({input$frequency})"
    )
  } else {
    subtitle <- glue(
      "{format(last_observation, format = '%F')} ({input$frequency})"
    )
  }
  
  ##----trs-matrix----------------------------------------------------------------
  trv_matrix <- 
    df_tvc %>% 
    ggplot(aes(x = symbol, y = symbol2, fill = tvc)) + 
    geom_tile() + 
    geom_text(aes(label = round(tvc, digits = 2))) + 
    scale_fill_gradientn(
      colors = c("darkred", "white", "darkgreen"), 
      values = c(0, 0.5, 1)
    ) + 
    labs(
      title = glue("Relative Volume - {input$watchlist}"), 
      subtitle = subtitle,
      caption = "@timtrice",
      x = "", 
      y = ""
    ) + 
    theme_bw() + 
    theme(
      axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), 
      legend.position = "none"
    )
  
  return(trv_matrix)
  
}

get_instruments <- function(symbols) {
  
  py$args <- r_to_py(list("symbols" = symbols))
  
  source_python(here::here("./py/get_instruments.py"))
  
  return(instruments)
  
}

get_ohlc <- function(symbols,
                     market = "SPY",
                     start_datetime = "1970-01-01",
                     end_datetime = Sys.Date(),
                     frequency = "D1",
                     atr_n = 10L,
                     vsma_n = 10L,
                     ema_fast_n = 9L,
                     ema_slow_n = 21L,
                     trs_fast_n = 9L,
                     trs_slow_n = 21L,
                     trv_fast_n = 9L,
                     trv_slow_n = 21L) {
  
  args <- list(
    symbols = symbols,
    market = market,
    start_datetime = start_datetime,
    end_datetime = end_datetime,
    frequency = frequency,
    atr_n = atr_n,
    vsma_n = vsma_n,
    ema_fast_n = ema_fast_n,
    ema_slow_n = ema_slow_n,
    trs_fast_n = trs_fast_n,
    trs_slow_n = trs_slow_n,
    trv_fast_n = trv_fast_n,
    trv_slow_n = trv_slow_n
  )
  
  py$args <- r_to_py(args)
  
  source_python(here::here("./py/get_ohlc.py"))
  
  return(ohlc)
  
}

get_watchlists <- function(watchlist) {
  
  # Load all watchlists
  source_python(here::here("./py/get_watchlists.py"))
  
  watchlists <- filter(watchlists, watchlists$name == watchlist)
  
  return(watchlists)
  
}
