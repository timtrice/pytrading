source(here::here("./R/funcs_highchart.R"))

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

#' @title compare_symbols
#' @description compare symbols either via `tpc`
symbols_tpc <- function(ohlc) {
  
  # Get last row of each dataset to obtain `tpc` values
  last_tpc <-
    ohlc %>% 
    group_by(symbol) %>% 
    slice_tail(n = 1L) %>% 
    select(symbol, tpc) %>% 
    ungroup()
  
  # Filter on top 10 and bottom 10 symbols if list is large enough
  if (nrow(last_tpc) > 20) 
    last_tpc <- rbind(
      slice_max(last_tpc, order_by = tpc, n = 10L), 
      slice_min(last_tpc, order_by = tpc, n = 10L)
    )
  
  ##----total-relative-strength-------------------------------------------------
  # Calculate `tpc` of each symbol against each other
  df_trs <- lapply(last_tpc$tpc, FUN = function(.x, .y) {.x - .y}, last_tpc$tpc)
  
  # Bind results into dataframe
  df_trs <- do.call(rbind.data.frame, df_trs)
  
  # Rename
  names(df_trs) <- last_tpc$symbol
  
  # Add `symbol` to new dataframe
  df_trs <- mutate(df_trs, symbol = last_tpc$symbol)
  
  # Pivot longer for plotting
  df_trs <- pivot_longer(
    df_trs, 
    cols = -symbol, 
    names_to = "symbol2", 
    values_to = "trs"
  )
  
  return (df_trs)

}

#' @title compare_symbols
#' @description compare symbols either via `tvc`
symbols_tvc <- function(ohlc) {

  ##----last-tvc----------------------------------------------------------------
  # Get last row of each dataset to obtain `tvc` values
  last_tvc <-
    ohlc %>% 
    group_by(symbol) %>% 
    slice_tail(n = 1L) %>% 
    select(symbol, tvc) %>% 
    ungroup()
  
  # Filter on top 10 and bottom 10 symbols if list is large enough
  if (nrow(last_tvc) > 20) 
    last_tvc <- rbind(
      slice_max(last_tvc, order_by = tvc, n = 10L), 
      slice_min(last_tvc, order_by = tvc, n = 10L)
    )
  
  ##----total-relative-volume---------------------------------------------------
  # Calculate `tvc` of each symbol against each other
  df_trv <- lapply(last_tvc$tvc, FUN = function(.x, .y) {.x - .y}, last_tvc$tvc)
  
  # Bind results into dataframe
  df_trv <- do.call(rbind.data.frame, df_trv)
  
  # Rename
  names(df_trv) <- last_tvc$symbol
  
  # Add `symbol` to new dataframe
  df_trv <- mutate(df_trv, symbol = last_tvc$symbol)
  
  # Pivot longer for plotting
  df_trv <- pivot_longer(
    df_trv, 
    cols = -symbol, 
    names_to = "symbol2", 
    values_to = "trv"
  )
  
  return(df_trv)

}

#' @title ga
#' @description Gap Analysis
ga <- function(x) {
  
  #' Full gap up continuation
  x$fguc <- x$open > lag.xts(x$high, n = 1L) & x$close > x$open
  
  #' Full gap up reversal
  x$fgur <- x$open > lag.xts(x$high, n = 1L) & x$close < x$open
  
  #' Full gap down continuation
  x$fgdc <- x$open < lag.xts(x$low, n = 1L) & x$close < x$open
  
  #' Full gap down reversal
  x$fgdr <- x$open < lag.xts(x$low, n = 1L) & x$close > x$open
  
  #' Partial gap up continuation
  x$pguc <- x$open > lag.xts(x$close, n = 1L) & x$open < lag.xts(x$high, n = 1L) & x$close > x$open
  
  #' Partial gap up reversal
  x$pgur <- x$open > lag.xts(x$close, n = 1L) & x$open < lag.xts(x$high, n = 1L) & x$close < x$open
  
  #' Partial gap down continuation
  x$pgdc <- x$open < lag.xts(x$close, n = 1L) & x$open > lag.xts(x$low, n = 1L) & x$close < x$open
  
  #' Partial gap down reversal
  x$pgdr <- x$open < lag.xts(x$close, n = 1L) & x$open > lag.xts(x$low, n = 1L) & x$close > x$open
  
  return(x)
}

#' @title intrada_breaks
#' @description Helper function to make line charts for itnraday data. 
#' @source /url{https://stackoverflow.com/questions/61331557/how-to-remove-gaps-on-a-date-axis-in-ggplot2}
intraday_breaks <- function(x) {
  x[seq_along(x) %% 10 == 1]  
}

#' @itle tpc
#' @description True price change
tpc <- function(x, atr_n) {

  x$change <- Cl(x) - Op(x)
  
  x$atr <- ATR(HLC(x), n = atr_n)
  
  x$tpc <- x$change/x$atr
  
  x$change <- NULL
  
  x$tr <- NULL
  
  x$atr <- NULL
  
  x$trueHigh <- NULL
  
  x$atr.1 <- NULL
  
  return(x)
  
}

#' @title trs
#' @description True Relative Strength
#' @param l 
#' @param x xts object in OHLCV format
#' @param y xts object in OHLCV format.
#' @details Given `x`, any symbol (ideally a stock but could be an ETF) and 
#'   `y` (ideally a market symbol, e.g., "SPY"), calculates the true 
#'   performance of `x` to `y`.
trs <- function(x, y, trs_fast_n, trs_slow_n) {
  
  z <- left_join(
    select(x, datetime, tpc), 
    select(y, datetime, tpc), 
    by = "datetime"
  )
  
  z$trs <- z$tpc.x - z$tpc.y
  
  x <- left_join(x, select(z, datetime, trs), by = "datetime")
  
  # Drop NA's.
  x <- x[complete.cases(x),]
  
  x <- tq_mutate(
    x, 
    select = trs, 
    mutate_fun = EMA, 
    n = trs_fast_n, 
    col_rename = "trs_f"
  )
  
  x <- tq_mutate(
    x, 
    select = trs, 
    mutate_fun = EMA, 
    n = trs_slow_n, 
    col_rename = "trs_s"
  )
  
  return (x)
  
}

#' @title trv
#' @description True Relative Volume
trv <- function(x, y, trv_fast_n, trv_slow_n) {
  
  z <- left_join(
    select(x, datetime, tvc), 
    select(y, datetime, tvc), 
    by = "datetime"
  )
  
  z$trv <- z$tvc.x - z$tvc.y
  
  x <- left_join(x, select(z, datetime, trv), by = "datetime")
  
  # Drop NA's.
  x <- x[complete.cases(x),]
  
  x <- tq_mutate(
    x, 
    select = trv, 
    mutate_fun = EMA, 
    n = trv_fast_n, 
    col_rename = "trv_f"
  )
  
  x <- tq_mutate(
    x, 
    select = trv, 
    mutate_fun = EMA, 
    n = trv_slow_n, 
    col_rename = "trv_s"
  )
  
  return (x)
  
}

#' @title tvc
#' @description True volume change
tvc <- function(x, vsma_n) {
  
  p <- periodicity(x)
  
  if (p$difftime < 86400) {
    #' Dealing with intraday data
    #' Assure we are only dealing with real-time data. Even though the request 
    #' should included the needExtendedHours flag set to FALSE I see at least 
    #' one instance where one day had a pre-market value.
    x <- x["T09:30/T16:00"]
    
    s <- split(x, format(index(x), format = "%H:%M"))
    
    a <- purrr::map(
      .x = s, 
      .f = function(x) {
        
        x$vsma <- SMA(Vo(x), n = vsma_n)
        
        x$tvc <- Vo(x)/x$vsma
        
        return (x)
        
      }
      
    )
    
    x <- as.xts(do.call(rbind, a))
    
    return (x)
    
  }  else {
    
    # Dealing with daily data. In this case we simply want to calculate the 
    # SMA and the volume in relation to.
    
    x$vsma <- SMA(Vo(x), n = vsma_n)
    
    x$tvc <- Vo(x)/x$vsma
    
    return (x)
    
  }
  
}
