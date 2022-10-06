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
