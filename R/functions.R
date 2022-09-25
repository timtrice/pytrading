#' @title ga
#' @description Gap Analysis
#' @details See ?points for acceptable params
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

#' @itle tpc
#' @description True price change
tpc <- function(x, atr_n) {

  #' Ensure all column names are lower case. Cause they should be damn it!!!  
  colnames(x) <- stringr::str_to_lower(colnames(x))
  
  x$change <- x$close - lag.xts(x$close)
  
  x$atr <- ATR(x[, c("high", "low", "close")], n = atr_n)
  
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
  
  x$trs <- x$tpc - y$tpc
  
  #' Try to handle missing data
  x.copy <- x
  x$trs <- na.locf(x$trs)
  df <- x.copy[is.na(x$trs) != is.na(x.copy$trs),]
  
  if (nrow(df) > 0) {
    if (!exists("problems")) problems <<- list()
    problems <<- append(problems, list(df), 0)
    warning("Non-leading NA's found. See `problems` dataset for details.")
  }
  
  x$trs_f <- EMA(x$trs, n = trs_fast_n)
  
  x$trs_s <- EMA(x$trs, n = trs_slow_n)

  return (x)
}

#' @title trv
#' @description True Relative Volume
trv <- function(x, y, trv_fast_n, trv_slow_n) {
  
  x$trv <- x$tvc - y$tvc
  
  #' Try to handle missing data  
  x.copy <- x
  x$trv <- na.locf(x$trv)
  l <- x[is.na(x$trv) != is.na(x.copy$trv),]
  
  if (nrow(l) > 0) {
    if (!exists("problems")) problems <- list()
    problems <<- append(problems, list(l), 0)
    warning("Non-leading NA's found. See `problems` dataset for details.")
  }
  
  x$trv_f <- EMA(x$trv, n = trv_fast_n)
  
  x$trv_s <- EMA(x$trv, n = trv_slow_n)
  
  return(x)
  
}

#' @title tvc
#' @description True volume change
tvc <- function(x, vsma_n) {
  
  p <- periodicity(x)
  
  if (p$difftime == 86400) {
    
    #' Dealing with daily data. In this case we simply want to calculate the 
    #' SMA and the volume in relation to.
    
    x$vsma <- SMA(x$volume, n = vsma_n)
    
    x$tvc <- x$volume/x$vsma
    
    return (x)
    
  } else if (p$difftime <= 86400) {
    #' Dealing with intraday data
    #' Assure we are only dealing with real-time data. Even though the request 
    #' should included the needExtendedHours flag set to FALSE I see at least 
    #' one instance where one day had a pre-market value.
    x <- x["T09:30/T16:00"]
    
    s <- split(x, format(index(x), format = "%H:%M"))
    
    a <- purrr::map(
      .x = s, 
      .f = function(x) {
        
        x$vsma <- SMA(x$volume, n = vsma_n)
        
        x$tvc <- x$volume/x$vsma
        
        return (x)
        
      }
      
    )
    
    x <- as.xts(do.call(rbind, a))
    
    return (x)
    
  } else {
    
    stop("Unknown periodicity.")
    
  }
  
}
