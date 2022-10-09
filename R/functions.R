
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

#' @title get_price_history
get_price_history <- function(
    symbol, frequency, atr_n = 10, vsma_n = 10L, client
  ) {
  
  if (frequency == "W1") {
    r <- client$get_price_history_every_week(symbol, need_extended_hours_data = FALSE)
  } else if (frequency == "D1") {
    r <- client$get_price_history_every_day(symbol, need_extended_hours_data = FALSE)
  } else if (frequency == "M30") {
    r <- client$get_price_history_every_thirty_minutes(symbol, need_extended_hours_data = FALSE)
  } else if (frequency == "M15") {
    r <- client$get_price_history_every_fifteen_minutes(symbol, need_extended_hours_data = FALSE)
  } else if (frequency == "M10") {
    r <- client$get_price_history_every_ten_minutes(symbol, need_extended_hours_data = FALSE)
  } else if (frequency == "M5") {
    r <- client$get_price_history_every_five_minutes(symbol, need_extended_hours_data = FALSE)
  } else if (frequency == "M1") {
    r <- client$get_price_history_every_minute(symbol, need_extended_hours_data = FALSE)
  }
  
  if (r$status_code != 200)
    stop(r$reason_phrase, call. = FALSE)
  
  # Extract content
  content <- parse_json(r$content)
  
  r <- r$aclose()
  
  df <- tibble(symbol = content$symbol, ohlc = content$candles)
  
  df <- unnest_wider(df, ohlc)
  
  # Convert `datetime` from milliseconds to date/time value using UTC tz.
  df$datetime <- as.POSIXct(
    x = df$datetime/1000, 
    tz = "America/New_York", 
    origin = "1970-01-01"
  )

  # Convert to xts
  df <- xts(
    x = select(df, -c("datetime", "symbol")), 
    order.by = df$datetime, 
    tz = "America/New_York"
  )
  
  ##----technicals--------------------------------------------------------------
  
  # Calculate price change for the day.
  df$pc <- df$close - df$open
  
  atr <- ATR(HLC(df), n = atr_n)
  
  # Have to rename the cols in `atr` in order to avoid issues with other 
  # functions that like retards use pattern matching to find names as opposed 
  # to just actually using the fucking name. So many functions such as H() or 
  # L() may return these cols instead of high or low - you know, like they're 
  # supposed to???????????
  colnames(atr)[grep("trueHigh", colnames(atr))] <- "th"

  colnames(atr)[grep("trueLow", colnames(atr))] <- "tl"
  
  df <- merge.xts(df, atr)
  
  df$tpc <- df$pc/df$atr
  
  # Volume
  # When calculating true volume, a standard SMA is applied to volume for
  # weekly and daily bars. However, when applied to intraday data, a SMA is
  # applied only to the same time period over the last `n` days. So, if we have
  # a 5-minute dataset, then the volume for each period is calculated seperately
  # from other periods over the last `n` days. For example, the 9:30 bar may
  # have a value of 1,000,000. But if we calculate the average of 9:30 bars over
  # the last 20 days we may find the average is 1,500,000. So a value of
  # 1,000,000 is actually 66% lower than "average" for that 9:30 bar. The
  # advantage this offers is that we can see true relative volume and if a
  # particular bar is actually exhibiting higher than normal volume or is just
  # higher than the last `n` bars but lower for that specific time frame.
  
  if (frequency %in% c("W1", "D1")) {

    # # Dealing with daily or weekly data we simply apply a vsma to the last
    # # `n` bars.
    df$vsma <- SMA(Vo(df), n = vsma_n)
    
    df$tvc <- Vo(df)/df$vsma

  } else {

    # Create a list split on `datetime`
    s <- split(df, format(index(df), format = "%H:%M"))

    a <- map(
      .x = s, 
      .f = function(x) {
        x$vsma <- SMA(Vo(x), n = vsma_n)
        
        x$tvc <- Vo(x)/x$vsma
        
        return(x)
        
      }
    )
    
    df <- as.xts(do.call(rbind, a))

  }
  
  return(df)
  
}

#' @title intraday_breaks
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
