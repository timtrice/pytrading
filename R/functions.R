build_hc_infinityLine <- function(x) {
  list(
    type = x$type, 
    # controlPointOptions = NA,
    labelOptions = list(
      accessibility = list(
        description = x$labelOptions.accessibility.description
      ),
      align = x$labelOptions.align,
      allowOverlap = x$labelOptions.allowOverlap,
      backgroundColor = x$labelOptions.backgroundColor,
      borderColor = x$labelOptions.borderColor,
      borderRadius = x$labelOptions.borderRadius,
      borderWidth = x$labelOptions.borderWidth,
      className = x$labelOptions.className, 
      crop = x$labelOptions.crop,
      distance = x$labelOptions.distance,
      format = x$labelOptions.format,
      formatter = x$labelOptions.format,
      includeInDataExport = x$labelOptions.includeInDataExport,
      overflow = x$labelOptions.overflow,
      padding = x$labelOptions.padding,
      shadow = x$labelOptions.shadow,
      shape = x$labelOptions.shape,
      style = x$labelOptions.style,
      text = x$labelOptions.text,
      useHTML = x$labelOptions.useHTML,
      verticalAlign = x$labelOptions.verticalAlign,
      x = x$labelOptions.x,
      y = x$labelOptions.y
    ),
    shapeOptions = list(
      dashStyle = x$shapeOptions.dashStyle, 
      fill = x$shapeOptions.fill, 
      height = x$shapeOptions.height, 
      r = x$shapeOptions.r, 
      ry = x$shapeOptions.ry, 
      snap = x$shapeOptions.snap, 
      src = x$shapeOptions.src, 
      stroke = x$shapeOptions.stroke, 
      strokeWidth = x$shapeOptions.strokeWidth, 
      type = x$shapeOptions.type, 
      width = x$shapeOptions.width, 
      xAxis = x$shapeOptions.xAxis, 
      yAxis = x$shapeOptions.ry
    ), 
    typeOptions = list(
      type = "ray", # Though undocumented this is required!!!!!!!
      line = list(
        fill = x$typeOptions.line.fill
      ), 
      points = list(
        list(
          controlPoint = x$typeOptions.points.1.controlPoint, 
          x = as.numeric(x$typeOptions.points.1.x) * 1000, 
          y = x$typeOptions.points.1.y
        ),
        list(
          controlPoint = x$typeOptions.points.2.controlPoint, 
          x = as.numeric(x$typeOptions.points.2.x) * 1000, 
          y = x$typeOptions.points.2.y
        )
      ),
      xAxis = x$typeOptions.xAxis,
      yAxis = x$typeOptions.yAxis
    )
  )
}

build_hc_label_options <- function() {
  list(
    accessibility = list(
      description = NA
    ),
    align = "center",
    allowOverlap = FALSE,
    backgroundColor = "rgba(0, 0, 0, 1)",
    borderColor = "#000000",
    borderRadius = 3,
    borderWidth = 1,
    className = "highcharts-no-tooltip",
    crop = FALSE,
    distance = NA,
    format = NA,
    formatter = NA,
    includeInDataExport = FALSE,
    overflow = "justify",
    padding = 5,
    shadow = FALSE,
    shape = "callout",
    # style = NA, # Do not uncomment this. Though this is a valid option it breaks even JS HC.
    text = NA,
    useHTML = FALSE,
    verticalAlign = "middle",
    x = 0,
    y = 0
  )
}

build_hc_labels <- function(x) {
  list(
    accessibility = list(
      description = x$accessibility.description
    ), 
    align = x$align, 
    allowOverlap = x$allowOverlap, 
    backgroundColor = x$backgroundColor,
    borderColor = x$borderColor,
    borderRadius = x$borderRadius, 
    borderWidth = x$borderWidth, 
    className = x$className, 
    crop = x$crop, 
    distance = x$distance, 
    format = x$format, 
    formatter = x$formatter, 
    includeInDataExport = x$includeInDataExport, 
    overflow = x$overflow, 
    padding = x$padding, 
    point = list(
      x = as.numeric(x$point.x) * 1000,
      xAxis = x$point.xAxis, 
      y = x$point.y, 
      yAxis = x$point.yAxis
    ), 
    shadow = x$shadow, 
    shape = x$shape,
    # style = x$style,
    text = x$text, 
    useHTML = x$useHTML, 
    verticalAlign = x$verticalAlign, 
    x = x$x, 
    y = x$y
  )
  
}

create_full_highchart <- function(input) {
  
  theme <- hc_theme_elementary()
  
  # Set parameters for python scripts
  py$input <- r_to_py(input)
  
  # Get OHLC + calcs
  source_python(here::here("./py/get_ohlc.py"))
  
  # Fitler out symbol
  ohlc_symbol <- ohlc[ohlc$symbol == input$symbols,]
  
  ohlc_market <- ohlc[ohlc$symbol == input$market,]
  
  # Convert to xts for plotting
  ohlc_symbol <- xts(
    x = ohlc_symbol[,-c(6:7)], 
    order.by = ohlc_symbol$datetime, 
    tz = "America/New_York"
  )
  
  ohlc_market <- xts(
    x = ohlc_market[,-c(6:7)], 
    order.by = ohlc_market$datetime, 
    tz = "America/New_York"
  )
  
  last_observation <- tt_hc_last_observation(ohlc_symbol)
  
  # Make sure data returned is within normal market hours.
  ohlc_symbol <- ohlc_symbol["T09:30/T16:00"]
  
  ohlc_market <- ohlc_market["T09:30/T16:00"]
  
  # Trim off the last bit of data
  ohlc_symbol <- tail(ohlc_symbol, n = 78 * 20)
  
  ohlc_market <- tail(ohlc_market, n = 78 * 20)
  
  hc <- highchart(type = "stock", theme = theme) %>% 
    tt_hc_add_market(ohlc_market, y_axis = 0) %>% 
    # tt_hc_add_spacer() %>% 
    tt_hc_add_symbol(ohlc_symbol, y_axis = 1) %>% 
    tt_hc_add_volume(ohlc_symbol, y_axis = 2) %>% 
    tt_hc_add_trv(ohlc_symbol, y_axis = 3) %>% 
    tt_hc_add_trs(ohlc_symbol, y_axis = 4) %>% 
    tt_hc_legend() %>%
    tt_hc_rangeSelector() %>% 
    tt_hc_navigator() %>% 
    tt_hc_title() %>%
    tt_hc_subtitle(last_observation)  %>%
    tt_hc_caption(last_observation) %>% 
    tt_hc_credits() %>%
    tt_hc_tooltip %>%
    tt_hc_size()  %>% 
    tt_hc_exporting(last_observation)
  
  return(hc)
  
}

tt_hc_add_spacer <- function(hc) {
  hc <- hc_add_yAxis(hc, nid = 10L, relative = 0.5)
}

tt_hc_add_market <- function(hc, ohlc_market, y_axis) {
  hc <- 
    hc %>% 
    hc_add_yAxis(
      nid = 1L, 
      title = list(text = input$market), 
      relative = 4, 
      minPadding = 0.01, 
      maxPadding = 0.01, 
      labels = list(align = "left")) %>% 
    hc_add_series(
      ohlc_market, 
      yAxis = y_axis, 
      upColor = "white", 
      color = "black", 
      dataGrouping = list(enabled = FALSE))  %>%
    hc_add_series(
      ohlc_market$ema_f, 
      name = "Fast EMA", 
      yAxis = y_axis, 
      color = "blue", 
      lineWidth = 1, 
      clip = FALSE, 
      dataGrouping = list(enabled = FALSE)) %>%
    hc_add_series(
      ohlc_market$ema_s, 
      name = "Slow EMA", 
      yAxis = y_axis, 
      color = "red", 
      lineWidth = 1, 
      clip = FALSE, 
      dataGrouping = list(enabled = FALSE))
  
}

tt_hc_add_symbol <- function(hc, ohlc_symbol, y_axis) {
  
  hc <- 
    hc %>% 
    hc_add_yAxis(
      nid = 2L, 
      title = list(text = input$symbols), 
      relative = 4, 
      minPadding = 0.01, 
      maxPadding = 0.01, 
      labels = list(align = "left")) %>%
    hc_add_series(
      ohlc_symbol, 
      yAxis = y_axis, 
      upColor = "white", 
      color = "black", 
      dataGrouping = list(enabled = FALSE))  %>%
    hc_add_series(
      ohlc_symbol$ema_f, 
      name = "Fast EMA", 
      yAxis = y_axis, 
      color = "blue", 
      lineWidth = 1, 
      dataGrouping = list(enabled = FALSE)) %>%
    hc_add_series(
      ohlc_symbol$ema_s, 
      name = "Slow EMA", 
      yAxis = y_axis, 
      color = "red", 
      lineWidth = 1, 
      dataGrouping = list(enabled = FALSE))
}

tt_hc_add_trs <- function(hc, ohlc_symbol, y_axis) {
  hc <- 
    hc %>% 
    hc_add_yAxis(
      nid = 5L, 
      title = list(text = "TRS"), 
      relative = 1, 
      labels = list(align = "left"), 
      startOnTick = TRUE, 
      minPadding = 0.01, 
      maxPadding = 0.01, 
      plotLines = list(list(color = "#000000", value = 0, width = 1))) %>% 
    hc_add_series(
      ohlc_symbol$trs_f, 
      name = "Fast TRS", 
      yAxis = y_axis, 
      color = "blue", 
      lineWidth = 1, 
      dataGrouping = list(enabled = FALSE)) %>%
    hc_add_series(
      ohlc_symbol$trs_s, 
      name = "Slow TRS", 
      yAxis = y_axis, 
      color = "red", 
      lineWidth = 1, 
      dataGrouping = list(enabled = FALSE))
  
}

tt_hc_add_trv <- function(hc, ohlc_symbol, y_axis) {
  hc <- 
    hc %>% 
    hc_add_yAxis(
      nid = 4L, 
      title = list(text = "TRV"), 
      relative = 1, 
      minPadding = 0.01, 
      maxPadding = 0.01, 
      labels = list(align = "left"), 
      startOnTick = TRUE, 
      plotLines = list(list(color = "#000000", value = 0, width = 1))) %>% 
    hc_add_series(
      ohlc_symbol$trv_f, 
      name = "Fast TRV", 
      yAxis = y_axis, 
      color = "blue", 
      lineWidth = 1, 
      dataGrouping = list(enabled = FALSE)) %>%
    hc_add_series(
      ohlc_symbol$trv_s, 
      name = "Slow TRV", 
      yAxis = y_axis, 
      color = "red", 
      lineWidth = 1, 
      dataGrouping = list(enabled = FALSE))
}

tt_hc_add_volume <- function(hc, ohlc_symbol, y_axis) {
  hc <-
    hc %>% 
    hc_add_yAxis(
      nid = 3L, 
      title = list(text = "Volume"), 
      relative = 1, 
      minPadding = 0.01, 
      maxPadding = 0.01, 
      labels = list(align = "left")) %>% 
    hc_add_series(
      ohlc_symbol$volume, 
      yAxis = y_axis, 
      type = "column", 
      dataGrouping = list(enabled = FALSE))  %>%
    hc_add_series(
      ohlc_symbol$vsma, 
      yAxis = y_axis, 
      type = "line", 
      color = "red", 
      lineWidth = 1L, 
      dataGrouping = 
        list(enabled = FALSE))
  
}

build_hc_caption <- function(hc, text = "Caption", align = "left") {
  hc_caption(hc, text = text, align = align)
}

build_hc_credits <- function(hc, 
                             text = "Credits", 
                             style = list(
                               color = "#000000",
                               fontSize = 10
                             ), 
                             href = NA) {
  
  hc_credits(
    hc, 
    enabled = TRUE, 
    href = href, 
    style = style, 
    text = text
  )
  
}

build_hc_exporting <- function(hc) {
  hc_exporting(hc, enabled = TRUE)
}

tt_hc_exporting <- function(hc, last_observation) {
  
  hc_exporting(
    hc, 
    enabled = TRUE,
    scale = 1, 
    filename = glue(
      "{format(last_observation, format = '%F-%H%M')}", 
      " - ", 
      "{input$symbols}", 
      " - ", 
      "{input$frequency}"
    )
  )
}

tt_hc_last_observation <- function(ohlc_symbol) {
  
  # Get date/time of last observation
  last_observation <- last(index(ohlc_symbol))
  
  if (input$frequency == "M30") {
    last_observation <- ceiling_date(last_observation + seconds(1), "30 mins")
  } else if (input$frequency == "M15") {
    last_observation <- ceiling_date(last_observation + seconds(1), "15 mins")
  } else if (input$frequency == "M10") {
    last_observation <- ceiling_date(last_observation + seconds(1), "10 mins")
  } else if (input$frequency == "M5") {
    last_observation <- ceiling_date(last_observation + seconds(1), "5 mins")
  } else if (input$frequency == "M1") {
    last_observation <- ceiling_date(last_observation + seconds(1), "minute")
  }
  
}

tt_hc_legend <- function(hc) {
  hc_legend(hc, enabled = FALSE)
}

tt_hc_navigator <- function(hc) {
  hc_navigator(hc, enabled = TRUE)
}

build_hc_rangeSelector <- function(hc, verticalAlign = "bottom") {
  hc_rangeSelector(hc, verticalAlign = "bottom")
}

tt_hc_rangeSelector <- function(hc) {
  
  ranges <- list(
    "M1" = list(
      list(type = "day", count = 1, text = "1D"), 
      list(type = "day", count = 7, text = "5D"), 
      list(type = "day", count = 14, text = "10D"), 
      list(type = "day", text = "All")
    ), 
    "M5" = list(
      list(type = "day", count = 1, text = "1D"), 
      list(type = "day", count = 7, text = "5D"), 
      list(type = "day", count = 14, text = "10D"), 
      list(type = "day", text = "All")
    ), 
    "M10" = list(
      list(type = "day", count = 1, text = "1D"), 
      list(type = "day", count = 7, text = "5D"), 
      list(type = "day", count = 14, text = "10D"), 
      list(type = "day", text = "All")
    ), 
    "M15" = list(
      list(type = "day", count = 1, text = "1D"), 
      list(type = "day", count = 7, text = "5D"), 
      list(type = "day", count = 14, text = "10D"), 
      list(type = "day", text = "All")
    ), 
    "M30" = list(
      list(type = "day", count = 1, text = "1D"), 
      list(type = "day", count = 7, text = "5D"), 
      list(type = "day", count = 14, text = "10D"), 
      list(type = "day", text = "All")
    ), 
    "D1" = list(
      list(type = "week", count = 11, text = "1D"), 
      list(type = "week", count = 55, text = "5D"), 
      list(type = "week", count = 110, text = "10D"), 
      list(type = "week", text = "All")
    ), 
    "W1" = list(
      list(type = "month", count = 1, text = "1D"), 
      list(type = "month", count = 7, text = "5D"), 
      list(type = "month", count = 14, text = "10D"), 
      list(type = "month", text = "All")
    )
  )
  
  hc_rangeSelector(
    hc, 
    verticalAlign = "bottom", 
    selected = 0, 
    buttons = ranges[[input$frequency]]
  )
}

tt_hc_size <- function(hc) {
  hc_size(hc, height = 1000)
}

build_hc_subtitle <- function(hc, text = "Subtitle", align = "left") {
  hc_subtitle(hc, text = text, align = "left")
}

tt_hc_timescale <- function(hc) {
  
  # Customize time frame that shows at bottom of the chart. Additionally, round 
  # `last_observation` up to nearest time frame to reflect ending period better.
  if (input$frequency == "D1") {
    time_scale <- list(week = "%b %e")
  } else if (input$frequency == "M30") {
    time_scale <- list(day = "%b %e")
  } else if (input$frequency == "M15") {
    time_scale <- list(day = "%b %e")
  } else if (input$frequency == "M10") {
    time_scale <- list(day = "%b %e")
  } else if (input$frequency == "M5") {
    time_scale <- list(day = "%b %e\n%H:%M")
  } else if (input$frequency == "M1") {
    time_scale <- list(hour = "%b %e\n%H:%M")
  }
  
}

build_hc_title <- function(hc, text = "Title", align = "left") {
  hc_title(hc, text = text, align = align)
}

build_hc_tooltip <- function(hc) {
  hc_tooltip(
    hc, 
    borderWidth = 0, 
    headerShape = "rect", 
    positioner = JS(
      "function(width, height, point) {
        var chart = this.chart,
          position;

        if (point.isHeader) {
          position = {
            x: Math.max(
              // Left side limit
              chart.plotLeft,
              Math.min(
              point.plotX + chart.plotLeft - width / 2,
              // Right side limit
              chart.chartWidth - width - chart.marginRight
              )
            ),
            y: point.plotY
          };
        } else {
          position = {
            x: point.series.chart.plotLeft,
            y: point.series.yAxis.top - chart.plotTop
            };
        }

        return position;
      }"
    ), 
    shadow = FALSE, 
    shape = "square" 
  )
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
