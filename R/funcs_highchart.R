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

tt_hc_caption <- function(hc, last_observation) {
  
  # Format a subttitle for all plots showing the date (if weekly or daily) and 
  # time (if intraday) along with the frequency.
  if (!(input$frequency %in% c("W1", "D1"))) {
    caption <- glue(
      "{format(last_observation, format = '%F %T %Z', tz = 'America/New_York')}", 
      " ", 
      "({input$frequency})"
    )
  } else {
    caption <- glue(
      "{format(last_observation, format = '%F')} ({input$frequency})"
    )
  }
  
  hc_caption(hc, text = caption, align = "left")
}

tt_hc_credits <- function(hc) {
  
  hc_credits(
    hc, 
    enabled = TRUE, 
    text = "https://timtrice.substack.com/", 
    href = "https://timtrice.substack.com/"
  )
  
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

tt_hc_subtitle <- function(hc, last_observation) {
  
  # Set parameters for python scripts
  py$input <- r_to_py(input)
  
  # Get instrument details
  source_python(here::here("./py/get_instruments.py"))
  
  # Get instrument description
  description <- instruments$description[instruments$symbol == input$symbols]
  
  exchange <- instruments$exchange[instruments$symbol == input$symbols]
  
  hc_subtitle(hc, text = glue("{description} - {exchange}" ), align = "left")
  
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

tt_hc_title <- function(hc) {
  hc_title(hc, text = input$symbols, align = "left")
}

tt_hc_tooltip <- function(hc) {
  hc_tooltip(hc, valueDecimals = 2)
}