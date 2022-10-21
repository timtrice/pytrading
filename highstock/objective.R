library(glue)
library(highcharter)
library(quantmod)
library(reticulate)

input <- list(
  "symbols" = "AAPL", 
  "market" = "SPY", 
  "frequency" = "D1",
  "start_datetime" = "1970-01-01",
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

# Extend chart to right by how much?
expand_right <- 20L

# Set parameters for python scripts
py$params <- r_to_py(input)

# Get instrument details
source_python(here::here("./py/get_instruments.py"))

# Get instrument description
description <- instruments$description[instruments$symbol == input$symbols]

exchange <- instruments$exchange[instruments$symbol == input$symbols]

# Get OHLC + calcs
source_python(here::here("./py/get_ohlc.py"))

ohlc <- xts::xts(
  x = ohlc[,-1],
  order.by = ohlc$datetime,
  tz = "America/New_York"
)

ohlc <- ohlc["2017-10-20/"]

# Create null series to pad right side of chart
null_series <- xts(x = 1:expand_right, order.by = Sys.Date() + 1:expand_right)
null_series[,1] <- NA_integer_

options(highcharter.lang = list(thousandsSep = ","))

highchart(type = "stock") %>% 
  hc_title(text = instruments$symbol, align = "left") %>% 
  hc_subtitle(
    text = glue("{instruments$description} - {instruments$exchange} ({input$frequency})"), 
    align = "left"
  ) %>% 
  hc_caption(
    text = glue("Last Update: {format(last(index(ohlc)), format = '%F %T %Z')}"), 
    align = "left"
  ) %>% 
  hc_credits(
    enabled = TRUE, 
    style = list(
      color = "#000000",
      fontSize = 10
    ), 
    text = "@timtrice"
  ) %>% 
  hc_rangeSelector(verticalAlign = "bottom") %>% 
  hc_tooltip(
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
  ) %>% 
  # YAxis 0
  hc_add_yAxis(
    title = list(text = instruments$symbol), 
    relative = 4,
    labels = list(
      align = "left", 
      format = "${value}"
    )
  ) %>% 
  hc_add_series(
    # OHLC
    data = ohlc, 
    color = "#000000", 
    dataGrouping = list(enabled = FALSE), 
    id = "ohlc", 
    name = instruments$symbol, 
    tooltip = list(
      valueDecimals = 2, 
      valuePrefix = "$"
    ), 
    upColor = "#FFFFFF", 
    yAxis = 0
  ) %>% 
  # Dummy series to pad chart to the right
  hc_add_series(
    data = null_series, 
    showInLegend = FALSE, 
    dataGrouping = list(enabled = FALSE)
  ) %>% 
  hc_add_series(
    # EMA (9)
    data = EMA(Cl(ohlc), n = input$ema_fast_n), 
    color = "#0000FF",
    dataGrouping = list(enabled = FALSE),
    id = "c_ema_f",
    lineWidth = 1,
    marker = list(
      enabled = FALSE, 
      radius = 0
    ),
    name = "EMA(9)", 
    states = list(hover = list(enabled = FALSE)), 
    tooltip = list(
      valueDecimals = 2, 
      valuePrefix = "$"
    ), 
    type = "line",
    yAxis = 0
  ) %>%
  hc_add_series(
    # EMA (21)
    data = EMA(Cl(ohlc), n = input$ema_slow_n), 
    color = "#FF0000",
    dataGrouping = list(enabled = FALSE),
    id = "c_ema_s",
    lineWidth = 1,
    marker = list(
      enabled = FALSE, 
      radius = 0
    ),
    name = "EMA(21)", 
    states = list(hover = list(enabled = FALSE)), 
    tooltip = list(
      valueDecimals = 2, 
      valuePrefix = "$"
    ), 
    type = "line",
    yAxis = 0
  ) %>%
  # YAxis 1
  hc_add_yAxis(
    title = list(text = "Volume"), 
    relative = 1,
    labels = list(
      align = "left"
    ), 
    # maxPadding = 0, 
    # offset = 0, 
    resize = list(enabled = TRUE), 
    title = list(text = "Volume")
  ) %>% 
  hc_add_series(
    # Volume
    data = ohlc$volume, 
    color = "#89CFF0", 
    dataGrouping = list(enabled = FALSE), 
    id = "volume", 
    marker = list(
      enabled = FALSE, 
      radius = 0
    ),
    name = "Volume", 
    states = list(hover = list(enabled = FALSE)), 
    type = "column", 
    yAxis = 1
  ) %>% 
  hc_add_series(
    data = ohlc$vsma, 
    color = "#FF0000", 
    dataGrouping = list(enabled = FALSE), 
    id = "vsma", 
    lineWidth = 1, 
    marker = list(
      enabled = FALSE, 
      radius = 0
    ),
    name = "VSMA", 
    states = list(hover = list(enabled = FALSE)), 
    type = "line", 
    yAxis = 1
  ) %>% 
  # YAxis 2
  hc_add_yAxis(
    labels = list(align = "left"), 
    margin = 0, 
    maxPadding = 0, 
    minPadding = 0, 
    offset = 0, 
    plotLines = list(
      list(
        value = 0.25, 
        width = 1, 
        color = "#00FF00"
      ),
      list(
        value = 0, 
        width = 2, 
        color = "#000000"
      ),
      list(
        value = -0.25, 
        width = 1, 
        color = "#FF0000"
      )
    ), 
    softMax = 0.25, 
    softMin = -0.25, 
    relative = 1, 
    resize = list(enabled = TRUE), 
    title = list(text = "TRS")
  ) %>% 
  hc_add_series(
    data = EMA(ohlc$trs, n = input$trs_fast_n), 
    color = "#FF0000",
    dataGrouping = list(enabled = FALSE),
    id = "trs_ema_f",
    lineWidth = 1,
    marker = list(
      enabled = FALSE, 
      radius = 0
    ),
    name = "TRS EMA(9)", 
    states = list(hover = list(enabled = FALSE)), 
    tooltip = list(
      valueDecimals = 2
    ), 
    type = "line",
    yAxis = 2
  ) %>% 
  hc_add_series(
    data = EMA(ohlc$trs, n = input$trs_slow_n), 
    color = "#0000FF",
    dataGrouping = list(enabled = FALSE),
    id = "trs_ema_s",
    lineWidth = 1,
    marker = list(
      enabled = FALSE, 
      radius = 0
    ),
    name = "TRS EMA(21)", 
    states = list(hover = list(enabled = FALSE)), 
    tooltip = list(
      valueDecimals = 2
    ), 
    type = "line",
    yAxis = 2
  ) %>% 
  # YAxis 3
  hc_add_yAxis(
    labels = list(align = "left"), 
    margin = 0, 
    maxPadding = 0, 
    minPadding = 0, 
    offset = 0, 
    plotLines = list(
      list(
        value = 0.1, 
        width = 1, 
        color = "#00FF00"
      ),
      list(
        value = 0, 
        width = 2, 
        color = "#000000"
      ),
      list(
        value = -0.1, 
        width = 1, 
        color = "#FF0000"
      )
    ), 
    relative = 1, 
    resize = list(enabled = TRUE), 
    softMax = 0.1, 
    softMin = -0.1, 
    title = list(text = "TRV")
  ) %>% 
  hc_add_series(
    data = EMA(ohlc$trv, n = input$trv_fast_n), 
    color = "#FF0000",
    dataGrouping = list(enabled = FALSE),
    id = "trv_ema_f",
    lineWidth = 1,
    marker = list(
      enabled = FALSE, 
      radius = 0
    ),
    name = "TRV EMA(9)", 
    states = list(hover = list(enabled = FALSE)), 
    tooltip = list(
      valueDecimals = 2
    ), 
    type = "line",
    yAxis = 3
  ) %>% 
  hc_add_series(
    data = EMA(ohlc$trv, n = input$trv_slow_n), 
    color = "#0000FF",
    dataGrouping = list(enabled = FALSE),
    id = "trv_ema_s",
    lineWidth = 1,
    marker = list(
      enabled = FALSE, 
      radius = 0
    ),
    name = "TRV EMA(21)", 
    states = list(hover = list(enabled = FALSE)), 
    tooltip = list(
      valueDecimals = 2
    ), 
    type = "line",
    yAxis = 3
  ) %>% 
  hc_annotations(
    hc, 
    list(
      type = "infinityLine", 
      shapeOptions = list(
        dashStyle = "Solid", 
        stroke = "#FF0000", 
        strokeWidth = 1
      ), 
      typeOptions = list(
        type = "ray",
        points = list(
          list(
            x = as.integer(format(as.Date("2022-01-04"), format = "%s")) * 1000,
            y = 182.94
          ),
          list(
            x = as.integer(format(Sys.Date(), format = "%s")) * 1000,
            y = 182.88
          )
        ),
        xAxis = 0,
        yAxis = 0
      )
    ), 
    list(
      type = "infinityLine", 
      shapeOptions = list(
        dashStyle = "Solid", 
        stroke = "#00FF00", 
        strokeWidth = 1
      ), 
      typeOptions = list(
        type = "ray",
        points = list(
          list(
            x = as.integer(format(as.Date("2022-06-16"), format = "%s")) * 1000,
            y = 129.04
          ),
          list(
            x = as.integer(format(Sys.Date(), format = "%s")) * 1000,
            y = 129.04
          )
        ),
        xAxis = 0,
        yAxis = 0
      )
    ), 
    list(
      type = "infinityLine", 
      shapeOptions = list(
        dashStyle = "Solid", 
        stroke = "#0000FF", 
        strokeWidth = 1
      ), 
      typeOptions = list(
        type = "ray",
        points = list(
          list(
            x = as.integer(format(as.Date("2019-01-03"), format = "%s")) * 1000,
            y = 35.5
          ),
          list(
            x = as.integer(format(as.Date("2020-03-23"), format = "%s")) * 1000,
            y = 53.15
          )
        ),
        xAxis = 0,
        yAxis = 0
      )
    ), 
    list(
      type = "infinityLine", 
      shapeOptions = list(
        dashStyle = "Solid", 
        stroke = "#0000FF", 
        strokeWidth = 1
      ), 
      typeOptions = list(
        type = "ray",
        points = list(
          list(
            x = as.integer(format(as.Date("2022-01-04"), format = "%s")) * 1000,
            y = 182.94
          ),
          list(
            x = as.integer(format(as.Date("2022-03-30"), format = "%s")) * 1000,
            y = 179.61
          )
        ),
        xAxis = 0,
        yAxis = 0
      )
    ), 
    list(
      type = "infinityLine", 
      shapeOptions = list(
        dashStyle = "Solid", 
        stroke = "#0000FF", 
        strokeWidth = 1
      ), 
      typeOptions = list(
        type = "ray",
        points = list(
          list(
            x = as.integer(format(as.Date("2022-06-16"), format = "%s")) * 1000,
            y = 129.04
          ),
          list(
            x = as.integer(format(as.Date("2022-10-13"), format = "%s")) * 1000,
            y = 134.37
          )
        ),
        xAxis = 0,
        yAxis = 0
      )
    ), 
    list(
      type = "infinityLine", 
      shapeOptions = list(
        dashStyle = "Solid", 
        stroke = "#00FF00", 
        strokeWidth = 1
      ), 
      typeOptions = list(
        type = "ray",
        points = list(
          list(
            x = as.integer(format(as.Date("2022-09-30"), format = "%s")) * 1000,
            y = 138.21
          ),
          list(
            x = as.integer(format(Sys.Date(), format = "%s")) * 1000,
            y = 138.21
          )
        ),
        xAxis = 0,
        yAxis = 0
      )
    ), 
    list(
      # labelOptions = list(
      #   # align = "left",
      #   backgroundColor = "#FFFFFF",
      #   borderColor = "#000000", 
      #   shape = "callout",
      #   # verticalAlign = "middle",
      #   x = 0
      #   # y = 0
      # ),
      labels = list(
        list(
          align = "center", 
          backgroundColor = "#FFFFFF",
          borderColor = "#000000",
          distance = 10, 
          point = list(
            yAxis = 0, 
            xAxis = 0, 
            x = as.integer(format(as.Date("2022-01-04"), format = "%s")) * 1000, 
            y = 182.88
          ), 
          shape = "callout",
          text = "ATH", 
          verticalAlign = "top"
        ),
        list(
          align = "center", 
          backgroundColor = "#FFFFFF",
          borderColor = "#000000",
          point = list(
            yAxis = 0, 
            xAxis = 0, 
            x = as.integer(format(as.Date("2022-06-16"), format = "%s")) * 1000, 
            y = 129.04
          ), 
          shape = "callout",
          text = "52wk Low", 
          verticalAlign = "top", 
          y = 10
        )
      )
    )
  ) %>% 
  hc_add_dependency(name = "modules/annotations-advanced.js")
