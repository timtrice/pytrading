#' @title Plot symbol
#' @description How to get ski
#' @details By default, if a symbol is not explicitly named then the chart 
#'   will plot `params$stock`. Otherwise, it will plot the symbol passed.
#' @TODO change date format of x-axis. Have it correct now, in part. But it is 
#'   not going to work on different scales. Need to find a way to customize this 
#'   depending on the value of `params$frequency`.

##----libraries-----------------------------------------------------------------
library(dplyr)
library(glue)
library(highcharter)
library(purrr)
library(reticulate)
library(tidyquant)

##----options-------------------------------------------------------------------
# Do not display in UTC. Wish I could display in EDT as the dataset is 
# formatted but apparently we're going to ignore the data and just either do 
# UTC or local. Awesome...
# hcGopts <- getOption("highcharter.global")
# hcGopts$useUTC <- FALSE
# options(highcharter.global = hcGopts)

##----functions-----------------------------------------------------------------
source(here::here("./R/functions.R"))

## ----instrument-details-------------------------------------------------------
# This script will retrieve fundamental details on symbols. The advantage here 
# is that it has the symbols' description (e.g., company name), exchange, and 
# dividend info which could come in handy on plots.

py$symbols <- params$stock
source_python(here::here("./py/008-get-instrument.py"))

## ----price-history------------------------------------------------------------
# Get OHLC data for all symbols
ohlc <- map_df(
  .x = c(params$market, params$stock), 
  .f = function(x) {
    py$symbol <- x
    py$frequency <- params$frequency
    py$atr_n <- params$atr_n
    py$vsma_n <- params$vsma_n
    py$ema_fast_n <- params$ema_fast_n
    py$ema_slow_n <- params$ema_slow_n
    
    source_python(here::here("./py/009-get-price-history.py"))
    return (ohlc)
  }
)

# Get date and time of last observation
last_observation <- max(ohlc$datetime)

# Split datasets by symbol
ohlc <- split(ohlc, f = ohlc$symbol)

# Calculate TRS against `params$market`
ohlc <- map_at(
  .x = ohlc, 
  .at = vars(-{params$market}), 
  .f = ~ trs(
    x = .x, 
    y = ohlc[[params$market]], 
    trs_fast_n = params$trs_fast_n, 
    trs_slow_n = params$trs_slow_n
  )
)

# Calculate TRV against `params$market`
ohlc <- map_at(
  .x = ohlc, 
  .at = vars(-{params$market}), 
  .f = ~ trv(
    x = .x, 
    y = ohlc[[params$market]], 
    trv_fast_n = params$trv_fast_n, 
    trv_slow_n = params$trv_slow_n
  )
)

# Bind back the dataframes
ohlc <-ohlc[[params$stock]]

# Trim dataset to last 78 rows. This seems to look good on all time frames 
# without cluttering things up.
ohlc <- tail(ohlc, n = 156L)

# If stock is "SPY" then we can't calculate TRS or TRV. Instead, just take the 
# EMAs for both `tpc` and `tvc` and plot them.
if (params$stock == "SPY") {
  
  ohlc <- tq_mutate(ohlc, select = tpc, mutate_fun = EMA, n = params$trs_fast_n, col_rename = "trs_f")
  
  ohlc <- tq_mutate(ohlc, select = tpc, mutate_fun = EMA, n = params$trs_slow_n, col_rename = "trs_s")
  
  ohlc <- tq_mutate(ohlc, select = tvc, mutate_fun = EMA, n = params$trv_fast_n, col_rename = "trv_f")
  
  ohlc <- tq_mutate(ohlc, select = tvc, mutate_fun = EMA, n = params$trv_slow_n, col_rename = "trv_s")

} else {
  
  ohlc <- tq_mutate(ohlc, select = trs, mutate_fun = EMA, n = params$trs_fast_n, col_rename = "trs_f")
  
  ohlc <- tq_mutate(ohlc, select = trs, mutate_fun = EMA, n = params$trs_slow_n, col_rename = "trs_s")
  
  ohlc <- tq_mutate(ohlc, select = trv, mutate_fun = EMA, n = params$trv_fast_n, col_rename = "trv_f")
  
  ohlc <- tq_mutate(ohlc, select = trv, mutate_fun = EMA, n = params$trv_slow_n, col_rename = "trv_s")

}

# Have to convert to xts object else won't plot bars on chart
ohlc <- xts(
  x = ohlc[, -c(1:2)], 
  order.by = as.POSIXct(ohlc$datetime), 
  tz = "America/New_York"
)

# Customize time frame that shows at bottom of the chart
if (params$frequency == "D1") {
  time_scale <- list(week = "%b %e")
} else if (params$frequency == "M30") {
  time_scale <- list(day = "%b %e")
} else if (params$frequency == "M15") {
  time_scale <- list(day = "%b %e")
} else if (params$frequency == "M10") {
  time_scale <- list(day = "%b %e")
} else if (params$frequency == "M5") {
  time_scale <- list(day = "%b %e\n%H:%M")
} else if (params$frequency == "M1") {
  time_scale <- list(hour = "%b %e\n%H:%M")
}

##----plot----------------------------------------------------------------------
highchart(type = "stock", theme = hc_theme_elementary()) %>% 
  hc_navigator(enabled = FALSE) %>%
  hc_rangeSelector(enabled = FALSE) %>%
  hc_scrollbar(enabled = FALSE) %>%
  hc_title(text = params$stock, align = "left") %>%
  hc_subtitle(
    text = glue(
      "{details[[{params$stock}]]$description} - {details[[{params$stock}]]$exchange}"
    ), 
    align = "left"
  ) %>%
  hc_caption(
    text = "Tim Trice (https://timtrice.substack.com/)", 
    useHTML = TRUE, 
    align = "right"
  ) %>% 
  hc_yAxis_multiples(
    create_axis(
      naxis = 4, 
      height = c(2, 1, 1, 1), 
      turnopposite = FALSE, 
      offset = 30
    )
  ) %>%
  hc_add_series(
    ohlc, 
    name = params$stock, 
    upColor = "white", 
    color = "black", 
    dataGrouping = list(enabled = FALSE)
  )  %>%
  hc_add_series(
    ohlc$ema_f, 
    name = "Fast EMA", 
    yAxis = 0, 
    color = "blue", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    ohlc$ema_s, 
    name = "Slow EMA", 
    yAxis = 0, 
    color = "red", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    ohlc$volume, 
    name = "Volume", 
    yAxis = 1, 
    type = "column", 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    ohlc$vsma, 
    name = "VSMA", 
    yAxis = 1, 
    color = "red", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    ohlc$trv_f, 
    name = "Fast TRV", 
    yAxis = 2, 
    color = "blue", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    ohlc$trv_s, 
    name = "Slow TRV", 
    yAxis = 2, 
    color = "red", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    ohlc$trs_f, 
    name = "Fast TRS", 
    yAxis = 3, 
    color = "blue", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    ohlc$trs_s, 
    name = "Slow TRS", 
    yAxis = 3, 
    color = "red", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_annotations(
    list(
      labels = list(
        list(
          backgroundColor = 'white',
          borderColor = "#FFFFFF",
          point = list(
            x = 5,
            y = 10
          ),
          align = "left",
          text = glue(
            "<b>{params$stock} ({params$frequency})</b>&nbsp;",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #0000FF'>EMA({params$ema_fast_n}): ${formatC(last(ohlc$ema_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #FF0000'>EMA({params$ema_slow_n}): ${formatC(last(ohlc$ema_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
          ),
          useHTML = TRUE
        ),
        list(
          # Volume
          backgroundColor = 'white',
          borderColor = "#FFFFFF",
          point = list(
            x = 5,
            y = 390
          ),
          align = "left",
          text = glue(
            "<b>Volume</b>&nbsp;",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #808080'>Volume: {formatC(last(ohlc$volume)[[1]], format = 'f', digits = 0, big.mark = ',')}</span>",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #FF0000'>VSMA({params$vsma_n}): {formatC(last(ohlc$vsma)[[1]], format = 'f', digits = 0, big.mark = ',')}</span>"
          ),
          useHTML = TRUE
        ),
        list(
          # True Relative Volume
          backgroundColor = 'white',
          borderColor = "#FFFFFF",
          point = list(
            x = 5,
            y = 570
          ),
          align = "left",
          text = glue(
            "<b>True Relative Volume</b>&nbsp;",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #0000FF'>EMA({params$trv_fast_n}): {formatC(last(ohlc$trv_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #FF0000'>EMA({params$trv_slow_n}): {formatC(last(ohlc$trv_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
          ),
          useHTML = TRUE
        ),
        list(
          # True Relative Strength
          backgroundColor = 'white',
          borderColor = "#FFFFFF",
          point = list(
            x = 5,
            y = 750
          ),
          align = "left",
          text = glue(
            "<b>True Relative Strength</b>&nbsp;",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #0000FF'>EMA({params$trs_fast_n}): {formatC(last(ohlc$trs_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #FF0000'>EMA({params$trs_slow_n}): {formatC(last(ohlc$trs_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
          ),
          useHTML = TRUE
        )
      )
    )
  ) %>%
  hc_legend(enabled = FALSE) %>%
  hc_tooltip(valueDecimals = 2) %>%
  hc_size(height = 1000) %>% 
  hc_exporting(
    enabled = TRUE,
    scale = 1, 
    filename = glue(
      "{format(last_observation, format = '%F-%H%M')}", 
      " - ", 
      "{params$stock}", 
      " - ", 
      "{params$frequency}"
    ), 
    chartOptions = list(
      rangeSelector.enabled = FALSE
    )
  ) %>% 
  hc_xAxis(dateTimeLabelFormats = time_scale, type = "datetime") 
