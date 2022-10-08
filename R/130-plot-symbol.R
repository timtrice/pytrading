#' @title Plot symbol
#' @description How to get ski
#' @details By default, if a symbol is not explicitly named then the chart 
#'   will plot `params$symbol`. Otherwise, it will plot the symbol passed.
#' @TODO change date format of x-axis. Have it correct now, in part. But it is 
#'   not going to work on different scales. Need to find a way to customize this 
#'   depending on the value of `params$frequency`.

##----libraries-----------------------------------------------------------------
library(dplyr)
library(glue)
library(highcharter)
library(purrr)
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

## ----data---------------------------------------------------------------------
ohlc <- df$ohlc

if (!(params$symbol %in% names(ohlc)))
  stop(glue("{params$symbol} is not in OHLC dataset."), call. = FALSE)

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

# Extract symbol OHLC
ohlc <-ohlc[[params$symbol]]

# If stock is "SPY" then we can't calculate TRS or TRV. Instead, just take the 
# EMAs for both `tpc` and `tvc` and plot them.
if (params$symbol == "SPY") {
  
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

# Filter on dates
ohlc <- filter(ohlc, datetime >= params$start_date & datetime <= params$end_date)

# Get date and time of last observation. SPY should always be in the dataset so 
# we'll look there.
last_observation <- max(ohlc$datetime)

# Format a subttitle for all plots showing the date (if weekly or daily) and 
# time (if intraday) along with the frequency.
if (!(params$frequency %in% c("W1", "D1"))) {
  caption <- glue(
    "{format(last_observation, format = '%F %T %Z')} ({params$frequency})"
  )
} else {
  caption <- glue(
    "{format(last_observation, format = '%F')} ({params$frequency})"
  )
}

# Trim dataset to last 78 rows. This seems to look good on all time frames 
# without cluttering things up.
ohlc <- tail(ohlc, n = 156L)

# Have to convert to xts object else won't plot bars on chart
ohlc <- xts(
  x = select(ohlc, -c("datetime", "symbol")), 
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
  hc_title(text = params$symbol, align = "left") %>%
  hc_subtitle(
    text = glue(
      "{df$details[df$details$symbol == {params$symbol},]$description}", 
      " - ", 
      "{df$details[df$details$symbol == {params$symbol},]$exchange}" 
    ), 
    align = "left"
  ) %>%
  hc_caption(
    text = caption, 
    # useHTML = TRUE, 
    align = "right"
  ) %>% 
  hc_credits(
    enabled = TRUE, 
    text = "https://timtrice.substack.com/", 
    href = "https://timtrice.substack.com/"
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
    name = params$symbol, 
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
            "<b>{params$symbol} ({params$frequency})</b>&nbsp;",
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
      "{params$symbol}", 
      " - ", 
      "{params$frequency}"
    ), 
    chartOptions = list(
      rangeSelector.enabled = FALSE
    )
  ) %>% 
  hc_xAxis(dateTimeLabelFormats = time_scale, type = "datetime") 
