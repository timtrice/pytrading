#' @title Plot symbol
#' @description How to get ski
#' @details By default, if a symbol is not explicitly named then the chart 
#'   will plot `params$stock`. Otherwise, it will plot the symbol passed.
#' @TODO change date format of x-axis. Have it correct now, in part. But it is 
#'   not going to work on different scales. Need to find a way to customize this 
#'   depending on the value of `params$frequency`.

##----libraries-----------------------------------------------------------------
library(highcharter)

##----symbol--------------------------------------------------------------------
if (!exists("symbol")) symbol <- params$stock

##----data----------------------------------------------------------------------
df <- ohlc[[symbol]]

df$ema_f <- EMA(Cl(df), n = params$ema_fast_n)
df$ema_s <- EMA(Cl(df), n = params$ema_slow_n)
df$trs_f <- EMA(df$trs, n = params$trs_fast_n)
df$trs_s <- EMA(df$trs, n = params$trs_slow_n)
df$trv_f <- EMA(df$trv, n = params$trv_fast_n)
df$trv_s <- EMA(df$trv, n = params$trv_slow_n)

# Trim dataset to last 78 rows. This seems to look good on all time frames 
# without cluttering things up.
df <- tail(df, n = 156L)

##----plot----------------------------------------------------------------------
highchart(type = "stock", theme = hc_theme_elementary()) %>% 
  hc_navigator(enabled = FALSE) %>%
  hc_rangeSelector(enabled = FALSE) %>%
  hc_scrollbar(enabled = FALSE) %>%
  hc_title(text = symbol, align = "left") %>%
  hc_subtitle(
    text = glue(
      "{details[[{symbol}]]$description} - {details[[{symbol}]]$exchange}"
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
    df, 
    name = symbol, 
    upColor = "white", 
    color = "black", 
    dataGrouping = list(enabled = FALSE)
  )  %>%
  hc_add_series(
    df$ema_f, 
    name = "Fast EMA", 
    yAxis = 0, 
    color = "blue", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    df$ema_s, 
    name = "Slow EMA", 
    yAxis = 0, 
    color = "red", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    df$volume, 
    name = "Volume", 
    yAxis = 1, 
    type = "column", 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    df$vsma, 
    name = "VSMA", 
    yAxis = 1, 
    color = "red", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    df$trv_f, 
    name = "Fast TRV", 
    yAxis = 2, 
    color = "blue", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    df$trv_s, 
    name = "Slow TRV", 
    yAxis = 2, 
    color = "red", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    df$trs_f, 
    name = "Fast TRS", 
    yAxis = 3, 
    color = "blue", 
    lineWidth = 1, 
    dataGrouping = list(enabled = FALSE)
    ) %>%
  hc_add_series(
    df$trs_s, 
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
            "<b>{symbol} ({params$frequency})</b>&nbsp;",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #FF0000'>EMA({params$ema_fast_n}): ${formatC(last(df$ema_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #0000FF'>EMA({params$ema_slow_n}): ${formatC(last(df$ema_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
            "<span style='color: #808080'>Volume: {formatC(last(df$volume)[[1]], format = 'f', digits = 0, big.mark = ',')}</span>",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #FF0000'>VSMA({params$vsma_n}): {formatC(last(df$vsma)[[1]], format = 'f', digits = 0, big.mark = ',')}</span>"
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
            "<span style='color: #FF0000'>EMA({params$trv_fast_n}): {formatC(last(df$trv_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #0000FF'>EMA({params$trv_slow_n}): {formatC(last(df$trv_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
            "<span style='color: #FF0000'>EMA({params$trs_fast_n}): {formatC(last(df$trs_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #0000FF'>EMA({params$trs_slow_n}): {formatC(last(df$trs_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
      "{symbol}", 
      " - ", 
      "{params$frequency}"
    ), 
    chartOptions = list(
      rangeSelector.enabled = FALSE
    )
  ) %>% 
  hc_xAxis(dateTimeLabelFormats = list(week = "%b %e"), type = "datetime") 
