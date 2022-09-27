#' https://jkunst.com/highcharter/articles/stock.html
library(highcharter)

ohlc$QQQ$ema_f <- EMA(Cl(ohlc$QQQ), n = 3L)
ohlc$QQQ$ema_s <- EMA(Cl(ohlc$QQQ), n = 8L)

highchart(type = "stock") |>
  hc_yAxis_multiples(create_axis(4, height = c(4, 0.5, 0.5, 0.5), turnopposite = TRUE)) |>
  hc_add_series(ohlc$QQQ, name = "QQQ")  |>
  hc_add_series(ohlc$QQQ$ema_f, yAxis = 0, name = "Fast EMA") |>
  hc_add_series(ohlc$QQQ$ema_s, yAxis = 0, name = "Slow EMA") |>
  hc_add_series(ohlc$QQQ$volume, color = "gray", yAxis = 1, name = "Volume", type = "column") |>
  hc_add_series(ohlc$QQQ$vsma, color = "red", yAxis = 1, name = "VSMA") |>
  hc_add_series(ohlc$QQQ$trv_f, color = "blue", yAxis = 2, name = "Fast TRV") |>
  hc_add_series(ohlc$QQQ$trv_s, color = "red", yAxis = 2, name = "Slow TRV") |>
  hc_add_series(ohlc$QQQ$trs_f, color = "blue", yAxis = 3, name = "Fast TRS") |>
  hc_add_series(ohlc$QQQ$trs_s, color = "red", yAxis = 3, name = "Slow TRS") |> 
  hc_tooltip(valueDecimals = 2) |> 
  hc_size(height = 800)
