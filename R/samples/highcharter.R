highchart(type = "stock") %>%
  # hc_navigator(enabled = FALSE) %>% 
  # hc_rangeSelector(enabled = FALSE) %>% 
  # hc_scrollbar(enabled = FALSE) %>% 
  hc_title(text = symbol, align = "left") %>%
  hc_subtitle(text = subtitle, align = "left") %>%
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
    #   list(
    #     # Stock
    #     title = list(text = symbol),
    #     labels = list(format = ("${value}")),
    #     opposite = TRUE, 
    #     offset = 30, 
    #     height = 400, 
    #     top = 50
    #   ),
    #   list(
    #     # Market
    #     title = list(text = comp_sym),
    #     labels = list(format = ("${value}")),
    #     showLastLabel = FALSE,
    #     opposite = FALSE, 
    #     height = 400, 
    #     top = 50
    #   ), 
    #   list(
    #     title = list(text = "Volume"), 
    #     opposite = TRUE, 
    #     offset = 30, 
    #     height = 100, 
    #     top = 450
    #   ),
    #   list(
    #     title = list(text = "True Relative Volume"),
    #     offset = 30,
    #     height = "20%",
    #     top = "60%"
    #   ),
    #   list(
    #     title = list(text = "True Relative Strength"),
    #     offset = 30,
    #     height = "20%",
    #     top = "80%"
    #   )
  ) %>%
  hc_add_series(df, name = symbol, upColor = "white", color = "black", dataGrouping = list(enabled = FALSE))  %>%
  hc_add_series(df$ema_f, name = "Fast EMA", yAxis = 0, color = "blue", lineWidth = 1) %>%
  hc_add_series(df$ema_s, name = "Slow EMA", yAxis = 0, color = "red", lineWidth = 1) %>%
  # hc_add_series(data = comp_df$Close, name = comp_sym, yAxis = 0, type = "spline", color = "#808080", lineWidth = 1) %>%
  hc_add_series(df$Volume, name = "Volume", yAxis = 1, color = "#808080", type = "column") %>%
  hc_add_series(df$vsma, name = "VSMA", yAxis = 1, color = "red", lineWidth = 1) %>%
  hc_add_series(df$trv_f, name = "Fast TRV", yAxis = 2, color = "blue", lineWidth = 1) %>%
  hc_add_series(df$trv_s, name = "Slow TRV", yAxis = 2, color = "red", lineWidth = 1) %>%
  hc_add_series(df$trs_f, name = "Fast TRS", yAxis = 3, color = "blue", lineWidth = 1) %>%
  hc_add_series(df$trs_s, name = "Slow TRS", yAxis = 3, color = "red", lineWidth = 1) %>%
  hc_annotations(
    list(
      labels = list(
        list(
          backgroundColor = 'white',
          borderColor = "#FFFFFF",
          point = list(
            x = 5,
            y = 20
          ),
          align = "left",
          text = glue::glue(
            "<b>{symbol}</b>&nbsp;", 
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #FF0000'>EMA({params$ema_fast_n}): ${formatC(last(df$ema_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #0000FF'>EMA({params$ema_slow_n}): ${formatC(last(df$ema_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #808080'>SPY: ${formatC(last(comp_df$Close)[[1]], format = 'f', digits = 2, big.mark = ',')}</span>"
          ),
          useHTML = TRUE
        ),
        list(
          backgroundColor = 'white',
          borderColor = "#FFFFFF",
          point = list(
            x = 5,
            y = 350
          ),
          align = "left",
          text = glue::glue(
            "<b>Volume</b>&nbsp;",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #808080'>Volume: {formatC(last(df$Volume)[[1]], format = 'f', digits = 0, big.mark = ',')}</span>",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #FF0000'>VSMA({params$vsma_n}): ${formatC(last(df$vsma)[[1]], format = 'f', digits = 0, big.mark = ',')}</span>"
          ),
          useHTML = TRUE
        ),
        list(
          backgroundColor = 'white',
          borderColor = "#FFFFFF",
          point = list(
            x = 5,
            y = 505
          ),
          align = "left",
          text = glue::glue(
            "<b>True Relative Volume</b>&nbsp;", 
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #FF0000'>EMA({params$trv_fast_n}): {formatC(last(df$trv_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
            "&nbsp;&#9830;&nbsp;",
            "<span style='color: #0000FF'>EMA({params$trv_slow_n}): {formatC(last(df$trv_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
          ),
          useHTML = TRUE
        ),
        list(
          backgroundColor = 'white',
          borderColor = "#FFFFFF",
          point = list(
            x = 5,
            y = 660
          ),
          align = "left",
          text = glue::glue(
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
  hc_size(height = 1000)
