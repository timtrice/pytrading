#' @title TRV vs TRS Scatter Plot
#' @description This plot shows a symbols true relative strength versus its 
#'   true relative volume. Symbols to the upper right should be considered very 
#'   strong while symbols to the upper left very weak; both of which on high 
#'   volume. Symbols below the y-axis should be considered questionable but 
#'   still investigated the further from the x-axis they are. 

##----libraries-----------------------------------------------------------------
library(highcharter)

##----data----------------------------------------------------------------------

# Get datasets only of the watchlist being called and `params$market`. Ignore 
# params$stock and params$sector which will be picked up if it is within the 
# watchlist.
df <- ohlc[c(params$market, watchlist$instrument.symbol)]

# Get last row of each dataset to obtain `tpc` values
last_df <- map_df(.x = df, .f = last)

last_df$symbol <- names(df)

##----plot----------------------------------------------------------------------
hchart(last_df, "scatter", hcaes(x = tpc, y = tvc, group = symbol)) %>% 
  hc_xAxis(
    title = list(text = "True Price Change"), 
    plotLines = list(list(value = 0, color = "#000000"))
  ) %>% 
  hc_yAxis(
    title = list(text = "True Volume Change"), 
    # The width has to be 2 else seems it's hidden behind the axis line (or 
    # whatever it's called)
    plotLines = list(list(value = 1, color = "#000000", width = 2))
  ) %>% 
  hc_legend(enabled = FALSE) %>% 
  hc_title(text = "True Price Change vs True Price Volume", align = "left") %>%
  hc_subtitle(
    text = subtitle, 
    align = "left"
  ) %>%
  hc_caption(
    text = "Tim Trice (https://timtrice.substack.com/)", 
    align = "right"
  ) %>%
  hc_exporting(
    enabled = TRUE,
    scale = 1, 
    filename = glue(
      "{format(last_observation, format = '%F-%H%M')}", 
      " - ", 
      "TPC-v-TVC", 
      " - ", 
      "{params$frequency}"
    ), 
    chartOptions = list(
      rangeSelector.enabled = FALSE
    )
  )

