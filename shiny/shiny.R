##----libraries-----------------------------------------------------------------
library(dplyr)
library(glue)
library(highcharter)
library(lubridate)
library(reticulate)
library(xts)

##----functions-----------------------------------------------------------------
source(here::here("./R/functions.R"))

##----ui------------------------------------------------------------------------
ui <- fluidPage(
  
  # Application title
  titlePanel("Market Analysis"),
  
  # Sidebar with a slider input for number of bins
  sidebarLayout(
    sidebarPanel(
      textInput(
        "symbol", 
        label = "Symbol", 
        value = "AAPL"
      ), 
      textInput(
        "market", 
        label = "Market", 
        value = "SPY"
      ), 
      selectInput(
        "frequency", 
        label = "Frequency", 
        choices = c("W1", "D1", "M30", "M15", "M10", "M5", "M1"), 
        selected = "D1"
      ), 
      dateInput("start_datetime", "Start Date", value = "1970-01-01"), 
      dateInput("end_datetime", "End Date", value = Sys.Date()), 
      numericInput("ema_fast_n", "Fast EMA:", value = 9L, min = 1L, max = 49L),
      numericInput("ema_slow_n", "Slow EMA:", value = 21L, min = 2L, max = 50L),
      numericInput("atr_n", "ATR:", value = 10L, min = 2L, max = 50L),
      numericInput("vsma_n", "VSMA:", value = 10L, min = 2L, max = 50L),
      numericInput("trs_fast_n", "Fast TRS:", value = 9L, min = 1L, max = 49L),
      numericInput("trs_slow_n", "Slow TRS:", value = 21L, min = 2L, max = 50L),
      numericInput("trv_fast_n", "Fast TRV:", value = 9L, min = 1L, max = 49L),
      numericInput("trv_slow_n", "Slow TRV:", value = 21L, min = 2L, max = 50L),
      actionButton("update", "Update"),
      fluid = FALSE, 
      width = 2
    ),
    mainPanel(
      highchartOutput(outputId = "chart", height = "1000px"), 
      width = 10
    )
  )
  
)

##----server--------------------------------------------------------------------
server <- function(input, output, session) {
  
  ##----input-watchlist---------------------------------------------------------
  observeEvent(
    eventExpr = input$update, 
    handlerExpr = {
      
      symbol <- input$symbol
      
      x <- list(
        "symbols" = input$symbol, 
        "market" = input$market, 
        "frequency" = input$frequency,
        "start_datetime" = input$start_datetime,
        "end_datetime" = input$end_datetime,
        "atr_n" = input$atr_n, 
        "vsma_n" = input$vsma_n, 
        "ema_fast_n" = input$ema_fast_n,
        "ema_slow_n" = input$ema_slow_n, 
        "trs_fast_n" = input$trs_fast_n, 
        "trs_slow_n" = input$trs_slow_n, 
        "trv_fast_n" = input$trv_fast_n, 
        "trv_slow_n" = input$trv_slow_n
      )
      
      # Set parameters for python scripts
      py$input <- r_to_py(x)
      
      # Get instrument details
      source_python(here::here("./py/get_instruments.py"))
      
      # Get instrument description
      description <- instruments$description[instruments$symbol == symbol]

      exchange <- instruments$exchange[instruments$symbol == symbol]

      # Get OHLC + calcs
      source_python(here::here("./py/get_ohlc.py"))
      
      # Fitler out symbol
      ohlc.xts <- ohlc[ohlc$symbol == symbol,]

      # Convert to xts for plotting
      ohlc.xts <- xts(
        x = ohlc.xts[,-c(6:7)],
        order.by = ohlc.xts$datetime,
        tz = "America/New_York"
      )

      # Trim off the last bit of data
      ohlc.xts <- tail(ohlc.xts, n = 78 * 3)

      # Get date/time of last observation
      last_observation <- last(index(ohlc.xts))

      # Customize time frame that shows at bottom of the chart. Additionally, round
      # `last_observation` up to nearest time frame to reflect ending period better.
      if (input$frequency == "W1") {
        time_scale <- list(week = "%b %e")
      } else if (input$frequency == "D1") {
          time_scale <- list(week = "%b %e")
      } else if (input$frequency == "M30") {
        time_scale <- list(day = "%b %e")
        last_observation <- ceiling_date(last_observation + seconds(1), "30 mins")
      } else if (input$frequency == "M15") {
        time_scale <- list(day = "%b %e")
        last_observation <- ceiling_date(last_observation + seconds(1), "15 mins")
      } else if (input$frequency == "M10") {
        time_scale <- list(day = "%b %e")
        last_observation <- ceiling_date(last_observation + seconds(1), "10 mins")
      } else if (input$frequency == "M5") {
        time_scale <- list(day = "%b %e\n%H:%M")
        last_observation <- ceiling_date(last_observation + seconds(1), "5 mins")
      } else if (input$frequency == "M1") {
        time_scale <- list(hour = "%b %e\n%H:%M")
        last_observation <- ceiling_date(last_observation + seconds(1), "minute")
      }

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

      output$chart <- renderHighchart2({

        highchart(type = "stock", theme = hc_theme_elementary()) %>%
          hc_navigator(enabled = FALSE) %>%
          hc_rangeSelector(enabled = FALSE) %>%
          hc_scrollbar(enabled = FALSE) %>%
          hc_title(text = symbol, align = "left") %>%
          hc_subtitle(
            text = glue("{description} - {exchange}" ),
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
            ohlc.xts,
            name = symbol,
            upColor = "white",
            color = "black",
            dataGrouping = list(enabled = FALSE)
          )  %>%
          hc_add_series(
            ohlc.xts$ema_f,
            name = "Fast EMA",
            yAxis = 0,
            color = "blue",
            lineWidth = 1,
            dataGrouping = list(enabled = FALSE)
          ) %>%
          hc_add_series(
            ohlc.xts$ema_s,
            name = "Slow EMA",
            yAxis = 0,
            color = "red",
            lineWidth = 1,
            dataGrouping = list(enabled = FALSE)
          ) %>%
          hc_add_series(
            ohlc.xts$volume,
            name = "Volume",
            yAxis = 1,
            type = "column",
            dataGrouping = list(enabled = FALSE)
          ) %>%
          hc_add_series(
            ohlc.xts$vsma,
            name = "VSMA",
            yAxis = 1,
            color = "red",
            lineWidth = 1,
            dataGrouping = list(enabled = FALSE)
          ) %>%
          hc_add_series(
            ohlc.xts$trv_f,
            name = "Fast TRV",
            yAxis = 2,
            color = "blue",
            lineWidth = 1,
            dataGrouping = list(enabled = FALSE)
          ) %>%
          hc_add_series(
            ohlc.xts$trv_s,
            name = "Slow TRV",
            yAxis = 2,
            color = "red",
            lineWidth = 1,
            dataGrouping = list(enabled = FALSE)
          ) %>%
          hc_add_series(
            ohlc.xts$trs_f,
            name = "Fast TRS",
            yAxis = 3,
            color = "blue",
            lineWidth = 1,
            dataGrouping = list(enabled = FALSE)
          ) %>%
          hc_add_series(
            ohlc.xts$trs_s,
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
                    "<b>{symbol} ({input$frequency})</b>&nbsp;",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #0000FF'>EMA({input$ema_fast_n}): ${formatC(last(ohlc.xts$ema_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>EMA({input$ema_slow_n}): ${formatC(last(ohlc.xts$ema_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
                    "<span style='color: #808080'>Volume: {formatC(last(ohlc.xts$volume)[[1]], format = 'f', digits = 0, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>VSMA({input$vsma_n}): {formatC(last(ohlc.xts$vsma)[[1]], format = 'f', digits = 0, big.mark = ',')}</span>"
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
                    "<b>True Relative Volume (v. {input$market})</b>&nbsp;",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #0000FF'>EMA({input$trv_fast_n}): {formatC(last(ohlc.xts$trv_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>EMA({input$trv_slow_n}): {formatC(last(ohlc.xts$trv_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
                    "<b>True Relative Strength (v. {input$market})</b>&nbsp;",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #0000FF'>EMA({input$trs_fast_n}): {formatC(last(ohlc.xts$trs_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>EMA({input$trs_slow_n}): {formatC(last(ohlc.xts$trs_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
              "{input$frequency}"
            ),
            chartOptions = list(
              rangeSelector.enabled = FALSE
            )
          ) %>%
          hc_xAxis(dateTimeLabelFormats = time_scale, type = "datetime")

      })
      
    }
  )
}

##----shiny-app-----------------------------------------------------------------
shinyApp(ui = ui, server = server)
