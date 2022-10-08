##----libraries-----------------------------------------------------------------
library(dplyr)
library(ggplot2)
library(glue)
library(highcharter)
library(jsonlite)
library(purrr)
library(reticulate)
library(shiny)
library(tidyquant)
library(tidyr)

##----functions-----------------------------------------------------------------
source(here::here("./R/functions.R"))

##----tda-api-------------------------------------------------------------------
dotenv <- import("dotenv")
os <- import("os")
tda <- import("tda")

dotenv$load_dotenv()

API_KEY <- os$environ$get("API_KEY")
REDIRECT_URI <- os$environ$get("REDIRECT_URI")
TOKEN_PATH <- '/home/timtrice/Projects/trading/token.json'

client <- tda$auth$easy_client(API_KEY, REDIRECT_URI, TOKEN_PATH)

##----watchlists----------------------------------------------------------------
r <- client$get_watchlists_for_single_account(os$environ$get("TDA_IND_ACCOUNT"))

if (r$status_code != 200)
  stop(r$reason_phrase, call. = FALSE)

watchlists <- tibble(content = parse_json(r$content))

watchlists <- unnest_wider(watchlists, content)

watchlists <- unnest_longer(watchlists, watchlistItems)

watchlists <- hoist(watchlists, watchlistItems, instrument = "instrument")

watchlists <- unnest_wider(watchlists, instrument)

watchlists <- arrange(watchlists, name, symbol)

# Create placeholder for the `df` object
df <- list()

##----ui------------------------------------------------------------------------
ui <- fluidPage(
  
  # Application title
  titlePanel("Market Analysis"),
  
  # Sidebar with a slider input for number of bins
  sidebarLayout(
    sidebarPanel(
      selectInput(
        "watchlist", 
        label = h3("Watchlist"), 
        choices = unique(watchlists$name), 
        selected = "Example"
      ), 
      selectInput(
        "symbol",
        label = "Symbol",
        choices =  watchlists$symbol[watchlists$name == "Example"], 
        selected = 1
      ),
      selectInput(
        "market",
        label = "Market",
        choices = c("SPY", watchlists$symbol[watchlists$name == "Example"]), 
        selected = 1
      ),
      selectInput(
        "frequency", 
        label = "Frequency", 
        choices = c("W1", "D1", "M30", "M15", "M10", "M5", "M1"), 
        selected = "D1"
      ), 
      numericInput("ema_fast_n", "Fast EMA:", value = 9L, min = 1L, max = 49L),
      numericInput("ema_slow_n", "Slow EMA:", value = 21L, min = 2L, max = 50L),
      numericInput("vsma_n", "VSMA:", value = 10L, min = 2L, max = 50L),
      numericInput("trs_fast_n", "Fast TRS:", value = 9L, min = 1L, max = 49L),
      numericInput("trs_slow_n", "Slow TRS:", value = 21L, min = 2L, max = 50L),
      numericInput("trv_fast_n", "Fast TRV:", value = 9L, min = 1L, max = 49L),
      numericInput("trv_slow_n", "Slow TRV:", value = 21L, min = 2L, max = 50L),
      dateInput("start_date", "Start Date", value = "1970-01-01"), 
      dateInput("end_date", "End Date", value = Sys.Date()), 
      actionButton("update", "Update"),
      fluid = FALSE, 
      width = 3
    ),
    mainPanel(
      tabsetPanel(
        type = "tabs", 
        tabPanel(
          "TRS Matrix", 
          fluidRow(
            width = 12, 
            plotOutput("trs_matrix", height = "500px")
          ),
          fluidRow(
            column(
              width = 6, 
              h4("Ascending Relative Strength"), 
              tableOutput("ascending_relative_strength")
            ), 
            column(
              width = 6, 
              h4("Descending Relative Strength"), 
              tableOutput("descending_relative_strength")
            )
          )
        ), 
        tabPanel(
          "TRV Matrix", 
          fluidRow(
            width = 12, 
            plotOutput("trv_matrix", height = "500px")
          ),
          fluidRow(
            column(
              width = 6, 
              h4("Ascending Relative Volume"),
              tableOutput("ascending_relative_volume") 
            ), 
            column(
              width = 6, 
              h4("Descending Relative Volume"), 
              tableOutput("descending_relative_volume")
            )
          )
        ), 
        tabPanel("TRS v TRV", highchartOutput("rs_scatterplot", height = "500px")), 
        tabPanel("Chart", highchartOutput("highstocks", height = "1000px")) 
      )
    )

  )
)

##----server--------------------------------------------------------------------
server <- function(input, output, session) {
  
  ##----input-watchlist---------------------------------------------------------
  observeEvent(
    eventExpr = input$watchlist, 
    handlerExpr = {
      
      updateSelectInput(
        session,
        "symbol",
        label = "Symbol",
        choices = watchlists$symbol[watchlists$name == input$watchlist],
        selected = 1
      ) 
      
      updateSelectInput(
        session,
        "market",
        label = "Market",
        choices = c("SPY", watchlists$symbol[watchlists$name == input$watchlist]),
        selected = 1
      )
      
    }
  )
  
  ##----input-symbol------------------------------------------------------------
  observeEvent(
    eventExpr = input$symbol, 
    handlerExpr = {
      
      ##---- * highstocks----------------------------------------------------------
      output$highstocks <- renderHighchart2({
        
        if (!(input$symbol %in% names(df$ohlc)))
          stop(glue("{input$symbol} is not in OHLC dataset."), call. = FALSE)
        
        ohlc <- df$ohlc[c(input$market, input$symbol)]
        
        # Calculate TRS against `input$market`
        ohlc <- map_at(
          .x = ohlc, 
          .at = vars(-{input$market}), 
          .f = ~ trs(
            x = .x, 
            y = ohlc[[input$market]], 
            trs_fast_n = input$trs_fast_n, 
            trs_slow_n = input$trs_slow_n
          )
        )
        
        # Calculate TRV against `input$market`
        ohlc <- map_at(
          .x = ohlc, 
          .at = vars(-{input$market}), 
          .f = ~ trv(
            x = .x, 
            y = ohlc[[input$market]], 
            trv_fast_n = input$trv_fast_n, 
            trv_slow_n = input$trv_slow_n
          )
        )
        
        # Extract symbol OHLC
        ohlc <-ohlc[[input$symbol]]
        
        # If stock is "SPY" then we can't calculate TRS or TRV. Instead, just take the 
        # EMAs for both `tpc` and `tvc` and plot them.
        if (input$symbol == "SPY") {
          
          ohlc <- tq_mutate(ohlc, select = tpc, mutate_fun = EMA, n = input$trs_fast_n, col_rename = "trs_f")
          
          ohlc <- tq_mutate(ohlc, select = tpc, mutate_fun = EMA, n = input$trs_slow_n, col_rename = "trs_s")
          
          ohlc <- tq_mutate(ohlc, select = tvc, mutate_fun = EMA, n = input$trv_fast_n, col_rename = "trv_f")
          
          ohlc <- tq_mutate(ohlc, select = tvc, mutate_fun = EMA, n = input$trv_slow_n, col_rename = "trv_s")
          
        } else {
          
          ohlc <- tq_mutate(ohlc, select = trs, mutate_fun = EMA, n = input$trs_fast_n, col_rename = "trs_f")
          
          ohlc <- tq_mutate(ohlc, select = trs, mutate_fun = EMA, n = input$trs_slow_n, col_rename = "trs_s")
          
          ohlc <- tq_mutate(ohlc, select = trv, mutate_fun = EMA, n = input$trv_fast_n, col_rename = "trv_f")
          
          ohlc <- tq_mutate(ohlc, select = trv, mutate_fun = EMA, n = input$trv_slow_n, col_rename = "trv_s")
          
        }
        
        # Filter on dates
        ohlc <- filter(ohlc, datetime >= input$start_date & datetime <= input$end_date)
        
        # Get date and time of last observation. SPY should always be in the dataset so 
        # we'll look there.
        last_observation <- max(ohlc$datetime)
        
        # Format a subttitle for all plots showing the date (if weekly or daily) and 
        # time (if intraday) along with the frequency.
        if (!(input$frequency %in% c("W1", "D1"))) {
          caption <- glue(
            "{format(last_observation, format = '%F %T %Z')} ({input$frequency})"
          )
        } else {
          caption <- glue(
            "{format(last_observation, format = '%F')} ({input$frequency})"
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
        
        ##----stock-chart-------------------------------------------------------
        highchart(type = "stock", theme = hc_theme_elementary()) %>% 
          hc_navigator(enabled = FALSE) %>%
          hc_rangeSelector(enabled = FALSE) %>%
          hc_scrollbar(enabled = FALSE) %>%
          hc_title(text = input$symbol, align = "left") %>%
          hc_subtitle(
            text = glue(
              "{df$details[df$details$symbol == {input$symbol},]$description}", 
              " - ", 
              "{df$details[df$details$symbol == {input$symbol},]$exchange}" 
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
            name = input$symbol, 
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
                    "<b>{input$symbol} ({input$frequency})</b>&nbsp;",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #0000FF'>EMA({input$ema_fast_n}): ${formatC(last(ohlc$ema_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>EMA({input$ema_slow_n}): ${formatC(last(ohlc$ema_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
                    "<span style='color: #FF0000'>VSMA({input$vsma_n}): {formatC(last(ohlc$vsma)[[1]], format = 'f', digits = 0, big.mark = ',')}</span>"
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
                    "<span style='color: #0000FF'>EMA({input$trv_fast_n}): {formatC(last(ohlc$trv_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>EMA({input$trv_slow_n}): {formatC(last(ohlc$trv_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
                    "<span style='color: #0000FF'>EMA({input$trs_fast_n}): {formatC(last(ohlc$trs_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>EMA({input$trs_slow_n}): {formatC(last(ohlc$trs_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
              "{input$symbol}", 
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
  
  ##----update------------------------------------------------------------------
  observeEvent(
    eventExpr = input$update, 
    handlerExpr = {
      
      py_run_string(paste0("watchlist = '", input$watchlist, "'"))
      
      py_run_string(paste0("frequency = '", input$frequency, "'"))
      
      source_python(here::here("./py/main.py"))
      
      # Run through each symbol's OHLC and convert to R object. As-is, these are 
      # pandas data.frame objects which will throw issues when using dplyr.
      df$ohlc <- purrr::map(.x = df$ohlc, .f = py_to_r)

      # Update the global `df` object      
      df <<- df
      
      # Create `df_tpc` that will be used to calculate the strength of each 
      # symbol versus the others.
      
      # First, need to get the last row based on the end_date value.
      df_tpc <- map_df(df$ohlc, ~ filter(.x, datetime <= input$end_date))
      
      # Now have a binded dataframe of all OHLC objects. Group by `symbol`
      df_tpc <- group_by(df_tpc, symbol)
      
      # Grab last line of each symbol
      df_tpc <- slice_tail(df_tpc, n = 1L)
      
      # Calculate `tpc` of each symbol against each other. Assign to new temporary 
      # object as we're going to be referencing `df_tpc` later. 
      df_tpc_matrix <- lapply(df_tpc$tpc, FUN = function(.x, .y) {.x - .y}, df_tpc$tpc)
      
      # Bind results into dataframe
      df_tpc_matrix <- do.call(rbind.data.frame, df_tpc_matrix)
      
      # Rename
      names(df_tpc_matrix) <- df_tpc$symbol
      
      # Add `symbol` to new dataframe
      df_tpc_matrix <- mutate(df_tpc_matrix, symbol = df_tpc$symbol)
      
      # Pivot longer for plotting
      df_tpc_matrix <- pivot_longer(
        df_tpc_matrix, 
        cols = -symbol, 
        names_to = "symbol2", 
        values_to = "trs"
      )
      
      # Create `df_tvc` that will be used to calculate the strength of each 
      # symbol versus the others.
      
      # First, need to get the last row based on the end_date value.
      df_tvc <- map_df(df$ohlc, ~ filter(.x, datetime <= input$end_date))
      
      # Now have a binded dataframe of all OHLC objects. Group by `symbol`
      df_tvc <- group_by(df_tvc, symbol)
      
      # Grab last line of each symbol
      df_tvc <- slice_tail(df_tvc, n = 1L)
      
      # Calculate `tvc` of each symbol against each other. Assign to new temporary 
      # object as we're going to be referencing `df_tvc` later. 
      df_tvc_matrix <- lapply(df_tvc$tvc, FUN = function(.x, .y) {.x - .y}, df_tvc$tvc)
      
      # Bind results into dataframe
      df_tvc_matrix <- do.call(rbind.data.frame, df_tvc_matrix)
      
      # Rename
      names(df_tvc_matrix) <- df_tvc$symbol
      
      # Add `symbol` to new dataframe
      df_tvc_matrix <- mutate(df_tvc_matrix, symbol = df_tvc$symbol)
      
      # Pivot longer for plotting
      df_tvc_matrix <- pivot_longer(
        df_tvc_matrix, 
        cols = -symbol, 
        names_to = "symbol2", 
        values_to = "trv"
      )
      
      # Format a subttitle for all plots showing the date (if weekly or daily) and 
      # time (if intraday) along with the frequency.
      if (!(input$frequency %in% c("W1", "D1"))) {
        caption <- glue(
          "{format(max(df_tpc$datetime), format = '%F %T %Z')} ({input$frequency})"
        )
      } else {
        caption <- glue(
          "{format(max(df_tpc$datetime), format = '%F')} ({input$frequency})"
        )
      }

      ##----trs-matrix----------------------------------------------------------
      output$trs_matrix <- renderPlot({

        df_tpc_matrix %>% 
          ggplot(aes(x = symbol, y = symbol2, fill = trs)) + 
          geom_tile() + 
          geom_text(aes(label = round(trs, digits = 2))) + 
          scale_fill_gradientn(
            colors = c("darkred", "white", "darkgreen"), 
            values = c(0, 0.5, 1)
          ) + 
          labs(
            title = glue("True Relative Strength - {input$watchlist}"), 
            subtitle = caption, 
            caption = "Tim Trice (https://timtrice.substack.com/",
            x = "", 
            y = ""
          ) + 
          theme_bw() + 
          theme(
            axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), 
            legend.position = "none"
          )
        
      })

      output$ascending_relative_strength <- renderTable({

        # List symbols in order of relative strength
        df_tpc %>% 
          arrange(desc(tpc)) %>% 
          select(symbol, tpc)

      })
      
      output$descending_relative_strength <- renderTable({

        # List symbols in order of relative weakness
        df_tpc %>% 
          arrange(tpc) %>% 
          select(symbol, tpc)
        
      })
      
      ##----trv-matrix----------------------------------------------------------
      output$trv_matrix <- renderPlot({

        df_tvc_matrix %>% 
          ggplot(aes(x = symbol, y = symbol2, fill = trv)) + 
          geom_tile() + 
          geom_text(aes(label = round(trv, digits = 2))) + 
          scale_fill_gradientn(
            colors = c("darkred", "white", "darkgreen"), 
            values = c(0, 0.5, 1)
          ) + 
          labs(
            title = glue("True Relative Volume - {input$watchlist}"), 
            subtitle = caption, 
            caption = "Tim Trice (https://timtrice.substack.com/",
            x = "", 
            y = ""
          ) + 
          theme_bw() + 
          theme(
            axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), 
            legend.position = "none"
          )
        
      })
      
      output$ascending_relative_volume <- renderTable({

        # List symbols in order of relative weakness
        df_tvc %>% 
          arrange(desc(tvc)) %>% 
          select(symbol, tvc)
        
      })
      
      output$descending_relative_volume <- renderTable({

        # List symbols in order of relative weakness
        df_tvc %>% 
          arrange(tvc) %>% 
          select(symbol, tvc)
        
      })

      ##----rs-scatterplot------------------------------------------------------
      output$rs_scatterplot <- renderHighchart2({
        df_tpc %>%
          hchart("scatter", hcaes(x = tpc, y = tvc, group = symbol)) %>% 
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
          hc_title(text = glue("True Price vs True Volume - {input$watchlist}"), align = "left") %>%
          # hc_subtitle(
          #   text = subtitle, 
          #   align = "left"
          # ) %>%
          hc_caption(
            text = caption, 
            align = "right"
          ) %>%
          hc_credits(
            enabled = TRUE, 
            text = "https://timtrice.substack.com/", 
            href = "https://timtrice.substack.com/"
          ) %>% 
          hc_exporting(
            enabled = TRUE,
            scale = 1, 
            filename = glue(
              "{format(max(df_tpc$datetime), format = '%F-%H%M')}", 
              " - ", 
              "TPC-v-TVC", 
              " - ", 
              "{input$frequency}"
            ), 
            chartOptions = list(
              rangeSelector.enabled = FALSE
            )
          )
      })
      
      ##----highstocks----------------------------------------------------------
      output$highstocks <- renderHighchart2({
        
        if (!(input$symbol %in% names(df$ohlc)))
          stop(glue("{input$symbol} is not in OHLC dataset."), call. = FALSE)
        
        ohlc <- df$ohlc[c(input$market, input$symbol)]
        
        # Calculate TRS against `input$market`
        ohlc <- map_at(
          .x = ohlc, 
          .at = vars(-{input$market}), 
          .f = ~ trs(
            x = .x, 
            y = ohlc[[input$market]], 
            trs_fast_n = input$trs_fast_n, 
            trs_slow_n = input$trs_slow_n
          )
        )
        
        # Calculate TRV against `input$market`
        ohlc <- map_at(
          .x = ohlc, 
          .at = vars(-{input$market}), 
          .f = ~ trv(
            x = .x, 
            y = ohlc[[input$market]], 
            trv_fast_n = input$trv_fast_n, 
            trv_slow_n = input$trv_slow_n
          )
        )
        
        # Extract symbol OHLC
        ohlc <-ohlc[[input$symbol]]
        
        # If stock is "SPY" then we can't calculate TRS or TRV. Instead, just take the 
        # EMAs for both `tpc` and `tvc` and plot them.
        if (input$symbol == "SPY") {
          
          ohlc <- tq_mutate(ohlc, select = tpc, mutate_fun = EMA, n = input$trs_fast_n, col_rename = "trs_f")
          
          ohlc <- tq_mutate(ohlc, select = tpc, mutate_fun = EMA, n = input$trs_slow_n, col_rename = "trs_s")
          
          ohlc <- tq_mutate(ohlc, select = tvc, mutate_fun = EMA, n = input$trv_fast_n, col_rename = "trv_f")
          
          ohlc <- tq_mutate(ohlc, select = tvc, mutate_fun = EMA, n = input$trv_slow_n, col_rename = "trv_s")
          
        } else {
          
          ohlc <- tq_mutate(ohlc, select = trs, mutate_fun = EMA, n = input$trs_fast_n, col_rename = "trs_f")
          
          ohlc <- tq_mutate(ohlc, select = trs, mutate_fun = EMA, n = input$trs_slow_n, col_rename = "trs_s")
          
          ohlc <- tq_mutate(ohlc, select = trv, mutate_fun = EMA, n = input$trv_fast_n, col_rename = "trv_f")
          
          ohlc <- tq_mutate(ohlc, select = trv, mutate_fun = EMA, n = input$trv_slow_n, col_rename = "trv_s")
          
        }
        
        # Filter on dates
        ohlc <- filter(ohlc, datetime >= input$start_date & datetime <= input$end_date)
        
        # Get date and time of last observation. SPY should always be in the dataset so 
        # we'll look there.
        last_observation <- max(ohlc$datetime)
        
        # Format a subttitle for all plots showing the date (if weekly or daily) and 
        # time (if intraday) along with the frequency.
        if (!(input$frequency %in% c("W1", "D1"))) {
          caption <- glue(
            "{format(last_observation, format = '%F %T %Z')} ({input$frequency})"
          )
        } else {
          caption <- glue(
            "{format(last_observation, format = '%F')} ({input$frequency})"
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
        
        ##----stock-chart-------------------------------------------------------
        highchart(type = "stock", theme = hc_theme_elementary()) %>% 
          hc_navigator(enabled = FALSE) %>%
          hc_rangeSelector(enabled = FALSE) %>%
          hc_scrollbar(enabled = FALSE) %>%
          hc_title(text = input$symbol, align = "left") %>%
          hc_subtitle(
            text = glue(
              "{df$details[df$details$symbol == {input$symbol},]$description}", 
              " - ", 
              "{df$details[df$details$symbol == {input$symbol},]$exchange}" 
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
            name = input$symbol, 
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
                    "<b>{input$symbol} ({input$frequency})</b>&nbsp;",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #0000FF'>EMA({input$ema_fast_n}): ${formatC(last(ohlc$ema_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>EMA({input$ema_slow_n}): ${formatC(last(ohlc$ema_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
                    "<span style='color: #FF0000'>VSMA({input$vsma_n}): {formatC(last(ohlc$vsma)[[1]], format = 'f', digits = 0, big.mark = ',')}</span>"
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
                    "<span style='color: #0000FF'>EMA({input$trv_fast_n}): {formatC(last(ohlc$trv_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>EMA({input$trv_slow_n}): {formatC(last(ohlc$trv_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
                    "<span style='color: #0000FF'>EMA({input$trs_fast_n}): {formatC(last(ohlc$trs_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>EMA({input$trs_slow_n}): {formatC(last(ohlc$trs_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
              "{input$symbol}", 
              " - ", 
              "{input$frequency}"
            ), 
            chartOptions = list(
              rangeSelector.enabled = FALSE
            )
          ) %>% 
          hc_xAxis(dateTimeLabelFormats = time_scale, type = "datetime") 
        
      })
      
      showNotification("Data loaded.")
      
    }
  )
  
}

##----shiny-app-----------------------------------------------------------------
shinyApp(ui = ui, server = server)
