##----libraries-----------------------------------------------------------------
library(glue)
library(highcharter)
library(jsonlite)
library(quantmod)
library(tidyverse)
library(reticulate)

##----functions-----------------------------------------------------------------
source(here::here("./R/functions.R"))

##----tda-api-auth--------------------------------------------------------------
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

r <- r$aclose()

watchlists <- unnest_wider(watchlists, content)

watchlists <- unnest_longer(watchlists, watchlistItems)

watchlists <- hoist(watchlists, watchlistItems, instrument = "instrument")

watchlists <- unnest_wider(watchlists, instrument)

watchlists <- arrange(watchlists, name, symbol)

##----ui------------------------------------------------------------------------
ui <- fluidPage(
  titlePanel(title = "Stocks"), 
  
  sidebarLayout(
    sidebarPanel(
      selectInput(
        inputId = "watchlist", 
        label = "Select Watchlist",
        choices = unique(watchlists$name), 
        selected = 1
      ),
      selectInput(
        inputId = "symbol",
        label = "Symbol",
        choices =  watchlists$symbol[watchlists$name == "ETFs"], 
        selected = 1
      ),
      selectInput(
        inputId = "market",
        label = "Market",
        choices =  c("SPY", watchlists$symbol[watchlists$name == "ETFs"]), 
        selected = 1
      ),
      selectInput(
        inputId = "frequency", 
        label = "Frequency", 
        choices = c("W1", "D1", "M30", "M15", "M10", "M5", "M1"), 
        selected = "D1"
      ),
      dateInput("start_date", "Start Date", value = "1970-01-01"), 
      dateInput("end_date", "End Date", value = Sys.Date()), 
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
      width = 3
    ), 
    mainPanel(
      tabsetPanel(
        type = "tabs", 
        tabPanel(
          "Quotes", 
          fluidRow(
            tableOutput(outputId = "quotes")
          )
        ), 
        tabPanel(
          "Relativity", 
          tabsetPanel(
            type = "tabs", 
            tabPanel(
              title = "Relative Strength", 
              fluidRow(
                width = 12, 
                plotOutput(
                  outputId = "rs_matrix", 
                  height = "500px"
                )
              ),
              fluidRow(
                column(
                  width = 6, 
                  h4("Ascending Relative Strength"), 
                  tableOutput(outputId = "ascending_rs")
                ), 
                column(
                  width = 6, 
                  h4("Descending Relative Strength"), 
                  tableOutput(outputId = "descending_rs")
                )
              ), 
              fluidRow(
                width = 12, 
                plotOutput(outputId = "trs_facet")
              )
            ), 
            tabPanel(
              title = "Relative Volume", 
              fluidRow(
                width = 12, 
                plotOutput(
                  outputId = "rv_matrix", 
                  height = "500px"
                )
              ),
              fluidRow(
                column(
                  width = 6, 
                  h4("Ascending Relative Volume"), 
                  tableOutput(outputId = "ascending_rv")
                ), 
                column(
                  width = 6, 
                  h4("Descending Relative Volume"), 
                  tableOutput(outputId = "descending_rv")
                )
              ), 
              fluidRow(
                width = 12, 
                plotOutput(outputId = "trv_facet")
              )
              
            ), 
            tabPanel(
              title = "RS v RV", 
              highchartOutput(outputId = "rs_scatterplot", height = "500px")
            ), 
            tabPanel(
              title = "Chart", 
              highchartOutput(outputId = "chart", height = "1000px")
            )
          )
        )
      )
    )
  )
)

##----server--------------------------------------------------------------------
server <- function(input, output, session) {
  
  observeEvent(
    eventExpr = input$watchlist, 
    handlerExpr = {
      
      updateSelectInput(
        session,
        "symbol",
        label = "Symbol",
        choices = unique(c("SPY", watchlists$symbol[watchlists$name == input$watchlist])),
        selected = 1
      ) 
      
      output$quotes <- renderTable(
        expr = {
          
          r <- client$get_quotes(unique(watchlists$symbol))
          
          if (r$status_code != 200)
            stop(r$reason_phrase, call. = FALSE)
          
          quotes <- tibble(content = parse_json(r$content))
          
          r <- r$aclose()
          
          quotes <- unnest_wider(quotes, content)
          
          quotes %>%
            filter(
              symbol %in% watchlists$symbol[watchlists$name == input$watchlist]
            ) %>%
            select(
              symbol, openPrice, highPrice, lowPrice, closePrice, mark,
              netChange, `52WkHigh`, `52WkLow`, shortable
            ) %>% 
            arrange(symbol)
        }
      )
      
    }
  )
  
  observeEvent(
    eventExpr = input$update, 
    handlerExpr = {
      
      showModal(modalDialog(
        title = "Please be patient!", 
        "Data is loading."
      ))
      
      symbols <- unique(c("SPY", watchlists$symbol[watchlists$name == input$watchlist]))
      
      ohlc <- map(
        .x = symbols, 
        .f = get_price_history, 
        frequency = input$frequency, 
        atr_n = input$atr_n, 
        vsma_n = input$vsma_n, 
        client
      )
      
      names(ohlc) <- symbols
      
      ##----rs-matrix----------------------------------------------------------
      # Create object for matrix
      m <- map_df(.x = ohlc, .f = xts::last, keep = TRUE)
      
      m <- add_column(m, symbol = symbols)
      
      # Calculate each symbol versus itself and the others
      m_tpc <- lapply(m$tpc, FUN = function(.x, .y) {.x - .y}, m$tpc)
      
      # Bind into dataframe
      m_tpc <- do.call(rbind.data.frame, m_tpc)
      
      # Rename
      names(m_tpc) <- symbols
      
      # Add `symbol` to new dataframe
      m_tpc <- mutate(m_tpc, symbol = symbols)
      
      # Pivot longer for plotting
      m_tpc <- pivot_longer(
        m_tpc, 
        cols = -symbol, 
        names_to = "symbol2", 
        values_to = "rs"
      )
      
      last_ob <- max(index(ohlc$SPY))
      
      # Format a subttitle for all plots showing the date (if weekly or daily) and 
      # time (if intraday) along with the frequency.
      if (!(input$frequency %in% c("W1", "D1"))) {
        caption <- glue(
          "{format(last_ob, format = '%F %T %Z')} ({input$frequency})"
        )
      } else {
        caption <- glue(
          "{format(last_ob, format = '%F')} ({input$frequency})"
        )
      }
      
      output$rs_matrix <- renderPlot({
        
        m_tpc %>% 
          ggplot(aes(x = symbol, y = symbol2, fill = rs)) + 
          geom_tile() + 
          geom_text(aes(label = round(rs, digits = 2))) + 
          scale_fill_gradientn(
            colors = c("darkred", "white", "darkgreen"), 
            values = c(0, 0.5, 1)
          ) + 
          labs(
            title = glue("Relative Strength - {input$watchlist}"), 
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
      
      output$ascending_rs <- renderTable({
        
        m %>% 
          arrange(desc(tpc)) %>% 
          select(symbol, tpc)
        
      })
      
      output$descending_rs <- renderTable({
        
        m %>% 
          arrange(tpc) %>% 
          select(symbol, tpc)
        
      })
      
      ##----rv-matrix----------------------------------------------------------
      # Calculate each symbol versus itself and the others
      m_tvc <- lapply(m$tvc, FUN = function(.x, .y) {.x - .y}, m$tvc)
      
      # Bind into dataframe
      m_tvc <- do.call(rbind.data.frame, m_tvc)
      
      # Rename
      names(m_tvc) <- symbols
      
      # Add `symbol` to new dataframe
      m_tvc <- mutate(m_tvc, symbol = symbols)
      
      # Pivot longer for plotting
      m_tvc <- pivot_longer(
        m_tvc, 
        cols = -symbol, 
        names_to = "symbol2", 
        values_to = "rv"
      )
      
      last_ob <- max(index(ohlc$SPY))
      
      # Format a subttitle for all plots showing the date (if weekly or daily) and 
      # time (if intraday) along with the frequency.
      if (!(input$frequency %in% c("W1", "D1"))) {
        caption <- glue(
          "{format(last_ob, format = '%F %T %Z')} ({input$frequency})"
        )
      } else {
        caption <- glue(
          "{format(last_ob, format = '%F')} ({input$frequency})"
        )
      }
      
      output$rv_matrix <- renderPlot({
        
        m_tvc %>% 
          ggplot(aes(x = symbol, y = symbol2, fill = rv)) + 
          geom_tile() + 
          geom_text(aes(label = round(rv, digits = 2))) + 
          scale_fill_gradientn(
            colors = c("darkred", "white", "darkgreen"), 
            values = c(0, 0.5, 1)
          ) + 
          labs(
            title = glue("Relative Volume - {input$watchlist}"), 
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
      
      output$ascending_rv <- renderTable({
        
        m %>% 
          arrange(desc(tvc)) %>% 
          select(symbol, tvc)
        
      })
      
      output$descending_rv <- renderTable({
        
        m %>% 
          arrange(tvc) %>% 
          select(symbol, tvc)
        
      })
      
      output$rs_scatterplot <- renderHighchart2({
        m %>%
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
              "{format(last_ob, format = '%F-%H%M')}", 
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
      
      output$chart <- renderHighchart({
        
        r <- client$search_instruments(
          symbols = input$symbol, 
          projection = client$Instrument$Projection$FUNDAMENTAL
        )
        
        if (r$status_code != 200)
          stop(r$reason_phrase, call. = FALSE)
        
        instrument <- tibble(content = parse_json(r$content))
        
        r <- r$aclose()
        
        instrument <- unnest_wider(instrument, content)
        
        df <- ohlc[[instrument$symbol]]
        
        # If stock is "SPY" then we can't calculate TRS or TRV. Instead, just take the 
        # EMAs for both `tpc` and `tvc` and plot them.
        if (input$symbol == "SPY") {
          
          df$trs_f <- EMA(x = df$tpc, n = input$trs_fast_n)
          
          df$trs_s <- EMA(x = df$tpc, n = input$trs_slow_n)
          
          df$trv_f <- EMA(x = df$tvc, n = input$trv_fast_n)
          
          df$trv_s <- EMA(x = df$tvc, n = input$trv_slow_n)
          
        } else {
          
          # Calculate TRS against `input$market`
          df <- merge.xts(df, ohlc[[input$market]]$tpc, all = c(TRUE, FALSE), fill = 0)
          
          df$trs <- df$tpc - df$tpc.1
          
          df$tpc.1 <- NULL
          
          df$trs_f <- EMA(x = df$trs, n = input$trs_fast_n)
          
          df$trs_s <- EMA(x = df$trs, n = input$trs_slow_n)
          
          # Calculate TRV against `input$market`
          df <- merge.xts(df, ohlc[[input$market]]$tvc, all = c(TRUE, FALSE), fill = 0)
          
          df$trv <- df$tvc - df$tvc.1
          
          df$tvc.1 <- NULL
          
          df$trv_f <- EMA(x = df$trv, n = input$trv_fast_n)
          
          df$trv_s <- EMA(x = df$trv, n = input$trv_slow_n)
          
        }
        
        # Add EMA to `close`
        df$ema_f <- EMA(x = Cl(df), n = input$ema_fast_n)
        
        df$ema_s <- EMA(x = Cl(df), n = input$ema_slow_n)
        
        # Format a subttitle for all plots showing the date (if weekly or daily) and 
        # time (if intraday) along with the frequency.
        if (!(input$frequency %in% c("W1", "D1"))) {
          caption <- glue(
            "{format(last(index(df)), format = '%F %T %Z')} ({input$frequency})"
          )
        } else {
          caption <- glue(
            "{format(last(index(df)), format = '%F')} ({input$frequency})"
          )
        }
        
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
        
        df <- tail(df, n = 156L)
        
        highchart(type = "stock", theme = hc_theme_elementary()) %>% 
          hc_navigator(enabled = FALSE) %>%
          hc_rangeSelector(enabled = FALSE) %>%
          hc_scrollbar(enabled = FALSE) %>%
          hc_title(text = input$symbol, align = "left") %>%
          hc_subtitle(
            text = glue(
              "{instrument$description}", 
              " - ", 
              "{instrument$exchange}" 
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
            df, 
            name = input$symbol, 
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
                    y = 20
                  ),
                  align = "left",
                  text = glue(
                    "<b>{input$symbol} ({input$frequency})</b>&nbsp;",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #0000FF'>EMA({input$ema_fast_n}): ${formatC(last(df$ema_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>EMA({input$ema_slow_n}): ${formatC(last(df$ema_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
                    "<span style='color: #FF0000'>VSMA({input$vsma_n}): {formatC(last(df$vsma)[[1]], format = 'f', digits = 0, big.mark = ',')}</span>"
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
                    "<span style='color: #0000FF'>EMA({input$trv_fast_n}): {formatC(last(df$trv_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>EMA({input$trv_slow_n}): {formatC(last(df$trv_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
                    "<span style='color: #0000FF'>EMA({input$trs_fast_n}): {formatC(last(df$trs_f)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>",
                    "&nbsp;&#9830;&nbsp;",
                    "<span style='color: #FF0000'>EMA({input$trs_slow_n}): {formatC(last(df$trs_s)[[1]], format = 'f', digits = 3, big.mark = ',')}</span>"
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
              "{format(last(index(df)), format = '%F-%H%M')}", 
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
      
      removeModal(session)
      
    }
  )
  
}

##----shiny---------------------------------------------------------------------
shinyApp(ui = ui, server = server)
