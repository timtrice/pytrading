##----params--------------------------------------------------------------------
params <- list(
  "watchlist" = "ETFs", 
  "symbols" = NA_character_, 
  "market" = "SPY", 
  "frequency" = "D1",
  "start_datetime" = Sys.Date() - lubridate::years(1),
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

##----libraries-----------------------------------------------------------------
library(dplyr)
library(ggplot2)
library(ggrepel)
library(glue)
library(highcharter)
library(reticulate)
library(purrr)
library(tibble)
library(tidyr)

##----functions-----------------------------------------------------------------
source(here::here("./R/functions.R"))

##----data----------------------------------------------------------------------
# Load all watchlists
source_python(here::here("./py/get_watchlists.py"))

# Extract symbols from watchlist in question
params$symbols <- 
  watchlists$instrument.symbol[watchlists$name == params$watchlist]

# Get instruments
py$args <- r_to_py(params)

source_python(here::here("./py/get_instruments.py"))

# Get OHLCV data
source_python(here::here("./py/get_ohlc.py"))

# Get last row of each symbol
last_row <- 
  ohlc %>% 
  group_by(symbol) %>% 
  slice_tail(n = 1L)

df_tpc <- build_matrix(last_row, "tpc")

df_tvc <- build_matrix(last_row, "tvc")

last_observation <- max(ohlc$datetime)

# Format a subttitle for all plots showing the date (if weekly or daily) and 
# time (if intraday) along with the frequency.
if (!(params$frequency %in% c("W1", "D1"))) {
  subtitle <- glue(
    "{format(last_observation, format = '%F %T %Z', tz = 'America/New_York')}", 
    " ", 
    "({params$frequency})"
  )
} else {
  subtitle <- glue(
    "{format(last_observation, format = '%F')} ({params$frequency})"
  )
}

##----trs-line------------------------------------------------------------------
ohlc %>%
  filter(symbol != params$market) %>%
  group_by(symbol) %>% 
  select(symbol, datetime, trs_f, trs_s) %>% 
  slice_tail(n = 156L) %>%
  pivot_longer(
    cols = c(trs_f, trs_s),
    names_to = "key",
    values_to = "value"
  ) %>%
  ggplot(aes(x = datetime, y = value, group = key, color = key)) + 
  geom_line() + 
  geom_hline(yintercept = 0, color = "black") +
  facet_grid(rows = vars(symbol), scales = "free") + 
  scale_color_manual(
    guide = "none", 
    values = c("#0000FF", "#FF0000")
  ) +
  scale_x_datetime(expand = c(0, 0)) +
  labs(
    title = glue(
      "True Relative Strength vs {params$market} - {params$watchlist}"
    ), 
    subtitle = subtitle, 
    caption = "Tim Trice (https://timtrice.substack.com/)",
    x = "Date", 
    y = "True Relative Strength"
  ) + 
  theme_bw()

##----trs-line-highchart--------------------------------------------------------
# df_trs <- 
#   ohlc %>%
#   filter(symbol != params$market)
# 
# df_trs <- split(df_trs, f = df_trs$symbol)
# 
# df_trs_names <- map_chr(df_trs, ~ .x$symbol[1])
# 
# names(df_trs) <- df_trs_names
# 
# df_trs <- map(.x = df_trs, 
#             .f = ~ xts::xts(
#               x = .x[, -c(1:2)], 
#               order.by = as.POSIXct(.x$datetime), 
#               tz = "America/New_York"
#             ))
# 
# highchart(type = "stock", theme = hc_theme_elementary()) %>%
#   hc_add_yAxis(title = list(text = "XLB"),
#                relative = 1,
#                labels = list(
#                  align = "left",
#                  format = "${value}"
#                ), 
#                plotLines = list(
#                  list(
#                    color = "#000000", 
#                    dashStyle = "Dot", 
#                    value = 0
#                  )
#                )) %>%
#   hc_add_series(data = df_trs$XLB$trs_f, 
#                 type = "line", 
#                 color = "#0000FF", 
#                 yAxis = 0) %>% 
#   hc_add_series(data = df_trs$XLB$trs_s, 
#                 type = "line", 
#                 color = "#FF0000", 
#                 yAxis = 0) %>% 
#   hc_add_yAxis(title = list(text = "XLC"),
#                relative = 1,
#                labels = list(
#                  align = "left",
#                  format = "${value}"
#                )) %>%
#   hc_add_series(data = df_trs$XLC$trs_f, 
#                 type = "line", 
#                 color = "#0000FF", 
#                 yAxis = 1) %>% 
#   hc_add_series(data = df_trs$XLC$trs_s, 
#                 type = "line", 
#                 color = "#FF0000", 
#                 yAxis = 1) %>% 
#   hc_add_yAxis(title = list(text = "XLE"),
#                relative = 1,
#                labels = list(
#                  align = "left",
#                  format = "${value}"
#                )) %>%
#   hc_add_series(data = df_trs$XLE$trs_f, 
#                 type = "line", 
#                 color = "#0000FF", 
#                 yAxis = 2) %>% 
#   hc_add_series(data = df_trs$XLE$trs_s, 
#                 type = "line", 
#                 color = "#FF0000", 
#                 yAxis = 2) %>% 
#   hc_add_yAxis(title = list(text = "XLF"),
#                relative = 1,
#                labels = list(
#                  align = "left",
#                  format = "${value}"
#                )) %>%
#   hc_add_series(data = df_trs$XLF$trs_f, 
#                 type = "line", 
#                 color = "#0000FF", 
#                 yAxis = 3) %>% 
#   hc_add_series(data = df_trs$XLF$trs_s, 
#                 type = "line", 
#                 color = "#FF0000", 
#                 yAxis = 3) %>% 
#   hc_add_yAxis(title = list(text = "XLI"),
#                relative = 1,
#                labels = list(
#                  align = "left",
#                  format = "${value}"
#                )) %>%
#   hc_add_series(data = df_trs$XLI$trs_f, 
#                 type = "line", 
#                 color = "#0000FF", 
#                 yAxis = 4) %>% 
#   hc_add_series(data = df_trs$XLI$trs_s, 
#                 type = "line", 
#                 color = "#FF0000", 
#                 yAxis = 4) %>% 
#   hc_add_yAxis(title = list(text = "XLK"),
#                relative = 1,
#                labels = list(
#                  align = "left",
#                  format = "${value}"
#                )) %>%
#   hc_add_series(data = df_trs$XLK$trs_f, 
#                 type = "line", 
#                 color = "#0000FF", 
#                 yAxis = 5) %>% 
#   hc_add_series(data = df_trs$XLK$trs_s, 
#                 type = "line", 
#                 color = "#FF0000", 
#                 yAxis = 5) %>% 
#   hc_add_yAxis(title = list(text = "XLP"),
#                relative = 1,
#                labels = list(
#                  align = "left",
#                  format = "${value}"
#                )) %>%
#   hc_add_series(data = df_trs$XLP$trs_f, 
#                 type = "line", 
#                 color = "#0000FF", 
#                 yAxis = 6) %>% 
#   hc_add_series(data = df_trs$XLP$trs_s, 
#                 type = "line", 
#                 color = "#FF0000", 
#                 yAxis = 6) %>% 
#   hc_add_yAxis(title = list(text = "XLRE"),
#                relative = 1,
#                labels = list(
#                  align = "left",
#                  format = "${value}"
#                )) %>%
#   hc_add_series(data = df_trs$XLRE$trs_f, 
#                 type = "line", 
#                 color = "#0000FF", 
#                 yAxis = 7) %>% 
#   hc_add_series(data = df_trs$XLRE$trs_s, 
#                 type = "line", 
#                 color = "#FF0000", 
#                 yAxis = 7) %>% 
#   hc_add_yAxis(title = list(text = "XLU"),
#                relative = 1,
#                labels = list(
#                  align = "left",
#                  format = "${value}"
#                )) %>%
#   hc_add_series(data = df_trs$XLU$trs_f, 
#                 type = "line", 
#                 color = "#0000FF", 
#                 yAxis = 8) %>% 
#   hc_add_series(data = df_trs$XLU$trs_s, 
#                 type = "line", 
#                 color = "#FF0000", 
#                 yAxis = 8) %>% 
#   hc_add_yAxis(title = list(text = "XLV"),
#                relative = 1,
#                labels = list(
#                  align = "left",
#                  format = "${value}"
#                )) %>%
#   hc_add_series(data = df_trs$XLV$trs_f, 
#                 type = "line", 
#                 color = "#0000FF", 
#                 yAxis = 9) %>% 
#   hc_add_series(data = df_trs$XLV$trs_s, 
#                 type = "line", 
#                 color = "#FF0000", 
#                 yAxis = 9) %>% 
#   hc_add_yAxis(title = list(text = "XLY"),
#                relative = 1,
#                labels = list(
#                  align = "left",
#                  format = "${value}"
#                )) %>%
#   hc_add_series(data = df_trs$XLY$trs_f, 
#                 type = "line", 
#                 color = "#0000FF", 
#                 yAxis = 10) %>% 
#   hc_add_series(data = df_trs$XLY$trs_s, 
#                 type = "line", 
#                 color = "#FF0000", 
#                 yAxis = 10)
