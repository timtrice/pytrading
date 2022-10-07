#' @title True Relative Strength Matrix
#' @description Given a watchlist name, identify the strongest and weakest 
#'   stocks within that watchlist for potential trade opportunities. 

##----libraries-----------------------------------------------------------------
library(dplyr)
library(highcharter)
library(ggplot2)
library(glue)
library(purrr)
library(tidyquant)
library(tidyr)

##----functions-----------------------------------------------------------------
source(here::here("./R/functions.R"))

##----data----------------------------------------------------------------------

ohlc <- df$ohlc

# Get date and time of last observation. SPY should always be in the dataset so 
# we'll look there.
last_observation <- max(ohlc$SPY$datetime)

# Format a subttitle for all plots showing the date (if weekly or daily) and 
# time (if intraday) along with the frequency.
if (!(params$frequency %in% c("W1", "D1"))) {
  subtitle <- glue(
    "{format(last_observation, format = '%F %T %Z')} ({params$freq})"
  )
} else {
  subtitle <- glue(
    "{format(last_observation, format = '%F')} ({params$freq})"
  )
}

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
ohlc <-bind_rows(ohlc)

# Filter on dates
ohlc <- filter(ohlc, datetime >= params$start_date & datetime <= params$end_date)

# Get date and time of last observation.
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

##----total-relative-strength---------------------------------------------------
df_trs <- symbols_tpc(ohlc)

##----total-relative-volume-----------------------------------------------------
df_trv <- symbols_tvc(ohlc)

##----trs-matrix----------------------------------------------------------------
df_trs %>% 
  ggplot(aes(x = symbol, y = symbol2, fill = trs)) + 
  geom_tile() + 
  geom_text(aes(label = round(trs, digits = 2))) + 
  scale_fill_gradientn(
    colors = c("darkred", "white", "darkgreen"), 
    values = c(0, 0.5, 1)
  ) + 
  labs(
    title = glue("True Relative Strength - {params$watchlist_name}"), 
    subtitle = subtitle, 
    caption = "Tim Trice (https://timtrice.substack.com/",
    x = "", 
    y = ""
  ) + 
  theme_bw() + 
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), 
    legend.position = "none"
  )

##----trs-line-plot-------------------------------------------------------------
ohlc %>% 
  # Remove all NA's. This could potentially create an issue with missing data 
  # but I think this is going to be rare. Question will be would I even notice 
  # it and, if so, would I realize this is where the problem begins???
  na.omit() %>% 
  group_by(symbol) %>% 
  arrange(symbol, datetime) %>% 
  select(datetime, symbol, trs_f, trs_s) %>%
  slice_tail(n = 78L) %>%
  pivot_longer(
    cols = c(trs_f, trs_s),
    names_to = "key",
    values_to = "value"
  ) %>%
  # {.}
  ggplot(aes(x = datetime, y = value, group = key, color = key)) + 
  geom_line() + 
  geom_hline(yintercept = 0, color = "black") + 
  facet_grid(rows = vars(symbol), scales = "free") + 
  scale_color_manual(guide = "none", values = c("#0000FF", "#FF0000")) +
  labs(
    title = glue("True Relative Strength - {params$watchlist}"), 
    subtitle = subtitle, 
    caption = "Tim Trice (https://timtrice.substack.com/)",
    x = "Date", 
    y = "TRS"
  ) + 
  theme_bw()

##----trs-ten-strongest---------------------------------------------------------
df_trs %>% 
  group_by(symbol) %>% 
  slice_max(trs) %>%
  ungroup() %>% 
  slice_max(trs, n = 10L) %>% 
  select(symbol, trs) %>% 
  kableExtra::kbl(
    caption = glue("Ten Strongest in {params$watchlist_name}"), 
    digits = 2, 
    col.names = c("Symbol", "Relative Strength"), 
  ) %>% 
  kableExtra::kable_paper("hover", full_width = FALSE)

##----trs-ten-weakest-----------------------------------------------------------
df_trs %>% 
  group_by(symbol) %>% 
  slice_min(trs) %>%
  ungroup() %>% 
  slice_min(trs, n = 10L) %>% 
  select(symbol, trs) %>% 
  kableExtra::kbl(
    caption = glue("Ten Weakest in {params$watchlist_name}"), 
    digits = 2, 
    col.names = c("Symbol", "Relative Strength"), 
  ) %>% 
  kableExtra::kable_paper("hover", full_width = FALSE)

##----trv-matrix----------------------------------------------------------------
df_trv %>% 
  ggplot(aes(x = symbol, y = symbol2, fill = trv)) + 
  geom_tile() + 
  geom_text(aes(label = round(trv, digits = 2))) + 
  scale_fill_gradientn(
    colors = c("darkred", "white", "darkgreen"), 
    values = c(0, 0.5, 1)
  ) + 
  labs(
    title = glue("True Relative Volume - {params$watchlist_name}"), 
    subtitle = subtitle, 
    caption = "Tim Trice (https://timtrice.substack.com/",
    x = "", 
    y = ""
  ) + 
  theme_bw() + 
  theme(
    axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), 
    legend.position = "none"
  )

##----trv-line-plot-------------------------------------------------------------
ohlc %>% 
  # Remove all NA's. This could potentially create an issue with missing data 
  # but I think this is going to be rare. Question will be would I even notice 
  # it and, if so, would I realize this is where the problem begins???
  na.omit() %>% 
  group_by(symbol) %>% 
  arrange(symbol, datetime) %>% 
  select(datetime, symbol, trv_f, trv_s) %>%
  slice_tail(n = 78L) %>%
  pivot_longer(
    cols = c(trv_f, trv_s),
    names_to = "key",
    values_to = "value"
  ) %>%
  # {.}
  ggplot(aes(x = datetime, y = value, group = key, color = key)) + 
  geom_line() + 
  geom_hline(yintercept = 0, color = "black") + 
  facet_grid(rows = vars(symbol), scales = "free") + 
  scale_color_manual(guide = "none", values = c("#0000FF", "#FF0000")) +
  labs(
    title = glue("True Relative Volume - {params$watchlist}"), 
    subtitle = subtitle, 
    caption = "Tim Trice (https://timtrice.substack.com/)",
    x = "Date", 
    y = "TRV"
  ) + 
  theme_bw()

##----trv-ten-strongest---------------------------------------------------------
df_trv %>% 
  group_by(symbol) %>% 
  slice_max(trv) %>%
  ungroup() %>% 
  slice_max(trv, n = 10L) %>% 
  select(symbol, trv) %>% 
  kableExtra::kbl(
    caption = glue("Ten Highest Volume in {params$watchlist_name}"), 
    digits = 2, 
    col.names = c("Symbol", "Relative Volume"), 
  ) %>% 
  kableExtra::kable_paper("hover", full_width = FALSE)

##----trv-ten-weakest-----------------------------------------------------------
df_trv %>% 
  group_by(symbol) %>% 
  slice_min(trv) %>%
  ungroup() %>% 
  slice_min(trv, n = 10L) %>% 
  select(symbol, trv) %>% 
  kableExtra::kbl(
    caption = glue("Ten Lowest Volume in {params$watchlist_name}"), 
    digits = 2, 
    col.names = c("Symbol", "Relative Volume"), 
  ) %>% 
  kableExtra::kable_paper("hover", full_width = FALSE)

##----scatterplot---------------------------------------------------------------
ohlc %>%
  group_by(symbol) %>% 
  slice_tail(n = 1L) %>% 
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
  hc_title(text = "True Price vs True Volume", align = "left") %>%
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
