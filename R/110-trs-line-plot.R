#' @title True Relative Strength Line Plot
#' @description Plot a line chart for TRS for all symbols in a wachtlist 
#'   against a market symbol.

##----libraries-----------------------------------------------------------------
library(tidyquant)

##----data----------------------------------------------------------------------

# Get datasets only of the watchlist being called and `params$market`. Ignore 
# params$stock and params$sector which will be picked up if it is within the 
# watchlist.
df <- ohlc[c(params$market, watchlist$instrument.symbol)]

df <- map(.x = df, .f = ~ as_tibble(fortify.zoo(.x, names = "datetime")))

df <- map2_df(
  .x = df[watchlist$instrument.symbol], 
  .y = watchlist$instrument.symbol, 
  .f = ~ mutate(.x, symbol = .y)
)

##----plot----------------------------------------------------------------------
df %>% 
  # Remove all NA's. This could potentially create an issue with missing data 
  # but I think this is going to be rare. Question will be would I even notice 
  # it and, if so, would I realize this is where the problem begins???
  na.omit() %>% 
  group_by(symbol) %>% 
  arrange(symbol, datetime) %>% 
  tq_mutate(
    select = trs, 
    mutate_fun = EMA, 
    n = params$trs_fast_n, 
    col_rename = "trs_f"
  ) %>%
  tq_mutate(
    select = trs, 
    mutate_fun = EMA, 
    n = params$trs_slow_n, 
    col_rename = "trs_s"
  ) %>%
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
    title = "True Relative Strength", 
    subtitle = subtitle, 
    caption = "Tim Trice (https://timtrice.substack.com/)",
    x = "Date", 
    y = "TRS"
  ) + 
  theme_bw()

# Test code for plotting intraday data. Explore further.
# test <- df
# 
# test$date_time_fct <- factor(format(test$date_time, format = "%F\n%T %Z"))
# test$date_time_fct <- forcats::fct_reorder(test$date_time_fct, test$date_time)
# 
# test %>% 
#   group_by(symbol) %>% 
#   arrange(symbol, date_time) %>% 
#   select(date_time, date_time_fct, symbol, trs_f, trs_s) %>% 
#   slice_tail(n = 78L) %>% 
#   pivot_longer(
#     cols = c(trs_f, trs_s), 
#     names_to = "key", 
#     values_to = "value"
#   ) %>% 
#   ggplot(aes(x = date_time_fct, y = value, group = key, color = key)) + 
#   geom_line() + 
#   geom_hline(yintercept = 0, color = "black") + 
#   facet_grid(rows = vars(symbol), scales = "free") + 
#   scale_color_manual(guide = "none", values = c("#0000FF", "#FF0000")) +
#   scale_x_discrete(breaks = mybreaks) + 
#   labs(
#     title = "True Relative Strength", 
#     subtitle = glue(
#       "{format(last_observation, format = '%F %T %Z')} ({params$frequency})"
#     ),
#     caption = "Tim Trice (https://timtrice.substack.com/)", 
#     x = "Date", 
#     y = "TRS"
#   ) + 
#   theme_bw() + 
#   theme(
#     # axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5), 
#     legend.position = "none"
#   )
