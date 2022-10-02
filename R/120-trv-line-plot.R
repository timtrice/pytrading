#' @title True Relative Volume Line Plot
#' @description Plot a line chart for TRS for all symbols in a wachtlist again 
#'   a market symbol.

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
    select = trv, 
    mutate_fun = EMA, 
    n = params$trv_fast_n, 
    col_rename = "trv_f"
  ) %>%
  tq_mutate(
    select = trv, 
    mutate_fun = EMA, 
    n = params$trv_slow_n, 
    col_rename = "trv_s"
  ) %>%
  select(datetime, symbol, trv_f, trv_s) %>% 
  slice_tail(n = 78L) %>% 
  pivot_longer(
    cols = c(trv_f, trv_s), 
    names_to = "key", 
    values_to = "value"
  ) %>% 
  ggplot(aes(x = datetime, y = value, group = key, color = key)) + 
  geom_line() + 
  geom_hline(yintercept = 0, color = "black") + 
  facet_grid(rows = vars(symbol), scales = "free") + 
  scale_color_manual(guide = "none", values = c("#0000FF", "#FF0000")) +
  labs(
    title = "True Relative Volume", 
    subtitle = subtitle, 
    caption = "Tim Trice (https://timtrice.substack.com/)",
    x = "Date", 
    y = "TRV"
  ) + 
  theme_bw()
