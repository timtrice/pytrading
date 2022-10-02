#' @title True Relative Volume
#' @description Given a watchlist name, identify the stocks with the heaviest 
#'   and lighest volume.

##----data----------------------------------------------------------------------

# Get datasets only of the watchlist being called and `params$market`. Ignore 
# params$stock and params$sector which will be picked up if it is within the 
# watchlist.
df <- ohlc[c(params$market, watchlist$instrument.symbol)]

# Get last row of each dataset to obtain `tvc` values
last_tvc <- map_df(.x = df, .f = ~last(.x)$tvc[[1]])

# Filter on top 10 and bottom 10 symbols if list is large enough
if (nrow(last_tvc) > 20) 
  last_tvc <- rbind(
    slice_max(last_tvc, order_by = tvc, n = 10L), 
    slice_min(last_tvc, order_by = tvc, n = 10L)
  )

# Pivot longer
last_tvc <- pivot_longer(
  last_tvc, 
  cols = everything(), 
  names_to = "symbol", 
  values_to = "tvc"
)

# Calculate each symbol against each other.
df_trv <- lapply(last_tvc$tvc, FUN = function(.x, .y) {.x - .y}, last_tvc$tvc)

# Bind into dataframe
df_trv <- do.call(rbind.data.frame, df_trv)

# Rename
names(df_trv) <- last_tvc$symbol

# Add symbols
df_trv <- mutate(df_trv, symbol = last_tvc$symbol)

# Pivot longer
df_trv <- pivot_longer(
  df_trv, 
  cols = -symbol, 
  names_to = "symbol2", 
  values_to = "trv"
)

##----plots---------------------------------------------------------------------
df_trv %>% 
  ggplot(aes(x = symbol, y = symbol2, fill = trv)) + 
  geom_tile() + 
  geom_text(aes(label = round(trv, digits = 2))) + 
  scale_fill_gradientn(
    colors = c("darkred", "white", "darkgreen"), values = c(0, 0.5, 1)
  ) + 
  labs(
    title = "True Relative Volume", 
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
