#' @title True Relative Strength Matrix
#' @description Given a watchlist name, identify the strongest and weakest 
#'   stocks within that watchlist for potential trade opportunities. 

##----libraries-----------------------------------------------------------------
library(ggplot2)

##----data----------------------------------------------------------------------

# Get datasets only of the watchlist being called and `params$market`. Ignore 
# params$stock and params$sector which will be picked up if it is within the 
# watchlist.
df <- ohlc[c(params$market, watchlist$instrument.symbol)]

# Get last row of each dataset to obtain `tpc` values
last_tpc <- map_df(.x = df, .f = ~last(.x)$tpc[[1]])

# Pivot longer
last_tpc <- pivot_longer(
  last_tpc, 
  cols = everything(), 
  names_to = "symbol", 
  values_to = "tpc"
)

# Filter on top 10 and bottom 10 symbols if list is large enough
if (nrow(last_tpc) > 20) 
  last_tpc <- rbind(
    slice_max(last_tpc, order_by = tpc, n = 10L), 
    slice_min(last_tpc, order_by = tpc, n = 10L)
  )

# Calculate `tpc` of each symbol against each other
df_trs <- lapply(last_tpc$tpc, FUN = function(.x, .y) {.x - .y}, last_tpc$tpc)

# Bind results into dataframe
df_trs <- do.call(rbind.data.frame, df_trs)

# Rename
names(df_trs) <- last_tpc$symbol

# Add `symbol` to new dataframe
df_trs <- mutate(df_trs, symbol = last_tpc$symbol)

# Pivot longer for plotting
df_trs <- pivot_longer(
  df_trs, 
  cols = -symbol, 
  names_to = "symbol2", 
  values_to = "trs"
)

##----plots---------------------------------------------------------------------
df_trs %>% 
  ggplot(aes(x = symbol, y = symbol2, fill = trs)) + 
  geom_tile() + 
  geom_text(aes(label = round(trs, digits = 2))) + 
  scale_fill_gradientn(
    colors = c("darkred", "white", "darkgreen"), 
    values = c(0, 0.5, 1)
  ) + 
  labs(
    title = "True Relative Strength", 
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
