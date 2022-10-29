##----libraries-----------------------------------------------------------------
library(dplyr)
library(multidplyr)
library(parallel)
library(purrr)
library(tidyquant)
library(tidyr)

##----load-data-----------------------------------------------------------------

##----* sp500 ------------------------------------------------------------------
file_sp500 <- here::here("./data/sp500.rds")

if (!(file.exists(file_sp500))) {
  message("sp500 dataset doesn't exist. Getting it now.")
  
  sp500 <- tq_index("SP500")
  
  saveRDS(sp500, file_sp500)

} else {
  
  sp500 <- readRDS(file = file_sp500)

}

##----* ohlc--------------------------------------------------------------------
file_ohlc <- here::here("./data/ohlc.rds")

if (!file.exists(file_ohlc)) {
  
  from <- "1970-01-01"

} else {

  ohlc <- readRDS(file_ohlc)
  
  from <- max(ohlc$date) + 1
  
}

##----data------------------------------------------------------------------
to <- today()

cl <- detectCores()

cluster <- new_cluster(cl)

# Group symbols by clusters
groups <- 
  sp500 %>% 
  select(symbol) %>% 
  # Add SPY
  add_row(symbol = "SPY") %>% 
  mutate(
    groups = rep(1:cl, length.out = nrow(sp500) + 1)
  )

groups <- 
  groups %>% 
  group_by(groups) %>% 
  partition(cluster)

cluster_library(cluster, c("purrr", "tidyquant"))

cluster_assign_each(cluster, "from" = from, "to" = to)

pt <- proc.time()
groups <- 
  groups %>% 
  mutate(
    ohlc = map(
      symbol, 
      function(.x) tq_get(.x, get = "stock.prices", from = from, to = to)
    )
  ) %>% 
  collect() 
proc.time() - pt

df <- 
  groups %>% 
  ungroup() %>% 
  select(ohlc) %>% 
  unnest(cols = c(ohlc))

if (exists("ohlc")) {
  
  ohlc <- bind_rows(ohlc, df)
  
  ohlc <- arrange(ohlc, symbol, date)
  
} else {
  
  ohlc <- df

}

##----save-data-----------------------------------------------------------------
saveRDS(ohlc, file = file_ohlc)
