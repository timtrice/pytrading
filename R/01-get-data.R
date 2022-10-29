##----libraries-----------------------------------------------------------------
library(dplyr)
library(purrr)
library(reticulate)
library(tidyquant)
library(tidyr)

##----settings------------------------------------------------------------------
args <- list(
  symbols = NA_character_, 
  start_datetime = "1970-01-01",
  end_datetime = Sys.Date(),
  frequency = "D1"
)

##----sp500---------------------------------------------------------------------
sp500 <- tq_index("SP500")

# sp500 <- head(sp500, n = 5L)

##----get-data------------------------------------------------------------------
# We're limited by TDA API to 120 requests per minute. 

n <- length(sp500$symbol)

pb <- progress::progress_bar$new(
  format = "[:bar] :current/:total (:percent)", 
  total = n)

# Loop through all tickers and collapse into a single data frame
ohlc <- purrr::map2(
  .x = sp500$symbol, 
  .y = seq_along(sp500$symbol), 
  .f = function(x, y) {
    
    pb$tick()
    
    if (x == "BRK-B") x <- "BRK.B"
    if (x == "BF-B") x <- "BF.B"
    
    args$symbols <- x
    
    # Get instruments
    py$args <- r_to_py(args)
    
    results <- tryCatch({
      # Get OHLCV data
      expr = source_python(here::here("./py/get_ohlc.py"))}, 
      warning = function(w) {
        print(w)
      }, 
      error = function(e) {
        print(e)
      }, 
      finally = {
        
        if (y < n) Sys.sleep(0.5)
        
        return(ohlc)
      }
    )
  }
)

# Are all elements of ohlc a dataframe?
if (!all(map_lgl(.x = ohlc, .f = is.data.frame)))
  stop("List does not contain all dataframes")

if (!all(map_int(.x = ohlc, .f = length) == 7L))
  stop("Not all dataframe lengths are the same.")

# Rename list elements in ohlc
names(ohlc) <- sp500$symbol

# Convert to xts
ohlc <- map(
  .x = ohlc, 
  .f = ~ xts(
    x = .x[, -c(6, 7)], 
    order.by = as.POSIXct(.x$datetime), 
    tz = "America/New_York"
  )
)

##----save-data-----------------------------------------------------------------
saveRDS(ohlc, file = here::here("./data/ohlc.rds"))
