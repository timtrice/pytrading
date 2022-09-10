library(dplyr)
library(glue)
library(here)
library(purrr)
library(rameritrade)
library(stringr)
library(tidyr)

files <- list.files(
  path = ".", 
  pattern = ".*AccountStatement.*", 
  recursive = TRUE, 
  include.dirs = TRUE
)

if (is_empty(files)) 
  stop("There are no account statements in the data directory.")

accounts <- map(.x = files, .f = str_match, pattern = ".+\\((.+)\\).+")

trade_history <- map2_df(
  .x = files, 
  .y = accounts, 
  .f = ~rameritrade:::get_trades(file = .x, tag = .y[,2])
)

#' Add UUID's to each group of trades. This is not static so need to find a 
#' workaround.
trade_history <- 
  trade_history %>% 
  group_by(symbol, exp, strike, type, tag) %>% 
  mutate(uuid = case_when(row_number() == 1L ~ uuid::UUIDgenerate(use.time = FALSE, output = "string"))) %>%
  fill(uuid, .direction = "down")

saveRDS(object = trade_history, file = here("./data/trade_history.rds"))
