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

trds <- map2_df(
  .x = files,
  .y = accounts,
  .f = ~rameritrade:::td_get_trades(file = .x, tag = .y[,2])
)

saveRDS(object = trds, file = here("./data/trds.rds"))

ath <- map2_df(
  .x = files, 
  .y = accounts, 
  .f = ~rameritrade:::td_account_trade_history(
    file = .x, 
    tag = .y[,2]
  )
)

ath <- rameritrade:::td_reorganize_ath(ath)

ath <- 
  ath %>% 
  group_by(as_date(date_time_open), symbol, exp, strike, type, tag) %>% 
  mutate(uuid = uuid::UUIDgenerate(use.time = FALSE, output = "string")) %>% 
  ungroup()

saveRDS(object = ath, file = here("./data/ath.rds"))
