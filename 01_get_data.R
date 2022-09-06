# Libraries ----
library(dplyr)
library(glue)
library(googledrive)
library(googlesheets4)
library(janitor)
library(lubridate)
library(purrr)
library(stringr)
library(tidyr)

# Settings ----
account <- "timtrice"
# account <- "paper"

# Variables ----

#' Statistics Google Workbook to write to
statistics_ss <- Sys.getenv("gd_ss_statistics")

#' Statistics Google Sheet to write to within `statistics_sheet`
statistics_sheet <- glue("Raw Transactions ({account})")

#' Directory where statement(s) are held.
statement_directory <- glue("{Sys.getenv('gd_statements_dir')}{account}")

# Obtaining Data ----

#` Get list of account statements
statements <- drive_ls(statement_directory)

#` Read data
statements <- map(.x = statements$id, .f = read_sheet, col_types = "c")

# Consolidating Data ----

# * Cash Balance ----

#' Extract the "Cash Balance" piece which contains expired closeouts
cb_start <- map_int(.x = statements, .f = ~which(. == "Cash Balance"))
cb_end <- map_int(.x = statements, .f = ~which(. == "Futures Statements"))

#' Only need the names from the first statement. Can probably hard code this 
#' but...
cb_names <- c(statements[[1]][cb_start[1] + 1,], recursive = TRUE)
cb_names <- make_clean_names(cb_names)

#' For some reason using `map2_df` works fine but the dates from the second 
#' dataset become NA. But doing it as below works just fine. Will need to 
#' dig deeper at a later time.
cb <- map2(
  .x = statements, 
  .y = 1:length(statements), 
  .f = ~.x[(cb_start[.y] + 2):(cb_end[.y] - 3),]
)

cb <- map(.x = cb, .f = setNames, nm = cb_names)

cb <- data.table::rbindlist(cb)

# * * RAD ----
#' Extract expired closeout positions from `cb`
rads <- 
  cb %>% 
  filter(type == "RAD") %>% 
  extract(
    description, 
    into = c("qty", "symbol", "exp", "strike", "type"), 
    regex = paste0(
      "^REMOVAL.*?(\\-?[.0-9]+)\\s([A-Z]{2,4}).*?([0-9]{1,2}\\s", 
      "[A-Z]{3}\\s[0-9]{2})\\s([.0-9]+)\\s([A-Z]+).*?"
    ), 
    convert = TRUE
  ) %>% 
  select(date, time, qty:type) %>% 
  mutate(price = 0)

# * * Cleaning `rads` ----

rads <- 
  rads %>% 
  mutate(
    exec_time = parse_date_time(
      paste(date, time), 
      orders = c("mdy HMS", "mdy HM")
    ), 
    exp = dmy(exp), 
    side = case_when(
      qty > 0 ~ "BUY", 
      qty < 0 ~ "SELL"
    ), 
    account = account
  ) %>% 
  select(
    exec_time, account, symbol, strike, type, side, qty, price, exp
  )

# * Account Trade History ----

#' Extract the "Account Trade History" piece which contains better-formatted 
#' trades but it does not contain expired closeouts. 

ath_start <- map_int(
  .x = statements, 
  .f = ~which(.x == "Account Trade History")
)

ath_end <- map_int(
  .x = statements, 
  .f = ~min(which(.x == "Profits and Losses" | .x == "Options"))
)

ath_names <- c(statements[[1]][ath_start[1] + 1,], recursive = TRUE)
ath_names <- make_clean_names(ath_names)

ath <- map2(
  .x = statements, 
  .y = 1:length(statements), 
  .f = ~.x[(ath_start[.y] + 2):(ath_end[.y] - 2),]
)

ath <- map(.x = ath, .f = setNames, nm = ath_names)

ath <- data.table::rbindlist(ath)

# * * Cleaning `ath` ----

#` Fill NA values from value above
ath <- fill(ath, exec_time, .direction = "down")

#' Convert `exec_time` to mdy_hms format
ath <- mutate(
  ath, 
  exec_time = parse_date_time(exec_time, orders = c("mdy HMS", "mdy HM"))
)

#' Convert `exp` to ymd format. This is going to generate warnings as futures 
#' and stocks do not have expiration dates. I tried writing it to filter those 
#' out using !(type %in% ...) but it kept generating the warnings. Don't have 
#' time to address right now...
ath <- mutate(ath, exp = dmy(exp))

#' Convert qty, strike, price to numeric
ath <- mutate(ath, across(c(qty, strike, price), as.numeric))

#' Add account tag
ath$account <- account

#' Reorder and drop unwanted cols
ath <- 
  ath %>% 
  select(
    exec_time, account, symbol, strike, type, side, qty, type, price, exp, 
    strike
  )

# Data Binding and Cleaning ----

trades <- bind_rows(ath, rads) %>% 
  arrange(exec_time)

#' Repeat each row of data.frame the number of times specified qty
#' https://stackoverflow.com/questions/2894775/repeat-each-row-of-data-frame-the-number-of-times-specified-in-a-column
trades <- trades[rep(seq_len(nrow(trades)), abs(as.numeric(trades$qty))),]

#' Adjust quantity as we separated bunched trades into individual rows.
trades <- 
  trades %>% 
  mutate(
    qty = case_when(
      side == "BUY" ~ 1, 
      side == "SELL" ~ -1
    )
  )

trades <- 
  trades %>% 
  pivot_wider(
    id_cols = c(symbol, exp, strike, type, account), 
    names_from = side, 
    values_from = c(exec_time, qty, price), 
    values_fn = list
  ) %>%
  unnest_longer(
    col = c(exec_time_BUY:price_SELL)
  ) %>% 
  mutate(
    exec_time_open = case_when(
      exec_time_BUY < exec_time_SELL ~ exec_time_BUY,
      TRUE ~ exec_time_SELL
    ), 
    exec_time_close = case_when(
      exec_time_BUY < exec_time_SELL ~ exec_time_SELL, 
      TRUE ~ exec_time_BUY 
    ), 
    qty_open = case_when(
      exec_time_BUY < exec_time_SELL ~ qty_BUY,
      TRUE ~ qty_SELL
    ), 
    qty_close = case_when(
      exec_time_BUY < exec_time_SELL ~ qty_SELL, 
      TRUE ~ qty_BUY 
    ), 
    price_open = case_when(
      exec_time_BUY < exec_time_SELL ~ price_BUY,
      TRUE ~ price_SELL
    ), 
    price_close = case_when(
      exec_time_BUY < exec_time_SELL ~ price_SELL, 
      TRUE ~ price_BUY 
    )
  ) %>%
  select(-c(exec_time_BUY:price_SELL))

#' Certain positions will have multipliers for price. For example, while an 
#' option is listed as "$0.39", that value is per share. There are 100 shares 
#' in an option so the true value is $39. The multiplier is 100. The multiplier 
#' on futures varies by broker and by the futures contract. /MNQ has a 
#' multiplier of 2. /MES and /M2K have a multiplier of 5. This has not changed 
#' since I began trading futures but could at some point. These are the only 
#' futures I have traded thus far. 
trades <- 
  trades %>% 
  mutate(
    multiplier = case_when(
      type %in% c("CALL", "PUT") ~ 100, 
      str_detect(symbol, "/MNQ") ~ 2,
      str_detect(symbol, "MES") ~ 5,
      str_detect(symbol, "M2K") ~ 5,
      TRUE ~ 1
    ), 
    # P&L USD
    pl_usd = (price_close - price_open) * multiplier * qty_open
  )

# Write Data to GD ----
sheet_write(trades, ss = statistics_ss, sheet = statistics_sheet)
