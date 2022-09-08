# Libraries ----
library(dplyr)
library(glue)
library(googledrive)
library(googlesheets4)
library(here)
library(janitor)
library(lubridate)
library(purrr)
library(readr)
library(stringr)
library(tidyr)

# Settings ----
account <- Sys.getenv("tda_real_account_number")
account_statement <- here("./2022-AccountStatement.csv")

#` Read data
statement <- read_csv(
  file = account_statement, 
  col_names = FALSE, 
  col_types = "c"
)

#' Extract the "Cash Balance" starting position
cb_start <- which(statement[,1] == "Cash Balance")
cb_end <- which(statement[,1] == "Futures Statements")

#' Get col names
cb_names <- make_clean_names(statement[(cb_start) + 1,])

#' Extract dataset
cb <- statement[(cb_start + 2):(cb_end - 3),]

#' Assign names
names(cb) <- cb_names

# * TRD ----
#' Filter `TRD` from `cb`, assign appropriate column types and reorganize data
trd <- 
  cb %>% 
  filter(type == "TRD") %>% 
  mutate(
    across(everything(), .fns = na_if, y = ""), 
    across(misc_fees, commissions_fees, .fns = as.double), 
    date_time = ymd_hms(
      x = paste(
        mdy(date), 
        parse_time(time, format = "%T")), tz = "America/Chicago"
      )
  )

#' Extract `description` into cols. A lot of this may or may not be needed. 
#' But it may come in handy later.
trd <-
  trd %>%
  extract(
    description,
    into = c(
      "side", "qty", "spread", "symbol", "exp", "exp_2", "strike", "strike_2",
      "type", "type_2", "price", "exchange"
    ),
    regex = paste0(
      #' `side` may be at beginning of line or preceded by text indicating
      #' how the position was opened (via phone app or online, possibly even
      #' call to broker).
      "^.*?(BOT|SOLD)\\s",
      #' `qty` with a preceding "+" or "-" symbol
      "([\\+\\-0-9]+)\\s",
      #' `spread`. Optional. Would be text like "CALENDAR", "VERTICAL", or
      #' "STRANGLE". There are other types.
      #'
      #' IF THE REGEX BREAKS AND THE BREAKING TRADE IS A TYPE OF OPTION
      #' SPREAD, LOOK HERE FIRST.
      #'
      "([A-Z]{5,})?\\s*",
      #' `symbol` could be something like "/MESH22:XCME" or "/M2KH22:XCME" for
      #' futures or just a normal ticker from "A" to "AAPL". For futures, do
      #' not need the colon and after.
      "(/?[A-Z0-9]{1,4}[0-9]{0,2})?(?:\\:[A-Z]{4})?\\s",
      #' Extra filler generally in the case of options. "100" indicating the
      #' option represents 100 shares. And possibly "(Weeklys)" indicating
      #' the option is a weekly expiry.
      "(?:[0-9]{3}\\s)?(?:\\([a-zA-Z]+\\)\\s)?",
      #' `exp` if the trade is options. Formatted like %e %b %y (?strptime)
      "([0-9]{1,2}\\s[A-Z]{3}\\s[0-9]{2})?\\s?",
      #' `exp_2` if a CALENDAR SPREAD or such the trade may have two diff
      #' expiries. Capture the second.
      "/?([0-9]{1,2}\\s[A-Z]{3}\\s[0-9]{2})?\\s*",
      #' `strike` if an options position. `strike_2` if an options spread-type
      "([0-9\\.]+)?/?([0-9\\.]+)?\\s*",
      #' `type` if options position. `type_2` if options spread position
      "([A-Z]{3,4})?/?([A-Z]{3,4})?\\s*",
      #' phew! Now just to get the `price`. Easy!
      "@([0-9\\.]+)\\s*",
      #' Lastly, `exchange` (optional)
      "([A-Z\\s]*)\\s*",
      ".*$"
    ),
    convert = TRUE,
    remove = FALSE
  )

trd <-
  trd %>%
  mutate(
    across(-date_time, .fns = na_if, y = ""),
    commissions_fees = as.double(commissions_fees), 
    #' Make consistent with `ath`
    side = case_when(
      side == "BOT" ~ "BUY", 
      side == "SOLD" ~ "SELL"
    )
  ) %>%
  arrange(date_time) %>% 
  select(
    date_time, description, symbol, side, qty, spread, exp, exp_2, strike, 
    strike_2, type, type_2, price, misc_fees, commissions_fees, exchange, 
    ref_number
  )

# * RAD ----
#' Extract expired closeout positions from `cb`
rad <- 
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
rad <- 
  rad %>% 
  mutate(
    exec_time = parse_date_time(
      paste(date, time), 
      orders = c("mdy HMS", "mdy HM")
    ), 
    exp = dmy(exp), 
    side = case_when(
      qty > 0 ~ "BUY", 
      qty < 0 ~ "SELL"
    )
  ) %>% 
  select(
    exec_time, symbol, strike, type, side, qty, price, exp
  )

# * Account Trade History ----

#' Extract the "Account Trade History" piece which contains better-formatted 
#' trades but it does not contain expired closeouts. 
ath_start <- which(statement[,1] == "Account Trade History")
ath_end <- min(which(statement[,1] == "Profits and Losses" | statement[,1] == "Options"))
ath_names <- make_clean_names(c(statement[(ath_start + 1), 2:13], recursive = TRUE))
ath <- statement[(ath_start + 2):(ath_end - 2), 2:13]
names(ath) <- ath_names

#' Convert `exec_time` to mdy_hms format
ath <- 
  ath %>% 
  mutate(
    date_time = parse_date_time(
      x = exec_time, 
      orders = c("mdy HMS", "mdy HM"), 
      tz = "America/Chicago"
    ), 
    qty = as.integer(qty)
  ) %>% 
  mutate(across(.cols = c(strike, price), .fns = as.double)) %>% 
  select(date_time, symbol, side, pos_effect, qty, spread, exp, strike, type, price)

trades <- left_join(
  x = ath, 
  y = trd, 
  by = c("date_time", "symbol", "side", "qty")
)

trades <- fill(trades, date_time, ref_number, .direction = "down")

# * * Cleaning `ath` ----

#` Fill NA values from value above
ath <- fill(ath, date_time, .direction = "down")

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
