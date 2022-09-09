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

files <- list.files(path = here("./raw_data/"), pattern = ".*AccountStatement.*")

if (is_empty(files)) stop("There are no account statements in the data directory.")

select_statement <- menu(
  files, 
  title = "Select statement."
)

account_statement <- here(glue("./raw_data/{files[select_statement]}"))

account <- str_match(account_statement, pattern = ".+\\((.+)\\).+")[,2]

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
      "([\\+\\-,0-9]+)\\s",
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
    date_time = parse_date_time(
      paste(date, time), 
      orders = c("mdy HMS", "mdy HM")
    ), 
    exp = dmy(exp), 
    side = case_when(
      qty > 0 ~ "BUY", 
      qty < 0 ~ "SELL"
    ), 
    pos_effect = "EXPIRED"
  ) %>% 
  select(
    date_time, symbol, strike, type, side, qty, price, exp, pos_effect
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
  #' Really don't need expiry for futures. Date will vary by contract.
  mutate(exp = if_else(spread == "FUTURE", NA_character_, exp)) %>% 
  mutate(exp = dmy(exp)) %>% 
  select(date_time, symbol, side, pos_effect, qty, spread, exp, strike, type, price)

# * * Cleaning `ath` ----

#` Fill NA values from value above
ath <- fill(ath, date_time, .direction = "down")

#' Convert qty, strike, price to numeric
ath <- mutate(ath, across(c(qty, strike, price), as.numeric))

if (nrow(rad) > 0) {
  trades <- bind_rows(ath, rad)
  
} else {
  trades <- ath
}

#' Sum `qty` where all other vars are identical.
trades <- 
  trades %>% 
  arrange(date_time) %>%
  #' Some symbols may have leading or trailing whitespace. 
  mutate(symbol = trimws(symbol, which = "both")) %>% 
  group_by(across(c(-qty))) %>% 
  summarise(
    qty = sum(qty)
  ) %>% 
  mutate(account = account)

trade_history <- readRDS(file = here("./data/trade_history.rds"))

trade_history <- bind_rows(trades, trade_history)

trade_history <- distinct(trade_history)

saveRDS(object = trade_history, file = here("./data/trade_history.rds"))

trade_history %>% 
  group_by(symbol, exp, strike, type) %>% 
  mutate(qty_open = cumsum(qty)) %>%
  ungroup() %>%
  mutate(group = case_when(qty_open == 0 ~ row_number())) %>%
  group_by(symbol) %>%
  fill(group, .direction = "up") %>%
  arrange(group, date_time) %>%
  # View() %>%
  # head() %>%
  tail(n = 20L) %>%
  {.}
