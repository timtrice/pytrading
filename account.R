# Libraries ----
library(dplyr)
library(glue)
library(googledrive)
library(googlesheets4)
library(lubridate)
library(purrr)
library(tidyr)

# Settings ----
account <- "timtrice"
# account <- "Paper"

# Variables ----

#' Statistics Google Workbook to write to
statistics_ss <- "1FPzr-OX4Tfn9Oc5MVkM5tTSVI511P4Zs3bBDhfQbGnw"

#' Statistics Google Sheet to write to within `statistics_sheet`
statistics_sheet <- glue("Raw Transactions ({account})")

#' Directory where statement(s) are held.
statement_directory <- glue("Financial/Trading/Account Statements/{account}")

# Obtaining Data ----

#` Get list of account statements
statements <- drive_ls(statement_directory)

#` Read data
trades <- map(.x = statements$id, .f = read_sheet, col_types = "c")

#' Column names
col_names <- c(
  "exec_time", "spread", "side", "qty", "pos_effect", "symbol", "exp", 
  "strike", "type", "price", "net_price", "order_type"
)

#` Find beginning of relevant segments ("Account Trade History") of each 
#' dataset.
start <- map_int(.x = trades, .f = ~which(. == "Account Trade History"))

#' Find end of relevant segments. Could be identified by "Profits and Losses" 
#' or "Options" segment; this format varies.
end <- map_int(
  .x = trades, 
  .f = ~min(which(. == "Profits and Losses" | . == "Options"))
)

#` Subset relevant data
trades <- map2(
  .x = trades, 
  .y = 1:length(trades), ~.x[(start[.y] + 2):(end[.y] - 2), 2:13]
)

#' Rename all columns within each dataframe
trades <- map(trades, ~setNames(.x, col_names))

trades <- data.table::rbindlist(trades)

# Cleaning data ----

#` Fill NA values from value above
trades <- fill(trades, exec_time, spread, order_type, .direction = "down")

#' Convert `exec_time` to mdy_hms format
trades <- mutate(
  trades, 
  exec_time = parse_date_time(exec_time, orders = c("mdy HMS", "mdy HM"))
)

#' Convert `exp` to ymd format. This is going to generate warnings as futures 
#' and stocks do not have expiration dates. I tried writing it to filter those 
#' out using !(type %in% ...) but it kept generating the warnings. DOn't have 
#' time to address right now...
trades <- mutate(trades, exp = dmy(exp))

#' Convert qty, strike, price to numeric
trades <- mutate(trades, across(c(qty, strike, price), as.numeric))

#' Add account tag
trades$account <- account

# Write Data to GD ----
sheet_write(trades, ss = statistics_ss, sheet = statistics_sheet)
