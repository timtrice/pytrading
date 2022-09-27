library(here)
library(rameritrade)

#' Refresh access token
source(here("./R/003-refresh-access-token.R"))

# 20-year monthly bar - does not include present day data during market hours.
df <- td_price_history(symbols = "QQQ", period_type = "year", period = 20, frequency_type = "monthly", frequency = 1)
tail(df)

# 20-year weekly bar - does not include present day data during market hours.
df <- td_price_history(symbols = "QQQ", period_type = "year", period = 20, frequency_type = "weekly", frequency = 1)
tail(df)

# 10-year weekly bar - does not include present day data during market hours.
df <- td_price_history(symbols = "QQQ", period_type = "year", period = 20, frequency_type = "daily", frequency = 1)

# 1-year daily bar - does not include present day data during market hours.
df <- td_price_history(symbols = "QQQ", period_type = "year", period = 1, frequency_type = "daily", frequency = 1)
tail(df)

# 1-year daily bar. Providing an end_date of today gets today's data inside market hours but only goes back two weeks.
df <- td_price_history(symbols = "QQQ", period_type = "year", period = 1, frequency_type = "daily", frequency = 1, start_date = format(Sys.time() - lubridate::years(5), format = "%F"), end_date = format(Sys.time(), format = "%F"))
head(df)
tail(df)

# 1-year daily bar. Providing an end_date but no start date will include today and go back one year.
df <- td_price_history(symbols = "QQQ", period_type = "year", period = 1, frequency_type = "daily", frequency = 1, end_date = format(Sys.time(), format = "%F"))
head(df)
tail(df)

# 5-day 5-minute bar - does not include present day data during market hours.
df <- td_price_history(symbols = "QQQ", period_type = "day", period = 5, frequency_type = "minute", frequency = 5)
tail(df)

# 5-day 5-minute bar. Providing an end_date of today gets today's data inside market hours but only goes back two weeks.
df <- td_price_history(symbols = "QQQ", frequency_type = "minute", frequency = 5, end_date = format(Sys.time(), format = "%F %R"))
head(df)
tail(df)

# 5-day 5-minute bar. Providing an end_date of today gets today's data inside market hours but goes back approximately nine months
df <- td_price_history(symbols = "QQQ", frequency_type = "minute", frequency = 5, start_date = format(Sys.time() - lubridate::weeks(180), format = "%F %R"), end_date = format(Sys.time(), format = "%F %R"))
head(df)
tail(df)
