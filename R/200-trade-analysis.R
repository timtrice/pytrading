# settings ----
x_symbol <- "AMD"
y_symbol <- "SPY"
freq <- "5min"
#' Create a uuid for the trade to keep files and data organized.
uuid <- "1982fd46-2a0c-41a7-814e-bb47d114ce1e"
transactions <- list(
  "2022-09-12 10:44:45" = list(
    date_time = "2022-09-12 10:44:45", 
    type = "STO", 
    shares = 1, 
    price = 84.26
  ),
  "2022-09-13 10:32:36" = list(
    date_time = "2022-09-13 10:32:36", 
    type = "BTC", 
    shares = 1, 
    price = 78.69
  )
)

# libraries ----
library(lubridate)

commandArgs <- function(...) c(x_symbol, y_symbol, freq)

# symbol comparison ----
#' This script will go ahead and get our core data.
source(here::here("./120-symbol-comparison.R"))

# data ----
ohlc <- ohlc[[1]]

if (freq == "5min") {
  
  names(transactions) <- floor_date(
    strptime(names(transactions), format = "%F %T", tz = "America/Chicago"), 
    unit = minutes(5))
  
  end_date <- with_tz(
    floor_date(
      strptime(names(tail(transactions, n = 1L)), format = "%F %T", tz = "America/Chicago"), 
      unit = minutes(5)
    ), 
    tzone = "America/New_York"
  )
  
  #' Subtract 1489 for 5m. This is for the chart which for some reason doesn't 
  #' line up the points correctly
  offset <-  -1489
}

ohlc$bto <- 0
ohlc$stc <- 0
ohlc$sto <- 0
ohlc$btc <- 0

#' I'm sure there's a better way to do this but I'm struggling with it atm.
for (i in 1:length(transactions)) {
  if (transactions[[i]]$type == "BTO") {
    ohlc$bto[which(index(ohlc) == names(transactions[1]))] <- 1
  } else if (transactions[[i]]$type == "STC") {
    ohlc$stc[which(index(ohlc) == names(transactions[i]))] <- 1
  } else if (transactions[[i]]$type == "STO") {
    ohlc$sto[which(index(ohlc) == names(transactions[i]))] <- 1
  } else if (transactions[[i]]$type == "BTC") {
    ohlc$btc[which(index(ohlc) == names(transactions[i]))] <- 1
  }
}

# plot ----

#' Clear `chob` object just in case. If already exists it could create issues 
#' with the plot.
if (exists("chob")) rm(chob)

chob <- 
  chartSeries(
    x = ohlc[glue("/{end_date}")],
    type = "candlesticks",
    subset = "last 156",
    name = glue("Trade Analysis ({x_symbol})"),
    log.scale = FALSE,
    TA = c(
      addEMA(n = 3, col = "blue"),
      addEMA(n = 8, col = "red"),
      addVo(),
      addTA(ta = ohlc$vsma, col = "red", on = 2),
      addTA(ta = ohlc$trv_f, col = "blue", on = NA),
      addTA(ta = ohlc$trv_s, col = "red", on = 3),
      addLines(h = 0, col = 'black', on = 3),
      addTA(ta = ohlc$trs_f, col = "blue", on = NA),
      addTA(ta = ohlc$trs_s, col = "red", on = 4),
      addLines(h = 0, col = 'black', on = 4),
      addPoints(x = which(ohlc$bto == TRUE) + offset, y = ohlc[which(ohlc$bto == TRUE)]$high, col = "black", bg = "green", pch = 24, cex = 1.5), 
      addPoints(x = which(ohlc$stc == TRUE) + offset, y = ohlc[which(ohlc$stc == TRUE)]$low, col = "black", bg = "red", pch = 25, cex = 1.5), 
      addPoints(x = which(ohlc$sto == TRUE) + offset, y = ohlc[which(ohlc$sto == TRUE)]$high, col = "black", bg = "red", pch = 25, cex = 1.5), 
      addPoints(x = which(ohlc$btc == TRUE) + offset, y = ohlc[which(ohlc$btc == TRUE)]$low, col = "black", bg = "green", pch = 24, cex = 1.5) 
    ),
    theme = "white",
    up.col = "white",
    dn.col = "black"
  )

#' #' Adjust `vsma` based on the scale of `addVo`
#' Find the TA element for "vsma"
x <- map(
  .x = chob@passed.args$TA,
  .f = ~sum(stringr::str_detect(deparse(.x), "vsma"))
)

y <- which(x > 0)

#' Find the scale for volume
vol_scale <- chob@passed.args$TA[[y[1] - 1]]@params$vol.scale[[1]]
vsma <- chob@passed.args$TA[[y[1]]]@TA.values

#' Calculate new vsma
new_vsma <- vsma/vol_scale

#' Replace vsma
chob@passed.args$TA[[y[1]]]@TA.values <- new_vsma

quantmod:::chartSeries.chob(chob)

rm(chob)