
-   <a href="#trading" id="toc-trading">Trading</a>
    -   <a href="#best-workflow" id="toc-best-workflow">Best Workflow</a>
        -   <a href="#establish-settings" id="toc-establish-settings">Establish
            settings</a>
        -   <a href="#get-data" id="toc-get-data">Get Data</a>
        -   <a href="#trs-matrix" id="toc-trs-matrix">TRS Matrix</a>
        -   <a href="#trs-line-plot" id="toc-trs-line-plot">TRS Line Plot</a>
        -   <a href="#trv-matrix" id="toc-trv-matrix">TRV Matrix</a>
        -   <a href="#trv-line-plot" id="toc-trv-line-plot">TRV Line Plot</a>
        -   <a href="#plot-a-symbol" id="toc-plot-a-symbol">Plot A Symbol</a>

# Trading

[Trading Business
Plan](https://www.reddit.com/r/RealDayTrading/comments/qa86fm/trading_business_plan/)

## Best Workflow

### Establish settings

``` r
params = list(
  watchlist_name = "ETFs",
  stock = "AAPL",
  market = "SPY",
  sector = "XLK",
  start_date = lubridate::today() - lubridate::years(30), 
  end_date = lubridate::today(), 
  frequency = c(
    # "daily"
    # "30min"
    # "15min"
    # "10min"
    "5min"
    # "1min"
  ), 
  vsma_n = 20L,
  atr_n = 10L,
  trs_fast_n = 9L,
  trs_slow_n = 21L,
  trv_fast_n = 9L,
  trv_slow_n = 21L,
  ema_fast_n = 9L,
  ema_slow_n = 21L
)
```

-   `params$watchlist_name` Name of watchlist as listed in TD
    Ameritrade. Not all watchlists are available. And I’m not sure how
    the TDA API distinguishes as all of my watchlists were created in
    ThinkOrSwim but only some appear. The lists that are available
    though are found online in account. And they can be modified there,
    as well.
-   `params$stock`
-   `params$market`
-   `params$sector`
-   `params$start_date` First date of observations to retrieve. Time is
    ignored.
-   `params$end_date` Last date of observations to retrieve. Time is
    ignored.
-   `params$frequency` The number of the frequencyType to be included in
    each candle.
-   `params$vsma_n`
-   `params$atr_n` The ATR period to be applied to price change.
-   `params$trs_fast_n` Applies an EMA to `trs`
-   `params$trs_slow_n` Applies an EMA to `trs`
-   `params$trv_fast_n` Applies an EMA to `trv`
-   `params$trv_slow_n` Applies an EMA to `trv`
-   `params$ema_fast_n` Applies an EMA to `Close`
-   `params$ema_slow_n` Applies an EMA to `Close`

### Get Data

``` r
source(here::here("./R/100-get-data.R"))
```

Two datasets are created from this script: `details` and `ohlc`. The
`ohlc` is obvious so let’s explore `details` a little.

This is basic instrument details as retrieved from the TDA API. Much of
this I do not care about (eps, pe ratio, gross margin, etc.). Some of
it, I do. These are explained as follows:

-   `symbol`
-   `cusip`: A unique ID of the symbol. I’ve yet to use this but could
    come in handy with other API calls.
-   `description`: Longer name of `symbol`, like a company name
-   `exchange`: Perhaps not relevant but essentially the main market the
    `symbol` trades on.
-   `assetType`: Again, probably not needed but handy, just in case.
-   `dividendAmount`: This may be used as a tooltip on the charts if the
    date is near. All of the dividend information below is valuable as
    it goes into price changes and could reflect a decision point (but
    generally I don’t care).
-   `dividendDate`
-   `dividendPayAmount`
-   `dividendPayDate`

### TRS Matrix

The TRS Matrix is designed to evaluate stocks listed in
`params$watchlist_name` and compare them to one another. Using this
matrix gives an idea of the strongest and weakest stocks (or sectors)
**at the last observation only**. With that information one can proceed
further to dig down and identify which stocks are aiding in moving the
sector and/or market.

``` r
source(here::here("./R/105-trs-matrix.R"), verbose = TRUE)
```

After the script is run you can get a table listing of the top ten
strongest and weakest stocks or sectors.

#### Ten Strongest

``` r
df_trs %>% 
  group_by(symbol) %>% 
  slice_max(trs) %>%
  ungroup() %>% 
  slice_max(trs, n = 10L) %>% 
  select(symbol, trs) %>% 
  kbl(
    caption = glue("Ten Strongest in {params$watchlist_name}"), 
    digits = 2, 
    col.names = c("Symbol", "Relative Strength"), 
  ) %>% 
  kable_paper("hover", full_width = FALSE)
```

#### Ten Weakest

``` r
df_trs %>% 
  group_by(symbol) %>% 
  slice_min(trs) %>%
  ungroup() %>% 
  slice_min(trs, n = 10L) %>% 
  select(symbol, trs) %>% 
  kbl(
    caption = glue("Ten Weakest in {params$watchlist_name}"), 
    digits = 2, 
    col.names = c("Symbol", "Relative Strength"), 
  ) %>% 
  kable_paper("hover", full_width = FALSE)
```

### TRS Line Plot

The TRS Line Plot is a deeper extension of the TRS Matrix in that the
data is plotted in a line series on a facet grid. This enables the
viewer to see not just the stocks and sectors that are the strongest,
but what the trend has been. Here you may find stocks or sectors that
are undergoing temporary weakness in a broader strength trend and
temporary strength in a broader weakness trend. In other words,
potential setups for new entries.

``` r
source(here::here("./R/110-trs-line-plot.R"), verbose = TRUE)
```

**NOTE:** Scales are free to make identifying trends easier. Observe the
scales to note which one’s are truly stronger (higher) or weaker
(lower).

### TRV Matrix

Similar to TRS Matrix except this runs on Total Relative Volume.

``` r
source(here::here("./R/115-trv-matrix.R"), verbose = TRUE)
```

### TRV Line Plot

Similar to TRS Line Plot but with Total Relative Volume on a time-scale.

``` r
source(here::here("./R/120-trv-line-plot.R"), verbose = TRUE)
```

### Plot A Symbol

``` r
source(here::here("./R/130-plot-symbol"))
```
