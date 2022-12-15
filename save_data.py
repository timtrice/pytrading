import argparse
import asyncio
import atexit
import datetime
import json
import os
import pandas as pd
import sys
import ta
import tda
import time

from dotenv import load_dotenv
from itertools import chain

load_dotenv()

def make_webdriver():

    # Import selenium here because it's slow to import
    from selenium import webdriver

    driver = webdriver.Chrome()
    atexit.register(lambda: driver.quit())
    return driver

# Create a new client
client = tda.auth.easy_client(
    api_key = os.environ.get("API_KEY"),
    redirect_uri = os.environ.get("REDIRECT_URI"),
    token_path = '/home/timtrice/Projects/trading/token.json',
    webdriver_func = make_webdriver, 
    asyncio = False)

# Get watchlists
r = client.get_watchlists_for_single_account(os.environ.get("TDA_IND_ACCOUNT"))

# If status code is not 200, stop
assert r.status_code == 200, r.raise_for_status()

watchlists = pd.json_normalize(
  r.json(),
  record_path = ["watchlistItems"],
  meta = ["name", "watchlistId", "accountId"])

symbols = list(watchlists["instrument.symbol"])

if "SPY" in symbols: symbols.remove("SPY")

if not "SPY" in symbols: symbols.insert(0, "SPY")

ohlc = []

for symbol in symbols:

  print("Processing " + symbol)

  r = client.get_price_history_every_day(symbol, 
                                         need_extended_hours_data = False)

  # If status code is not 200, stop
  assert r.status_code == 200, r.raise_for_status()
  
  candles = pd.json_normalize(
    r.json(), 
    meta = ["symbol"], 
    record_path = ["candles"]
  )

  # Convert `datetime` from milliseconds to ymd_hms format
  candles["datetime"] = pd.to_datetime(candles["datetime"], unit = "ms")
  
  # Set timezone to UTC
  candles.datetime = candles.datetime.dt.tz_localize("UTC")
  
  # Convert timezone to EST/EDT
  candles.datetime = candles.datetime.dt.tz_convert("America/New_York")

  if symbol in ["SPGI"]: continue

  candles["pc"] = candles.close - candles.close.shift(1)

  candles["atr"] = ta.volatility.AverageTrueRange(high = candles.high, 
                                                  low = candles.low, 
                                                  close = candles.close, 
                                                  window = 10). \
                    average_true_range()

  candles["tpc"] = candles.pc/candles.atr

  candles["vsma"] = ta.trend.SMAIndicator(close = candles.volume, 
                                          window = 10). \
                    sma_indicator()

  candles["tvc"] = candles.volume/candles.vsma

  candles["ema_f"] = ta.trend.EMAIndicator(close = candles.close, 
                                           window = 9). \
                     ema_indicator()

  candles["ema_s"] = ta.trend.EMAIndicator(close = candles.close, 
                                           window = 21). \
                     ema_indicator()

  # Calculate true relative strength and price to market
  if symbol != "SPY":

    candles = pd.merge(candles, 
                 ohlc[0][["datetime", "tpc", "tvc"]], 
                 how = "left", 
                 on = "datetime", 
                 suffixes = ("", "_y"))

    candles["trs"] = candles.tpc - candles.tpc_y

    candles["trv"] = candles.tvc - candles.tvc_y

    candles = candles.drop(columns = ["tpc_y", "tvc_y"])

    candles["trs_f"] = ta.trend.EMAIndicator(close = candles.trs, 
                                            window = 9). \
                      ema_indicator()

    candles["trs_s"] = ta.trend.EMAIndicator(close = candles.trs, 
                                            window = 21). \
                      ema_indicator()

    candles["trv_f"] = ta.trend.EMAIndicator(close = candles.trv, 
                                            window = 9). \
                      ema_indicator()

    candles["trv_s"] = ta.trend.EMAIndicator(close = candles.trv, 
                                            window = 21). \
                      ema_indicator()

  ohlc.append(candles)

  time.sleep(0.5)

ohlc = pd.concat(ohlc).reset_index(drop = True)

ohlc.to_csv("~/Projects/trading/data/ohlc.csv", index = False)
